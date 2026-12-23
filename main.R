#!/usr/bin/env Rscript
message('OLTDB Inquiry to G2 Reporter Subscriber Mapping Table Generation')
library(tidyverse)
library(data.table)
library(DBI)
library(bigrquery)
options(scipen=999)

# Configure run-time parameters (run from the repository directory).
args <- commandArgs(trailingOnly=TRUE)
parameters <- list(
  start_date=format(Sys.Date()-365,'%Y-%m-%d'), end_date=format(Sys.Date(),'%Y-%m-%d'),
  remote_directory=getwd(), schema='bu_frd', shape_code_repo=getwd(), force_restart=FALSE,
  table_prefix=NULL, output_table_name='bu_frd.inq_subscriber_rep_subscriber_mapping_index',
  delta_inq_subscribers_only=TRUE, trade_lobs=c('AUTO','RETAIL','CARD','SECURED','UNSECURED'),
  source_project='onetruust2prd-ns1-4857-320', billing_project=NULL, destination_project=NULL,
  db_tools_path=NULL, bq_data_utils_path=NULL)
config_file <- if(length(args)==0) file.path(parameters$shape_code_repo,'default_config.json') else args[1]
if(tools::file_ext(config_file)!='json') stop('Arguments file provided must be .json extension.')
input_parameters <- jsonlite::fromJSON(config_file)
for(nm in intersect(names(input_parameters),names(parameters))) {
  val <- input_parameters[[nm]]
  if(length(val)==1 && is.character(val)) {
    if(val %in% c('TRUE','T')) val <- TRUE
    if(val %in% c('FALSE','F')) val <- FALSE
  }
  parameters[nm] <- list(val)
}
# Resolve paths before changing working directory.
if(!dir.exists(parameters$shape_code_repo)) stop('SHAPE code repo provided does not exist.')
if(!dir.exists(parameters$remote_directory)) stop('Runtime directory provided does not exist.')
parameters$shape_code_repo <- normalizePath(parameters$shape_code_repo,mustWork=TRUE)
parameters$remote_directory <- normalizePath(parameters$remote_directory,mustWork=TRUE)
for(nm in c('db_tools_path','bq_data_utils_path')) {
  if(is.null(parameters[[nm]]) || !file.exists(parameters[[nm]])) stop(paste('Configure corporate utility path:',nm))
  parameters[[nm]] <- normalizePath(parameters[[nm]],mustWork=TRUE)
}
source(parameters$db_tools_path)
source(parameters$bq_data_utils_path)
# Use active corporate project unless explicitly configured. Never infer destination from source.
if(is.null(parameters$billing_project)) parameters$billing_project <- get_project_id()
if(is.null(parameters$destination_project)) stop('Set destination_project explicitly in JSON.')
if(length(parameters$billing_project)!=1 || !nzchar(parameters$billing_project) || parameters$billing_project=='(unset)') stop('Invalid billing project.')
if(is.null(parameters$table_prefix)) {
  user_id <- gsub('[^A-Za-z0-9_]','_',Sys.info()[['user']])
  parameters$table_prefix <- paste0(parameters$schema,'.inq2rep_',user_id,'_',format(Sys.Date(),'%Y%m%d'))
}
qualify_output <- function(x,project,schema) {
  parts <- strsplit(x,'.',fixed=TRUE)[[1]]
  if(length(parts)==1) parts <- c(project,schema,parts)
  else if(length(parts)==2) parts <- c(project,parts)
  if(length(parts)!=3 || !identical(parts[1],project) || !identical(parts[2],schema) ||
     !grepl('^[A-Za-z0-9_-]+$',parts[1]) || !all(grepl('^[A-Za-z0-9_]+$',parts[2:3]))) stop('Invalid or unexpected output table path: ',x)
  paste(parts,collapse='.')
}
parameters$table_prefix <- qualify_output(parameters$table_prefix,parameters$destination_project,parameters$schema)
parameters$output_table_name <- qualify_output(parameters$output_table_name,parameters$destination_project,parameters$schema)
if(parameters$output_table_name %in% paste0(parameters$table_prefix,c('','_oltdb_extract','_g2_extract','_inq_g2_mrgd','_oltdb_extract_temp','_inq_g2_mrgd_temp','_inq_g2_mrgd_temp2','_inq_g2_mrgd_temp3'))) stop('Output collides with intermediate table.')
cat('Run-time parameters parsed:\n')
print(parameters)
walk(names(parameters),~assign(.x,parameters[[.x]],envir=.GlobalEnv))
if(is.na(as.Date(start_date)) || is.na(as.Date(end_date)) || as.Date(start_date)>as.Date(end_date)) stop('Invalid date range.')
start_date <- format(as.Date(start_date),'%Y-%m-%d')
end_date <- format(as.Date(end_date),'%Y-%m-%d')
if(!length(trade_lobs) || any(!grepl('^[A-Z_]+$',trade_lobs))) stop('Invalid trade_lobs.')
source(file.path(shape_code_repo,'utils.R'))
setwd(remote_directory)
# Existing corporate BigQuery connection; project is used for billing by DBI.
bq_conn <- get_bq_connection(project_id=billing_project)
# Query metadata through DBI so permission errors stop execution rather than imply absence.
table_exists_checked <- function(table_path) {
  x <- bq_assess_table_path(table_path)
  sql <- glue::glue("SELECT COUNT(*) AS n FROM `{x$project_id}.{x$table_schema}.INFORMATION_SCHEMA.TABLES` WHERE table_name = '{x$table_name}'")
  as.numeric(DBI::dbGetQuery(bq_conn,sql)$n[1]) > 0
}
# No Hive/Spark metadata synchronization for newly created native BigQuery tables.
# Build relationship frequency tables.
inquiry_subscriber_code_table <- as.character(glue::glue(load_query_from_file(directory=file.path(shape_code_repo,'queries'),filename='inquiry_subscriber_code_table')))
if(delta_inq_subscribers_only == TRUE) {
  if(table_exists_checked(output_table_name)) {
    # Spark LEFT ANTI JOIN equivalent: keep eligible codes absent from existing mapping.
    inquiry_subscriber_code_table <- as.character(glue::glue("SELECT eligible.* FROM ({inquiry_subscriber_code_table}) eligible WHERE NOT EXISTS (SELECT 1 FROM `{output_table_name}` d WHERE eligible.isub_cde=d.isub_cde)"))
  } else print('delta_inq_subscribers_only is TRUE but output does not exist. Cannot do delta only.')
}
queries <- list(oltdb_extract='_oltdb_extract',g2_extract='_g2_extract',merge='_inq_g2_mrgd',aggregate='')
existing_queries <- map(queries,~table_exists_checked(paste0(table_prefix,.x)))
# force_restart existed in original configuration, but no visible branch applied it.
# Preserve observed behaviour; use a new table_prefix for an explicit fresh run.
if(isTRUE(existing_queries[[length(existing_queries)]])) {
  print('The last query in the series has a completed output table. Not re-executing the entire query list.')
} else {
  for(i in seq_along(queries)) {
    nme <- names(queries)[i]
    if(isTRUE(existing_queries[[nme]])) next
    params <- list(table_name=table_prefix,start_date=start_date,end_date=end_date,
      source_project=source_project,inquiry_subscriber_code_table=inquiry_subscriber_code_table,
      lobs_=paste0("'",paste(trade_lobs,collapse="', '"),"'"))
    sql <- as.character(glue::glue_data(params,load_query_from_file(directory=file.path(shape_code_repo,'queries'),filename=nme)))
    # Corporate bq_execute_query also calls glue; SQL templates contain no remaining braces.
    bq_execute_query(bq_conn=bq_conn,query=sql)
  }
}

# Build the mapping table (original R algorithm).
data <- load_raw_table(table_name=table_prefix) %>% clean_subscriber_names(data=.)
syndicate_indexes <- create_syndicate_indexes(data=data)
criteria_list <- list()
mapping_table <- data.frame(isub_cde=character(),isub_long_name=character(),rsub_base_cde=character(),
  rsub_sfx_cde=character(),rsub_long_name=character(),n=numeric())
exclusion_index <- list(isub=character(),rsub=character())
append_update_flag <- table_exists_checked(output_table_name)
if(append_update_flag == TRUE) {
  query <- glue::glue("SELECT DISTINCT a.isub_cde,c.isub_long_name,a.rsub_base_cde,a.rsub_sfx_cde,b.rsub_long_name,1 AS n
  FROM `{output_table_name}` a
  INNER JOIN (
    SELECT DISTINCT rsubbasecde AS rsub_base_cde,rsubsfxcde AS rsub_sfx_cde,
      kindofbuscdeposn1 AS kob_posn_1_cde,kindofbuscdeposn2 AS kob_posn_2_cde,
      TRIM(rsublongnme) AS rsub_long_name,TRIM(rsubshrtnme) AS rsub_short_name
    FROM `{source_project}.common.ref_reporting_subscriber`
  ) b ON a.rsub_base_cde=b.rsub_base_cde AND a.rsub_sfx_cde=b.rsub_sfx_cde
  INNER JOIN (
    SELECT DISTINCT isub_cde,isub_long_name FROM (
      SELECT inq_sub_cde AS isub_cde,TRIM(sub_lng_nme) AS isub_long_name,
        ROW_NUMBER() OVER (PARTITION BY inq_sub_cde ORDER BY upd_tsp DESC) AS rid
      FROM `{source_project}.common.inquiry_subcode`
      WHERE TRIM(sub_lng_nme) NOT IN ('TRANSUNION INTERACTIVE','KARMATUITEST','TRANSUNION','')
        AND inq_sub_cde != 'A3148130' AND TRIM(sub_lng_nme) NOT LIKE '%TRANSUNION%'
    ) a WHERE rid=1
  ) c ON a.isub_cde=c.isub_cde")
  prior_mapping_table <- DBI::dbGetQuery(bq_conn,query) %>% as.data.frame %>% mutate(n=as.numeric(n))
}
while(TRUE) {
  n_strt <- length(criteria_list)
  criteria_functions <- c('hi_conf_inq2rsub','hi_conf_rsub2inq','pairing_conf_isub2rsub',
    'grouping_conf_isub2rsub','top_rnking_isub2rsub','top_rnking_rsub2isub')
  for(i in seq_along(criteria_functions)) {
    criteria_results <- get(criteria_functions[i])(data,syndicate_indexes,exclusion_index)
    if(nrow(criteria_results$criteria_mapping)>0) {
      mapping_table <- rbind(mapping_table,criteria_results$criteria_mapping) %>% distinct()
      exclusion_index$isub <- unique(c(exclusion_index$isub,criteria_results$criteria_exclusions$isub))
      exclusion_index$rsub <- unique(c(exclusion_index$rsub,criteria_results$criteria_exclusions$rsub))
      criteria_list[[length(criteria_list)+1]] <- criteria_results$criteria_name
      break
    }
  }
  if(length(criteria_list)==n_strt) break
}
ref_totalN <- sum(data$n)
mapped_df <- data %>% as.data.frame %>% inner_join(mapping_table %>%
  dplyr::select(isub_cde,rsub_base_cde,rsub_sfx_cde) %>% distinct(),by=c('isub_cde','rsub_base_cde','rsub_sfx_cde'))
ref_mappedN <- sum(mapped_df$n)
print(paste0('Total of ',scales::comma(ref_mappedN),' of ',scales::comma(ref_totalN),
  ' inquiries and tradelines were mapped (',scales::percent(ref_mappedN/ref_totalN,accuracy=.01),').'))
ref_fn <- file.path(remote_directory,'ref_mapping_table.rds')
print(glue::glue('Storing reference runtime iteration mapping table to: {ref_fn}'))
write_rds(mapping_table %>% dplyr::select(isub_cde,rsub_base_cde,rsub_sfx_cde) %>% distinct(),ref_fn)

# Update mapping table in BigQuery.
output_parts <- bq_assess_table_path(output_table_name)
output_bq <- bigrquery::bq_table(output_parts$project_id,output_parts$table_schema,output_parts$table_name)
# Explicit schema also supports a first run with zero mappings.
output_fields <- bigrquery::as_bq_fields(data.frame(isub_cde=character(),rsub_base_cde=character(),rsub_sfx_cde=character()))
if(append_update_flag == FALSE) {
  print(glue::glue('Initializing {output_table_name} from {ref_fn}'))
  new_mapping <- read_rds(ref_fn)
  if(nrow(new_mapping)==0) {
    bigrquery::bq_table_create(output_bq,fields=output_fields)
  } else {
    bigrquery::bq_table_upload(output_bq,new_mapping,fields=output_fields,write_disposition='WRITE_EMPTY')
  }
} else {
  print(glue::glue('Combining and de-duplicating {ref_fn} and {output_table_name}'))
  iteration_mapping_table <- rbind(read_rds(ref_fn),
    DBI::dbGetQuery(bq_conn,glue::glue('SELECT DISTINCT isub_cde,rsub_base_cde,rsub_sfx_cde FROM `{output_table_name}`')) %>% as.data.frame) %>% distinct()
  delta_table <- iteration_mapping_table %>% anti_join(prior_mapping_table,by=c('isub_cde','rsub_base_cde','rsub_sfx_cde'))
  print(glue::glue('The new iteration of mapping table has {scales::comma(nrow(iteration_mapping_table))} total records.'))
  print(glue::glue('This new iteration has a total of {scales::comma(nrow(delta_table))} NEW mapping records.'))
  print('Snippet of top new delta subscribers:')
  print(delta_table %>% inner_join(data,by=c('isub_cde','rsub_base_cde','rsub_sfx_cde')) %>% arrange(desc(n)) %>% head(25) %>% as.data.frame)
  # Original behaviour overwrites the union of historical and current mappings.
  if(nrow(iteration_mapping_table)>0) {
    bigrquery::bq_table_upload(output_bq,iteration_mapping_table,fields=output_fields,write_disposition='WRITE_TRUNCATE')
  } else {
    print('No mappings to upload; existing empty table retained.')
  }
}

# Clean-up: original count, then exact intermediate tables only.
print(DBI::dbGetQuery(bq_conn,glue::glue('SELECT COUNT(*) AS total_records FROM `{output_table_name}`')))
walk(queries,~bq_execute_query(bq_conn=bq_conn,query=paste0('DROP TABLE IF EXISTS `',table_prefix,.x,'`')))
print(glue::glue('Success! Output table has been updated/initialized and is found: {output_table_name}'))
DBI::dbDisconnect(bq_conn)
rm(list=ls()); gc()
