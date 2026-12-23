# Original R business rules, transcribed from supplied photographs.
load_raw_table <- function(table_name) {
  data <- DBI::dbGetQuery(bq_conn, paste0('SELECT * FROM `', table_name, '`')) %>%
    as.data.frame %>% mutate(n = as.numeric(n))
  return(data)
}

clean_subscriber_names <- function(data) {
  stem_subscriber_names <- function(txt) {
    require(tidyverse)
    txt %>% str_to_lower() %>%
      str_replace_all(c("[']s"='s', '[:punct:]'=' ', '\\s+'=' ')) %>% str_trim()
  }
  stem_subscriber_names_old <- function(txt) {
    require(tidytext)
    require(SnowballC)
    txt %>% as.data.frame %>% setNames('text') %>% unnest_tokens(word, text) %>%
      mutate(word_stem = wordStem(word)) %>% .$word_stem %>% paste() %>% unique() %>% paste(., collapse=' ')
  }
  abbreviated_name_collapse_regex <- function(txt) {
    paste0(' ', str_replace_all(txt, c('\\s+'='')), ' ')
  }
  # Transcription of original ordered replacements. Review against original source before production.
  data <- data %>% mutate_at(c('isub_long_name','rsub_long_name'), ~str_to_lower(.) %>%
    str_replace_all(c("[']s"='', "[']l"='l', '1st'='first', '(?<=[a-z])[\\.]'='', 'p2p'='',
      '^(ode|700cr)'='', '[\\.]com'='', 'c[/]o'='co')) %>%
    str_replace_all(c('[:punct:]'=' ', '[0-9]'=' ', '\\s+'=' ')) %>%
    str_replace_all(c('(?<![a-z])(inc|llc?|the|of|and|co((mpany)?)|corp|for|in|at|on|to)(?![a-z])'='', '\\s+'=' ')) %>%
    str_replace_all(c(
      '(?<![a-z])c(r?)((ed)?)( ?)u(n?)((io)?)(n?)(?![a-z])'='credit union',
      '(?<![a-z])c(r?)((ed)?)((it)?)( ?)u(n?)(i?)(o?)$'='credit union',
      '(?<![a-z])fed((era)?)(l?)(?![a-z])'='federal', '(?<![a-z])bk(?![a-z])'='bank',
      '(?<![a-z])n(a?)tl(?![a-z])'='national', '(?<![a-z])mtg(?![a-z])'='mortgage',
      '(?<![a-z])c(o?)mm((ty)?)(?![a-z])'='community', '(?<![a-z])dept(?![a-z])'='department',
      '(?<![a-z])sch((oo)?)(l?)(s?)(?![a-z])'='school', '(?<![a-z])automotiv(e?)(s?)(?![a-z])'='auto',
      '(?<![a-z])ins(?![a-z])'='insurance', '(?<![a-z])med(?![a-z])'='medical', '(?<![a-z])reg(?![a-z])'='region',
      '(?<![a-z])st( ?)l((ouis)?)'='stl', '(?<![a-z])cr(e?)d(i?)(t?)(?![a-z])'='credit',
      '(?<![a-z])st(?![a-z])'='state', '(?<![a-z])rd(?![a-z])'='road',
      '(?<![a-z])univ(?![a-z])'='university', '(?<![a-z])cad(?![a-z])'='cadillac',
      '(?<![a-z])mgmt(?![a-z])'='management', '(?<![a-z])med(?![a-z])'='medical',
      '(?<![a-z])chev(?![a-z])'='chevrolet', '(?<![a-z])gr(o?)(u?)(p?)(?![a-z])'='group',
      '(?<![a-z])(auto s|s auto)(?![a-z])'='south auto', '(?<![a-z])federal c(r?)(?![a-z])'='federal credit',
      '(?<![a-z])s(e?)(r?)v(i?)c((es)?)(?![a-z])'='service', '(?<=(^| ))fm bank(?![a-z])'='first mortgage bank',
      '(?<![a-z])serv(?![a-z])'='service', '(?<![a-z])l$'='', '(?<![a-z])c(n?)ty(?![a-z])'='county', '(?<![a-z])cty(?![a-z])'='city',
      '(?<![a-z])c(n?)tr(?![a-z])'='center', 'syncb'=' syncb ', '(?<![a-z])div(?![a-z])'='division',
      '(?<![a-z])ft(?![a-z])'='fort', '(?<![a-z])s(a?)v((in)?)g(s?)(?![a-z])'='saving',
      '(?<![a-z])fcu(?![a-z])'='federal credit union', '(?<![a-z])emp(l?)((oyee)?)(s?)(?![a-z])'='employee',
      '(?<![a-z])fst(?![a-z])'='first', 'dodge j(e?)(e?)(?![a-z])'='dodge jeep', 'buick g(m?)(?![a-z])'='buick gmc',
      '(?<![a-z])lexu(?![a-z])'='lexus', '(?<![a-z])merced(e?)(?![a-z])'='mercedes', '(?<![a-z])chry(s?)(?![a-z])'='chrysler',
      'jeep d(?![a-z])'='dodge jeep', 'chry(?= jeep)'='chrysler', 'chrysler j(e?)(e?)(?![a-z])'='chrysler jeep',
      'ford l(i?)(n?)(c?)(o?)(l?)(?![a-z])'='ford lincoln', 'chrysler d(o?)(d?)(g?)(?![a-z])'='chrysler dodge',
      'chevrolet b(u?)(i?)(c?)(?![a-z])'='chevrolet buick', '(?<=dodge )chry( |$)'='chrysler',
      'auto s(a?)(l?)(e?)(?![a-z])'='auto sales', 'dodge ch(r?)(y?)(s?)(l?)(e?)(?![a-z])'='dodge chrysler',
      'credit un'='credit union', 'un county'='united county', 'unionion'='union',
      '(?<=(credit|bank|auto|toyota|motor|road|first|state|sale|mortgage|loan|group|county|center|valley|home|star|american|river|lake))s'='',
      '(?<=(country|citizen|park|collection|hill|import|people|solution|farmer|bureau|america|dynamic|merchant|card|odelithia|consumer))s'='',
      '(?<=(spring|miller|truck|car|motorsport|mountain|enterprise|apartment|partner|land|smith|system|store|associate|teacher))s'='')) %>%
    str_replace_all('(?<![a-z])([a-z]( |$)){2,5}', abbreviated_name_collapse_regex) %>%
    str_replace_all(c('\\s+'=' ')) %>% str_trim())
  stemmed_isub_names_df <- data %>% dplyr::select(isub_long_name) %>% distinct() %>% rowwise() %>%
    mutate(isub_nm = stem_subscriber_names(isub_long_name)) %>% as.data.frame
  stemmed_rsub_names_df <- data %>% dplyr::select(rsub_long_name) %>% distinct() %>% rowwise() %>%
    mutate(rsub_nm = stem_subscriber_names(rsub_long_name)) %>% as.data.frame
  data <- data %>% left_join(stemmed_isub_names_df, by='isub_long_name') %>%
    left_join(stemmed_rsub_names_df, by='rsub_long_name') %>%
    dplyr::select(-isub_long_name,-rsub_long_name) %>% rename(isub_long_name=isub_nm,rsub_long_name=rsub_nm)
  return(data)
}

create_syndicate_indexes <- function(data) {
  isub_syndicate_index <- data %>% dplyr::select(isub_cde,isub_long_name) %>% distinct() %>%
    filter(isub_long_name != '') %>% group_by(isub_long_name) %>%
    summarise(isub_cdes=paste(unique(isub_cde),collapse=';')) %>% as.data.frame %>%
    mutate(isub_syndicate_cde=row_number()) %>%
    inner_join(data %>% dplyr::select(isub_cde,isub_long_name) %>% distinct(), by='isub_long_name', multiple='all')
  rsub_name <- data %>% group_by(rsub_base_cde,rsub_sfx_cde,rsub_long_name) %>%
    summarise(total_n=sum(n),.groups='drop') %>% as.data.frame %>%
    group_by(rsub_base_cde,rsub_sfx_cde) %>% arrange(desc(total_n)) %>% mutate(rank=row_number()) %>%
    as.data.frame %>% filter(rank==1) %>% dplyr::select(rsub_base_cde,rsub_sfx_cde,rsub_long_name) %>% distinct()
  rsub_syndicate_index <- rsub_name %>% dplyr::select(rsub_long_name) %>% distinct() %>%
    mutate(rsub_syndicate_cde=row_number()) %>% as.data.frame %>%
    inner_join(rsub_name,by='rsub_long_name',multiple='all') %>%
    inner_join(data %>% dplyr::select(rsub_base_cde,rsub_sfx_cde) %>% distinct(),
               by=c('rsub_base_cde','rsub_sfx_cde'),multiple='all') %>% distinct()
  return(list(isub=isub_syndicate_index,rsub=rsub_syndicate_index))
}
add_syndicate_codes <- function(.data, syndicate_cde_index=syndicate_indexes) {
  .data %>% dplyr::select(-isub_long_name,-rsub_long_name) %>%
    inner_join(syndicate_cde_index$isub,by='isub_cde') %>%
    inner_join(syndicate_cde_index$rsub,by=c('rsub_base_cde','rsub_sfx_cde'))
}
agg_isub_rsub_pairing_metrics <- function(.data) {
  .data %>% group_by(isub_syndicate_cde,rsub_syndicate_cde) %>%
    summarise(n=sum(n),isub_name=first(isub_long_name),rsub_name=first(rsub_long_name),.groups='drop') %>% as.data.frame %>%
    group_by(isub_syndicate_cde) %>% mutate(isub_cde_n=sum(n),isub_pair_pct=n/isub_cde_n) %>%
    arrange(desc(isub_pair_pct)) %>% mutate(isub_pair_rank=row_number()) %>% as.data.frame %>%
    group_by(rsub_syndicate_cde) %>% mutate(rsub_cde_n=sum(n),rsub_pair_pct=n/rsub_cde_n) %>%
    arrange(desc(rsub_pair_pct)) %>% mutate(rsub_pair_rank=row_number()) %>% as.data.frame %>% arrange(desc(isub_cde_n))
}
prepare_data_sample <- function(.data,syndicate_cde_index=syndicate_indexes,exclude_cde_index=exclusion_index) {
  .data %>% filter(!(isub_cde %in% exclude_cde_index$isub),!(rsub_base_cde %in% exclude_cde_index$rsub)) %>%
    add_syndicate_codes(.,syndicate_cde_index=syndicate_cde_index) %>% agg_isub_rsub_pairing_metrics(.)
}
reverse_syndicate_mapping <- function(.data,syndicate_cde_index=syndicate_indexes,original_data=data) {
  .data %>% dplyr::select(isub_syndicate_cde,rsub_syndicate_cde) %>% distinct() %>%
    inner_join(syndicate_cde_index$isub,by='isub_syndicate_cde',multiple='all',relationship='many-to-many') %>%
    inner_join(syndicate_cde_index$rsub,by='rsub_syndicate_cde',multiple='all',relationship='many-to-many') %>%
    dplyr::select(isub_cde,rsub_base_cde,rsub_sfx_cde) %>% distinct() %>%
    inner_join(original_data,by=c('isub_cde','rsub_base_cde','rsub_sfx_cde'),multiple='all',relationship='many-to-many') %>% arrange(desc(n))
}
top_name_similarity <- function(data,col_a,col_b) {
  data$similarity_score <- stringdist::stringsim(unique(data[[col_a]]),data[[col_b]])
  data %>% filter(similarity_score==max(similarity_score))
}

hi_conf_inq2rsub <- function(data,syndicate_indexes,exclusion_index) {
  print('[hi_conf_inq2rsub]...')
  iter_no <- 1
  iter_vect <- seq(from=0.95,to=0.65,length.out=10)
  iter_mapping <- data.frame()
  while(nrow(iter_mapping)==0 & iter_no <= length(iter_vect)) {
    iter_mapping <- prepare_data_sample(data,syndicate_cde_index=syndicate_indexes,exclude_cde_index=exclusion_index) %>%
      filter(isub_pair_pct >= iter_vect[iter_no], n > 10) %>%
      reverse_syndicate_mapping(.,syndicate_cde_index=syndicate_indexes,original_data=data)
    iter_no <- iter_no + 1
  }
  bin <- list()
  bin$criteria_name <- 'hi_conf_inq2rsub'
  bin$criteria_mapping <- iter_mapping
  bin$criteria_exclusions <- list(isub=unique(iter_mapping$isub_cde), rsub=c())
  if(nrow(iter_mapping)>0) {
    print('Snippet of incremental mappings found [hi_conf_inq2rsub]:')
    print(iter_mapping %>% group_by(isub_long_name) %>% summarise_all(~first(.)) %>% as.data.frame %>%
      dplyr::select(isub_long_name,rsub_long_name,n) %>% arrange(desc(n)) %>% head())
  } else {
    print('No incremental mappings found using [hi_conf_inq2rsub].')
  }
  return(bin)
}

hi_conf_rsub2inq <- function(data,syndicate_indexes,exclusion_index) {
  print('[hi_conf_rsub2inq]...')
  iter_no <- 1
  iter_vect <- seq(from=0.95,to=0.75,length.out=5)
  iter_mapping <- data.frame()
  while(nrow(iter_mapping)==0 & iter_no <= length(iter_vect)) {
    iter_mapping <- prepare_data_sample(data,syndicate_cde_index=syndicate_indexes,exclude_cde_index=exclusion_index) %>%
      filter(rsub_pair_pct >= iter_vect[iter_no], rsub_pair_rank == 1, n > 10) %>%
      reverse_syndicate_mapping(.,syndicate_cde_index=syndicate_indexes,original_data=data)
    iter_no <- iter_no + 1
  }
  bin <- list()
  bin$criteria_name <- 'hi_conf_rsub2inq'
  bin$criteria_mapping <- iter_mapping
  bin$criteria_exclusions <- list(isub=c(), rsub=unique(iter_mapping$rsub_base_cde))
  if(nrow(iter_mapping)>0) {
    print('Snippet of incremental mappings found [hi_conf_rsub2inq]:')
    print(iter_mapping %>% group_by(isub_long_name) %>% summarise_all(~first(.)) %>% as.data.frame %>%
      dplyr::select(isub_long_name,rsub_long_name,n) %>% arrange(desc(n)) %>% head())
  } else {
    print('No incremental mappings found using [hi_conf_rsub2inq].')
  }
  return(bin)
}

pairing_conf_isub2rsub <- function(data,syndicate_indexes,exclusion_index) {
  print('[pairing_conf_isub2rsub]...')
  iter_mapping <- prepare_data_sample(data,syndicate_cde_index=syndicate_indexes,exclude_cde_index=exclusion_index) %>%
    filter(isub_pair_rank == 1, isub_name == rsub_name) %>%
    reverse_syndicate_mapping(.,syndicate_cde_index=syndicate_indexes,original_data=data)
  bin <- list()
  bin$criteria_name <- 'pairing_conf_isub2rsub'
  bin$criteria_mapping <- iter_mapping
  bin$criteria_exclusions <- list(isub=unique(iter_mapping$isub_cde), rsub=unique(iter_mapping$rsub_base_cde))
  if(nrow(iter_mapping)>0) {
    print('Snippet of incremental mappings found [pairing_conf_isub2rsub]:')
    print(iter_mapping %>% group_by(isub_long_name) %>% summarise_all(~first(.)) %>% as.data.frame %>%
      dplyr::select(isub_long_name,rsub_long_name,n) %>% arrange(desc(n)) %>% head())
  } else {
    print('No incremental mappings found using [pairing_conf_isub2rsub].')
  }
  return(bin)
}

grouping_conf_isub2rsub <- function(data,syndicate_indexes,exclusion_index) {
  print('[grouping_conf_isub2rsub]...')
  iter_mapping <- prepare_data_sample(data,syndicate_cde_index=syndicate_indexes,exclude_cde_index=exclusion_index) %>%
    filter(isub_cde_n > 100) %>% group_by(isub_syndicate_cde) %>% arrange(desc(isub_pair_pct)) %>%
    mutate(cumulative_pct=cumsum(isub_pair_pct)) %>% as.data.frame %>% filter(cumulative_pct < 0.8) %>%
    group_by(isub_syndicate_cde) %>% mutate(cnt=n()) %>% as.data.frame %>% filter(cnt <= 3) %>%
    reverse_syndicate_mapping(.,syndicate_cde_index=syndicate_indexes,original_data=data)
  bin <- list()
  bin$criteria_name <- 'grouping_conf_isub2rsub'
  bin$criteria_mapping <- iter_mapping
  bin$criteria_exclusions <- list(isub=unique(iter_mapping$isub_cde), rsub=c())
  if(nrow(iter_mapping)>0) {
    print('Snippet of incremental mappings found [grouping_conf_isub2rsub]:')
    print(iter_mapping %>% group_by(isub_long_name) %>% summarise_all(~first(.)) %>% as.data.frame %>%
      dplyr::select(isub_long_name,rsub_long_name,n) %>% arrange(desc(n)) %>% head())
  } else {
    print('No incremental mappings found using [grouping_conf_isub2rsub].')
  }
  return(bin)
}

top_rnking_isub2rsub <- function(data,syndicate_indexes,exclusion_index) {
  print('[top_rnking_isub2rsub]...')
  iter_mapping <- prepare_data_sample(data,syndicate_cde_index=syndicate_indexes,exclude_cde_index=exclusion_index) %>%
    filter(isub_cde_n > 1000,isub_pair_rank == 1,rsub_pair_rank == 1) %>% rowwise() %>%
    mutate(found=any(str_split(isub_name,' ') %>% unlist() %in% (str_split(rsub_name,' ') %>% unlist()))) %>% as.data.frame %>%
    filter(found == TRUE | stringdist::stringsim(isub_name,rsub_name) > 0.75) %>%
    reverse_syndicate_mapping(.,syndicate_cde_index=syndicate_indexes,original_data=data)
  bin <- list()
  bin$criteria_name <- 'top_rnking_isub2rsub'
  bin$criteria_mapping <- iter_mapping
  bin$criteria_exclusions <- list(isub=unique(iter_mapping$isub_cde), rsub=c())
  if(nrow(iter_mapping)>0) {
    print('Snippet of incremental mappings found [top_rnking_isub2rsub]:')
    print(iter_mapping %>% group_by(isub_long_name) %>% summarise_all(~first(.)) %>% as.data.frame %>%
      dplyr::select(isub_long_name,rsub_long_name,n) %>% arrange(desc(n)) %>% head())
  } else {
    print('No incremental mappings found using [top_rnking_isub2rsub].')
  }
  return(bin)
}

top_rnking_rsub2isub <- function(data,syndicate_indexes,exclusion_index) {
  print('[top_rnking_rsub2isub]...')
  iter_mapping <- prepare_data_sample(data,syndicate_cde_index=syndicate_indexes,exclude_cde_index=exclusion_index) %>%
    filter(rsub_pair_rank == 1,n > 50,isub_pair_pct >= .05,rsub_pair_pct > .5,stringdist::stringsim(isub_name,rsub_name) > 0.75) %>%
    reverse_syndicate_mapping(.,syndicate_cde_index=syndicate_indexes,original_data=data)
  bin <- list()
  bin$criteria_name <- 'top_rnking_rsub2isub'
  bin$criteria_mapping <- iter_mapping
  bin$criteria_exclusions <- list(isub=unique(iter_mapping$isub_cde), rsub=c())
  if(nrow(iter_mapping)>0) {
    print('Snippet of incremental mappings found [top_rnking_rsub2isub]:')
    print(iter_mapping %>% group_by(isub_long_name) %>% summarise_all(~first(.)) %>% as.data.frame %>%
      dplyr::select(isub_long_name,rsub_long_name,n) %>% arrange(desc(n)) %>% head())
  } else {
    print('No incremental mappings found using [top_rnking_rsub2isub].')
  }
  return(bin)
}
