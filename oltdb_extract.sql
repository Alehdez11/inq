-- Initial scope of inquiries.
DROP TABLE IF EXISTS `{table_name}_oltdb_extract`;
CREATE TABLE `{table_name}_oltdb_extract` AS
SELECT DISTINCT bilprsnaddr.rqst_id, bilprsnaddr.rqst_date,
  bilprsnaddr.perm_id, bilevnt.isub_cde, inqsub.isub_long_name
FROM (
  SELECT DISTINCT rqst_id, rqst_date, perm_id, file_src, fulfillment_id, obs_date
  FROM `{source_project}.oltdb.oltdb_personal_addr_cleartext`
  WHERE obs_date != DATE '2023-07-11'
    AND rqst_date >= DATE '{start_date}' AND rqst_date <= DATE '{end_date}'
    AND obs_date >= DATE '{start_date}' AND obs_date <= DATE '{end_date}'
    AND file_src = 'RQST' AND fulfillment_id IN ('turf','ufo')
    AND perm_id IS NOT NULL AND prdt_cde = '07000'
) bilprsnaddr
INNER JOIN (
  SELECT DISTINCT rqst_id, rqst_date, file_src, fulfillment_id, isub_cde, obs_date
  FROM `{source_project}.oltdb.oltdb_event_input_cleartext`
  WHERE rqst_date >= DATE '{start_date}' AND rqst_date <= DATE '{end_date}'
    AND obs_date >= DATE '{start_date}' AND obs_date <= DATE '{end_date}'
    AND file_src = 'RQST' AND fulfillment_id IN ('turf','ufo')
) bilevnt
ON bilprsnaddr.obs_date = bilevnt.obs_date
AND bilprsnaddr.rqst_id = bilevnt.rqst_id
AND bilprsnaddr.rqst_date = bilevnt.rqst_date
AND bilprsnaddr.fulfillment_id = bilevnt.fulfillment_id
AND bilprsnaddr.file_src = bilevnt.file_src
INNER JOIN ({inquiry_subscriber_code_table}) inqsub
ON bilevnt.isub_cde = inqsub.isub_cde;

-- Both uniqueness tests use the same initial table, not sequential subsets.
DROP TABLE IF EXISTS `{table_name}_oltdb_extract_temp`;
CREATE TABLE `{table_name}_oltdb_extract_temp` AS
SELECT DISTINCT inq.* FROM `{table_name}_oltdb_extract` inq
INNER JOIN (
  SELECT rqst_id, COUNT(*) AS n FROM `{table_name}_oltdb_extract` GROUP BY rqst_id
) a ON inq.rqst_id = a.rqst_id AND a.n = 1
INNER JOIN (
  SELECT rqst_date, perm_id, COUNT(*) AS n FROM `{table_name}_oltdb_extract`
  GROUP BY rqst_date, perm_id
) b ON inq.rqst_date = b.rqst_date AND inq.perm_id = b.perm_id AND b.n = 1;
CREATE OR REPLACE TABLE `{table_name}_oltdb_extract` AS
SELECT * FROM `{table_name}_oltdb_extract_temp`;
DROP TABLE IF EXISTS `{table_name}_oltdb_extract_temp`;
