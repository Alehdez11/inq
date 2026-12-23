-- Initial many-to-many mapping; preserve the original temporal direction.
DROP TABLE IF EXISTS `{table_name}_inq_g2_mrgd`;
CREATE TABLE `{table_name}_inq_g2_mrgd` AS
SELECT DISTINCT inq.*, acct.*, ABS(DATE_DIFF(acct.open_dte, inq.rqst_date, DAY)) AS date_delta
FROM `{table_name}_oltdb_extract` inq
INNER JOIN `{table_name}_g2_extract` acct
ON `{source_project}.common.Perm2Party`(inq.perm_id) = acct.party_id
AND inq.rqst_date BETWEEN acct.open_dte AND DATE_ADD(acct.open_dte, INTERVAL 15 DAY);

-- Retain all minimum-distance ties, then discard ambiguous requests.
DROP TABLE IF EXISTS `{table_name}_inq_g2_mrgd_temp`;
CREATE TABLE `{table_name}_inq_g2_mrgd_temp` AS
SELECT a.* FROM `{table_name}_inq_g2_mrgd` a
INNER JOIN (SELECT rqst_id, MIN(date_delta) AS date_delta FROM `{table_name}_inq_g2_mrgd` GROUP BY rqst_id) b
ON a.rqst_id = b.rqst_id AND a.date_delta = b.date_delta;
CREATE OR REPLACE TABLE `{table_name}_inq_g2_mrgd` AS SELECT * FROM `{table_name}_inq_g2_mrgd_temp`;
DROP TABLE IF EXISTS `{table_name}_inq_g2_mrgd_temp`;

DROP TABLE IF EXISTS `{table_name}_inq_g2_mrgd_temp2`;
CREATE TABLE `{table_name}_inq_g2_mrgd_temp2` AS
SELECT a.* FROM `{table_name}_inq_g2_mrgd` a
INNER JOIN (SELECT rqst_id, COUNT(*) AS n FROM `{table_name}_inq_g2_mrgd` GROUP BY rqst_id) b
ON a.rqst_id = b.rqst_id AND b.n = 1;
CREATE OR REPLACE TABLE `{table_name}_inq_g2_mrgd` AS SELECT * FROM `{table_name}_inq_g2_mrgd_temp2`;
DROP TABLE IF EXISTS `{table_name}_inq_g2_mrgd_temp2`;

-- Keep only accounts occurring once (original groups by acct_id alone).
DROP TABLE IF EXISTS `{table_name}_inq_g2_mrgd_temp3`;
CREATE TABLE `{table_name}_inq_g2_mrgd_temp3` AS
SELECT a.* FROM `{table_name}_inq_g2_mrgd` a
INNER JOIN (SELECT acct_id, COUNT(*) AS n FROM `{table_name}_inq_g2_mrgd` GROUP BY acct_id) b
ON a.acct_id = b.acct_id AND b.n = 1;
CREATE OR REPLACE TABLE `{table_name}_inq_g2_mrgd` AS SELECT * FROM `{table_name}_inq_g2_mrgd_temp3`;
DROP TABLE IF EXISTS `{table_name}_inq_g2_mrgd_temp3`;
