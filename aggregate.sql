DROP TABLE IF EXISTS `{table_name}`;
CREATE TABLE `{table_name}` AS
SELECT isub_cde, isub_long_name, rsub_base_cde, rsub_sfx_cde, rsub_long_name, COUNT(*) AS n
FROM `{table_name}_inq_g2_mrgd`
GROUP BY 1,2,3,4,5;
DROP TABLE IF EXISTS `{table_name}_oltdb_extract`;
DROP TABLE IF EXISTS `{table_name}_g2_extract`;
DROP TABLE IF EXISTS `{table_name}_inq_g2_mrgd`;
