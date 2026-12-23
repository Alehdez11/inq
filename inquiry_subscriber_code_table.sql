SELECT DISTINCT b.*
FROM (
  SELECT DISTINCT isub_cde, isub_long_name
  FROM (
    SELECT inq_sub_cde AS isub_cde, TRIM(sub_lng_nme) AS isub_long_name,
      ROW_NUMBER() OVER (PARTITION BY inq_sub_cde ORDER BY upd_tsp DESC) AS rid
    FROM `{source_project}.common.inquiry_subcode`
    WHERE TRIM(sub_lng_nme) NOT IN ('TRANSUNION INTERACTIVE','KARMATUITEST','TRANSUNION','')
      AND inq_sub_cde != 'A3148130'
      AND TRIM(sub_lng_nme) NOT LIKE '%TRANSUNION%'
  ) a WHERE rid = 1
) b
INNER JOIN (
  SELECT DISTINCT isub_cde FROM (
    SELECT isub_cde, inq_tsp FROM `{source_project}.g2.credit_inq_1`
    UNION ALL SELECT isub_cde, inq_tsp FROM `{source_project}.g2.credit_inq_2`
    UNION ALL SELECT isub_cde, inq_tsp FROM `{source_project}.g2.credit_inq_3`
    UNION ALL SELECT isub_cde, inq_tsp FROM `{source_project}.g2.credit_inq_4`
  ) WHERE EXTRACT(YEAR FROM inq_tsp) >= 2022
) c ON b.isub_cde = c.isub_cde
