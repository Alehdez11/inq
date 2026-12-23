-- Initial scope of tradelines; preserve original CASE precedence.
DROP TABLE IF EXISTS `{table_name}_g2_extract`;
CREATE TABLE `{table_name}_g2_extract` AS
SELECT * FROM (
  SELECT DISTINCT party_id, acct_id, open_dte,
    rsub_base_cde, rsub_sfx_cde, rsub_long_name, rsub_short_name,
    CASE
      WHEN trade_lob_auto = 1 THEN 'AUTO'
      WHEN trade_lob_card = 1 THEN 'CARD'
      WHEN trade_lob_retail = 1 THEN 'RETAIL'
      WHEN trade_lob_personal_loan_unsecured = 1 THEN 'UNSECURED'
      WHEN trade_lob_studentloan = 1 THEN 'STUDENT'
      WHEN trade_lob_personal_loan_secured = 1 THEN 'SECURED'
      WHEN trade_lob_mortgage = 1 THEN 'MORTGAGE'
      ELSE 'OTHER' END AS trade_lob
  FROM (
    SELECT DISTINCT acct.party_id, acct.acct_id, acct.open_dte,
      acct.rsub_base_cde, acct.rsub_sfx_cde,
      ref_repsub.rsub_long_name, ref_repsub.rsub_short_name,
      CASE
        WHEN acct.acct_typ_cde IN ('AL','AU') THEN 1
        WHEN acct.acct_typ_cde IN ('LE') AND acct.porf_typ_cde IN ('I')
          AND ref_repsub.kob_posn_1_cde IN ('A') AND ref_repsub.kob_posn_2_cde IN ('A','C','L','N','U','Z') THEN 1
        WHEN acct.acct_typ_cde IN ('LE') AND acct.porf_typ_cde IN ('I')
          AND ref_repsub.kob_posn_1_cde IN ('B','F','Q','Z') AND ref_repsub.kob_posn_2_cde IN ('A') THEN 1
        ELSE 0 END AS trade_lob_auto,
      CASE WHEN ref_repsub.kob_posn_1_cde IN ('B','F','N','Q')
        AND acct.porf_typ_cde IN ('R','O','C') AND acct.acct_typ_cde IN ('BC','CB','CC','SC','FX') THEN 1
        ELSE 0 END AS trade_lob_card,
      CASE
        WHEN acct.porf_typ_cde NOT IN ('R','O','C') THEN 0
        WHEN ref_repsub.kob_posn_1_cde IN ('C','D','G','H','J','L','T') THEN 1
        WHEN ref_repsub.kob_posn_1_cde = 'A' AND ref_repsub.kob_posn_2_cde IN ('P','R','T') THEN 1
        WHEN ref_repsub.kob_posn_1_cde = 'S' AND ref_repsub.kob_posn_2_cde IN ('G','Z') THEN 1
        WHEN acct.acct_typ_cde IN ('HG','CH') THEN 1 ELSE 0 END AS trade_lob_retail,
      CASE WHEN acct.porf_typ_cde IN ('I') AND ref_repsub.kob_posn_1_cde != 'E'
        AND acct.acct_typ_cde IN ('US','NT','CO') THEN 1 ELSE 0 END AS trade_lob_personal_loan_unsecured,
      CASE WHEN acct.porf_typ_cde IN ('I') AND acct.acct_typ_cde IN ('AX','CI','GS','HG','IS','MB','PS','RD','SE','SH','SO','TS') THEN 1
        ELSE 0 END AS trade_lob_personal_loan_secured,
      CASE WHEN actv.gnrc_rem_cde IN ('NIR','SLP') THEN 1
        WHEN actv.rte_rem_cde IN ('SGL') THEN 1
        WHEN acct.acct_typ_cde IN ('ST') THEN 1
        WHEN ref_repsub.kob_posn_1_cde IN ('E') AND acct.acct_typ_cde IN ('NT') THEN 1
        ELSE 0 END AS trade_lob_studentloan,
      CASE WHEN (acct.porf_typ_cde IN ('M') OR acct.acct_typ_cde IN ('CV','CY','FL','FR','RE','RM','VM'))
        AND acct.acct_typ_cde NOT IN ('FI','HE','HI','RL','SI','SM') THEN 1 ELSE 0 END AS trade_lob_mortgage
      -- TODO: habilitar ambas referencias obs_date cuando se confirme su existencia/equivalencia en G2.
      -- , acct.obs_date
    FROM (
      SELECT * FROM `{source_project}.g2.account`
      WHERE acct_cls_cde = 1 AND ecoa_cde = 'I'
        AND open_dte >= DATE '{start_date}'
        AND open_dte <= DATE_ADD(DATE '{end_date}', INTERVAL 15 DAY)
    ) acct
    INNER JOIN `{source_project}.g2.acct_acty` actv
      ON acct.party_id = actv.party_id AND acct.acct_id = actv.acct_id
      -- AND acct.obs_date = actv.obs_date
      -- Excepcion temporal autorizada: sin fecha puede haber multiplicacion/asociacion temporal incorrecta.
    INNER JOIN (
      SELECT DISTINCT rsubbasecde AS rsub_base_cde, rsubsfxcde AS rsub_sfx_cde,
        kindofbuscdeposn1 AS kob_posn_1_cde, kindofbuscdeposn2 AS kob_posn_2_cde,
        TRIM(rsublongnme) AS rsub_long_name, TRIM(rsubshrtnme) AS rsub_short_name
      FROM `{source_project}.common.ref_reporting_subscriber`
    ) ref_repsub ON acct.rsub_base_cde = ref_repsub.rsub_base_cde
       AND acct.rsub_sfx_cde = ref_repsub.rsub_sfx_cde
  ) g2
) df WHERE trade_lob IN ({lobs_});
