CREATE OR REPLACE FUNCTION PDIL_DEV_DCH04.DIS_CORE_DCHADDONS_DOLPHIN_UTILS.DOLPHIN_NON_CONFORMANT_FIELDS_FINAL("STNO" VARCHAR)
RETURNS TABLE ("STUDY" VARCHAR, "COUNTRY" VARCHAR, "INVESTIGATOR_NAME" VARCHAR, "SITE_NAME" VARCHAR, "SITE_STATUS" VARCHAR, "SITE_NUMBER" VARCHAR, "SUBJECT" VARCHAR, "COHORT" VARCHAR, "ARM" VARCHAR, "SUBJECT_STATUS" VARCHAR, "VISIT" VARCHAR, "VISIT_DATE" DATE, "FORM_NAME" VARCHAR, "RECORD_POSITION" VARCHAR, "FIELD" VARCHAR, "FIELD_VALUE" VARCHAR, "CRITICAL_VARIABLE" VARCHAR, "CRF_PAGE_REFERENCE_DATE" DATE, "RAVE_URL_LINK" VARCHAR)
LANGUAGE SQL
AS '
  WITH nc AS (
    SELECT DISTINCT
           d.STUDY,
           d.SOURCE_SYSTEM,
           d.COUNTRY,
           d.INVESTIGATOR_NAME,
           d.SITE_NAME,
           d.SITE_NUMBER,
           CAST(d.SUBJECT AS VARCHAR) AS SUBJECT,
           d.SUBJECT_STATUS,
           d.VISIT_INSTANCE,
           d.VISIT_DATE,
           d.FORM_NAME,
           d.FORM,
           d.FIELD_LABEL,
           d.FIELD_NAME,
           d.FIELD_RAW,
           d.FORM_ID,
           d.RECORD_ID,
           d.RECORD_POSITION
    FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_DATAPAGERECORDS d
    WHERE d.STUDY = STNO
      AND d.TYPE = ''CRF''
      AND d.SOURCE_CONFORMANCE_FLAG = FALSE
  ),
  cdf AS (
    SELECT FORM_OID,
           FIELD_OID
    FROM PDIL_PROD.ITR_RDS_RACT_DATA.STUDY_DATA_FIELDS
    WHERE STUDY_NUMBER = STNO
    QUALIFY ROW_NUMBER() OVER (PARTITION BY FORM_OID, FIELD_OID ORDER BY FIELD_OID) = 1
  ),
  rf AS (
    SELECT COUNT(*) > 0 AS IS_RACT_STUDY
    FROM cdf
  ),
  ss AS (
    SELECT DISTINCT
           CASE WHEN STUDY_NUMBER = ''BO25430'' THEN ''TDM4529g'' ELSE STUDY_NUMBER END AS STUDY_NUMBER,
           STUDY_SITE_NUMBER,
           SITE_CURRENT_STATUS AS SITE_STATUS
    FROM PDIL_PROD.DIS_CORE_RPT_VIEWS.STUDY_SITE_BV_V1
    WHERE STUDY_NUMBER = STNO
      AND SITE_CURRENT_STATUS NOT IN (''Non-Selected'', ''Cancelled'')
  ),
  ca AS (
    SELECT DISTINCT
           CAST(SUBJECT AS VARCHAR) AS SUBJECT_CA,
           ACTCHRTCOL AS COHORT,
           ACTARMCOL  AS ARM
    FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_SV_VIEWS.SV_CSDM
    WHERE STUDYID = STNO
      AND DOMAIN = ''CSDM''
      AND (ACTCHRTCOL IS NOT NULL OR ACTARMCOL IS NOT NULL)
  ),
  cd AS (
    SELECT FORM_ID,
           RECORD_ID,
           CRF_PAGE_REFERENCE_DATE
    FROM PDIL_PROD.DIS_CORE_DCHADDONS_DOLPHIN_VIEWS.DOLPHIN_CRF_PAGE_REFERENCE_DATE
    WHERE STUDY = STNO
    QUALIFY ROW_NUMBER() OVER (PARTITION BY FORM_ID, RECORD_ID, CRF_PAGE_REFERENCE_DATE
                               ORDER BY CRF_PAGE_REFERENCE_DATE) = 1
  )
  SELECT DISTINCT
         nc.STUDY,
         nc.COUNTRY,
         nc.INVESTIGATOR_NAME,
         nc.SITE_NAME,
         ss.SITE_STATUS,
         nc.SITE_NUMBER,
         nc.SUBJECT,
         ca.COHORT,
         ca.ARM,
         nc.SUBJECT_STATUS,
         CAST(nc.VISIT_INSTANCE AS VARCHAR)  AS VISIT,
         nc.VISIT_DATE,
         nc.FORM_NAME,
         CAST(nc.RECORD_POSITION AS VARCHAR) AS RECORD_POSITION,
         nc.FIELD_LABEL AS FIELD,
         nc.FIELD_RAW   AS FIELD_VALUE,
         CASE
           WHEN rf.IS_RACT_STUDY
             THEN CASE WHEN cdf.FIELD_OID IS NOT NULL THEN ''Yes'' ELSE ''No'' END
           ELSE ''NA''
         END AS CRITICAL_VARIABLE,
         cd.CRF_PAGE_REFERENCE_DATE,
         CASE nc.SOURCE_SYSTEM
           WHEN ''ep''        THEN CONCAT(''https://rocheepprod.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(nc.FORM_ID))
           WHEN ''usma''      THEN CONCAT(''https://roche-gma.mdsol.com'',''/MedidataRAVE/SelectRole.aspxpage=CRFPage.aspx&DP='',TO_CHAR(nc.FORM_ID))
           WHEN ''pdma''      THEN CONCAT(''https://roche-gma.mdsol.com'',''/MedidataRAVE/SelectRole.aspxpage=CRFPage.aspx&DP='',TO_CHAR(nc.FORM_ID))
           WHEN ''pred''      THEN CONCAT(''https://rochecred.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(nc.FORM_ID))
           WHEN ''pdgred''    THEN CONCAT(''https://genentech-edc.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(nc.FORM_ID))
           WHEN ''pdgred-2''  THEN CONCAT(''https://genentech-edc-2.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(nc.FORM_ID))
           WHEN ''horizon-1'' THEN CONCAT(''https://rochehorizon1.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(nc.FORM_ID))
           WHEN ''horizon-2'' THEN CONCAT(''https://rochehorizon2.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(nc.FORM_ID))
           ELSE ''''
         END AS RAVE_URL_LINK
  FROM nc
  CROSS JOIN rf
  LEFT JOIN ss
    ON nc.STUDY = ss.STUDY_NUMBER
   AND nc.SITE_NUMBER = ss.STUDY_SITE_NUMBER
  LEFT JOIN ca
    ON nc.SUBJECT = ca.SUBJECT_CA
  LEFT JOIN cdf
    ON nc.FORM = cdf.FORM_OID
   AND nc.FIELD_NAME = cdf.FIELD_OID
  LEFT JOIN cd
    ON nc.FORM_ID = cd.FORM_ID
   AND nc.RECORD_ID = cd.RECORD_ID
';
