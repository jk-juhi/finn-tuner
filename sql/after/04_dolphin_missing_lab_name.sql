CREATE OR REPLACE FUNCTION PDIL_PROD.DIS_CORE_DCHADDONS_DOLPHIN_UTILS.DOLPHIN_MISSING_LAB_NAME_TEMP("STNO" VARCHAR)
RETURNS TABLE ("STUDY" VARCHAR, "COUNTRY" VARCHAR, "INVESTIGATOR_NAME" VARCHAR, "SITE_NAME" VARCHAR, "SITE_STATUS" VARCHAR, "SITE_NUMBER" VARCHAR, "SUBJECT" VARCHAR, "COHORT" VARCHAR, "ARM" VARCHAR, "SUBJECT_STATUS" VARCHAR, "VISIT" VARCHAR, "VISIT_DATE" DATE, "COLLECTION_DATE" DATE, "FORM_NAME" VARCHAR, "DAYS_OUTSTANDING" NUMBER(9,0), "CRF_PAGE_REFERENCE_DATE" DATE, "RAVE_URL_LINK" VARCHAR)
LANGUAGE SQL
AS '
-- Created By: Charles Ganda
-- Created On: June 30, 2026

-- Updated: CG, Date: June 30, 2026 : Removed unrequired columns to prepare function for Snowflake Cached data.
-- Updated: CG, Date: July 07, 2026 : Performance. Push STNO filter into ss/ca CTEs (was scanning all studies);
--                                    drop dead MIN/MAX aggregates and the resulting GROUP BY (DISTINCT alone
--                                    yields the same grain); simplify TRIM(LAB_NAME) IS NULL to LAB_NAME IS NULL.

  WITH lb AS (
    SELECT DISTINCT
           v.STUDY,
           v.STUDY_ENVIRONMENT,
           v.COUNTRY,
           v.INVESTIGATOR_NAME,
           v.SITE_NUMBER,
           v.SITE_NAME,
           CAST(v.SUBJECT AS VARCHAR) AS SUBJECT,
           v.SUBJECT_STATUS,
           v.VISIT_NUMBER,
           v.VISIT_NAME,
           v.TMPTC,
           v.VISIT_INSTANCE            AS VISIT,
           v.FORM_ID,
           v.FORM,
           v.FORM_NAME,
           v.NOT_DONE,
           v.LAB_NAME,
           v.COLLECTION_DATE,
           COALESCE(v.COLLECTION_DATE, v.VISIT_DATE) AS CRF_PAGE_REFERENCE_DATE,
           v.VISIT_DATE,
           DATEDIFF(''day'', CAST(COALESCE(v.VISIT_DATE, v.COLLECTION_DATE, v.RFSTDTC) AS DATE), CURRENT_DATE()) AS DAYS_OUTSTANDING,
           CASE
            WHEN SOURCE_SYSTEM = ''ep'' THEN CONCAT(''https://rocheepprod.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(FORM_ID))
            WHEN (SOURCE_SYSTEM = ''usma'' OR SOURCE_SYSTEM = ''pdma'') THEN CONCAT(''https://roche-gma.mdsol.com'',''/MedidataRAVE/SelectRole.aspxpage=CRFPage.aspx&DP='',TO_CHAR(FORM_ID))
            WHEN SOURCE_SYSTEM = ''pred'' THEN CONCAT(''https://rochecred.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(FORM_ID))
            WHEN SOURCE_SYSTEM = ''pdgred'' THEN CONCAT(''https://genentech-edc.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(FORM_ID))
            WHEN SOURCE_SYSTEM = ''pdgred-2'' THEN CONCAT(''https://genentech-edc-2.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(FORM_ID))
            WHEN SOURCE_SYSTEM = ''horizon-1'' THEN CONCAT(''https://rochehorizon1.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(FORM_ID))
            WHEN SOURCE_SYSTEM = ''horizon-2'' THEN CONCAT(''https://rochehorizon2.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(FORM_ID))
                ELSE ''''
           END AS RAVE_URL_LINK
    FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_LABS v
    WHERE v.STUDY_ENVIRONMENT = ''prod''
      AND v.STUDY = STNO
      AND v.TYPE = ''CRF''
      AND LENGTH(TRIM(v.ANALYTE_NAME)) > 0
      AND LENGTH(TRIM(v.FIELD_RAW)) > 0
      AND v.LAB_NAME IS NULL
      AND v.FIELD_RADIO_BUTTON IS NULL
  ),
  ss AS (
    SELECT DISTINCT
           CASE WHEN STUDY_NUMBER = ''BO25430'' THEN ''TDM4529g'' ELSE STUDY_NUMBER END AS STUDY_NUMBER,
           STUDY_SITE_NUMBER,
           SITE_CURRENT_STATUS AS SITE_STATUS
    FROM PDIL_PROD.DIS_CORE_RPT_VIEWS.STUDY_SITE_BV_V1
    WHERE SITE_CURRENT_STATUS NOT IN (''Non-Selected'', ''Cancelled'')
      AND (CASE WHEN STUDY_NUMBER = ''BO25430'' THEN ''TDM4529g'' ELSE STUDY_NUMBER END) = STNO
  ),
  ca AS (
    SELECT DISTINCT
           STUDYID,
           CAST(SUBJECT AS VARCHAR) AS SUBJECT_CA,
           ACTCHRTCOL AS COHORT,
           ACTARMCOL  AS ARM
    FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_SV_VIEWS.SV_CSDM
    WHERE DOMAIN = ''CSDM''
      AND (ACTCHRTCOL IS NOT NULL OR ACTARMCOL IS NOT NULL)
      AND STUDYID = STNO
  )
  SELECT
    lb.STUDY,
    lb.COUNTRY,
    lb.INVESTIGATOR_NAME,
    lb.SITE_NAME,
    ss.SITE_STATUS,
    lb.SITE_NUMBER,
    lb.SUBJECT,
    ca.COHORT,
    ca.ARM,
    lb.SUBJECT_STATUS,
    lb.VISIT,
    lb.VISIT_DATE,
    lb.COLLECTION_DATE,
    lb.FORM_NAME,
    lb.DAYS_OUTSTANDING,
    lb.CRF_PAGE_REFERENCE_DATE,
    lb.RAVE_URL_LINK
  FROM lb
  LEFT JOIN ss
    ON lb.STUDY = ss.STUDY_NUMBER
   AND lb.SITE_NUMBER = ss.STUDY_SITE_NUMBER
  LEFT JOIN ca
    ON lb.STUDY = ca.STUDYID
   AND lb.SUBJECT = ca.SUBJECT_CA
';
