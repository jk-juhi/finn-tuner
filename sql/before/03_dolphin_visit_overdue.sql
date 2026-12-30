CREATE OR REPLACE FUNCTION PDIL_PROD.DIS_CORE_DCHADDONS_DOLPHIN_UTILS.DOLPHIN_VISIT_OVERDUE("STNO" VARCHAR(16777216))
RETURNS TABLE ("STUDY" VARCHAR(16777216), "COUNTRY" VARCHAR(16777216), "INVESTIGATOR_NAME" VARCHAR(16777216), "SITE_NAME" VARCHAR(16777216), "SITE_STATUS" VARCHAR(16777216), "SITE_NUMBER" VARCHAR(16777216), "SUBJECT" VARCHAR(16777216), "COHORT" VARCHAR(16777216), "ARM" VARCHAR(16777216), "SUBJECT_STATUS" VARCHAR(16777216), "VISIT" VARCHAR(16777216), "TARGET_DATE" DATE, "OVERDUE_DATE" DATE, "DAYS_OUTSTANDING" NUMBER(38,0), "OVERDUE_DATE_STATUS" VARCHAR(16777216), "CRF_PAGE_REFERENCE_DATE" DATE, "RAVE_URL_LINK" VARCHAR(16777216))
LANGUAGE SQL
AS '
-- select final columns
SELECT STUDY,
       COUNTRY,
       INVESTIGATOR_NAME,
       SITE_NAME,
       SITE_STATUS,
       SITE_NUMBER,
       CAST(SUBJECT AS VARCHAR) AS SUBJECT,
       COHORT,
       ARM,
       SUBJECT_STATUS,
       VISIT,
       TARGET_DATE_DV AS TARGET_DATE,
       OVERDUE_DATE_DV AS OVERDUE_DATE,
       DAYS_OUTSTANDING,
       OVERDUE_DATE_STATUS,
       CRF_PAGE_REFERENCE_DATE,
       RAVE_URL_LINK FROM (
-- Identify the current inactive visits from data pages, as some studies lack updated data for this datapoint in the subject_visits view.
-- Due to the DCH IT iteration cycle timelines, this serves as a workaround for the identified issues.
WITH TAB_1 AS (SELECT * FROM (
                SELECT DISTINCT STUDY,
                                VISIT_INSTANCE,
                                DCH_SUBJECT_ID,
                                INSTANCE_ID,
                                ACTIVE_UPDATED,
                                ACTIVE_STATUS AS ACTIVE_STATUS_DP,
                                DELETED_STATUS AS DELETED_STATUS_DP,
                                RANK() OVER (PARTITION BY STUDY,DCH_SUBJECT_ID,VISIT_INSTANCE ORDER BY ACTIVE_UPDATED DESC) as SNGNOS,
                 FROM  PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_DATA_PAGES_DOLPHIN
                 WHERE TYPE = ''CRF'' AND FORM = ''VISIT'' AND STUDY = stno)
                 WHERE SNGNOS = 1),

-- Identify current status Notdone visits in datapagerecords as some studies lack updated data for this datapoint in the subject_visits view.
-- Due to the DCH IT iteration cycle timelines, this serves as a workaround for the identified issues.
      TAB_2 AS (SELECT DISTINCT STUDY,
                                CAST(SUBJECT AS VARCHAR) AS SUBJECT,
                                FIELD_RAW AS DP_NOTDN,
                                INSTANCE_ID,
                                RECORD_ID
                FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_DATAPAGERECORDS
                WHERE FORM_FIELD = ''VISIT.NOTDN'' AND FORM = ''VISIT'' and FIELD_RAW = ''1'' AND TYPE = ''CRF'' AND STUDY = stno),

-- Identify current status visit dates in datapagerecords as some studies lack updated data for this datapoint in the subject_visits view.
-- Due to the DCH IT iteration cycle timelines, this serves as a workaround for the identified issues.
      TAB_3 AS (SELECT DISTINCT STUDY,
                                CAST(SUBJECT AS VARCHAR) AS SUBJECT,
                                FIELD_RAW AS DP_VISIT_DT,
                                INSTANCE_ID,
                                RECORD_ID,
                                FORM_FIELD,
                FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_DATAPAGERECORDS
                WHERE FORM = ''VISIT'' AND FORM_FIELD IN (''VISIT.VISD'',''VISIT.VIS_DC'') AND FIELD_RAW IS NOT NULL AND TYPE = ''CRF'' AND STUDY = stno),

   -- Include investigator name in final output
      TAB_4 AS (SELECT DISTINCT STUDY,
                                SITE_NUMBER,
                                INVESTIGATOR_NAME
                FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_STUDY_SITES
                WHERE TYPE = ''CRF'' AND STUDY = stno),
    -- Get site status

     TAB_5 AS (SELECT * FROM (SELECT DISTINCT  CASE WHEN STUDY_NUMBER = ''BO25430'' THEN ''TDM4529g''
                        ELSE STUDY_NUMBER
                        END AS STUDY_NUMBER,
                        STUDY_SITE_NUMBER,
                        SITE_CURRENT_STATUS AS SITE_STATUS
              FROM PDIL_PROD.DIS_CORE_RPT_VIEWS.STUDY_SITE_BV_V1
              WHERE SITE_CURRENT_STATUS NOT IN (''Non-Selected'', ''Cancelled'')
              ORDER BY STUDY_NUMBER, STUDY_SITE_NUMBER)
              WHERE STUDY_NUMBER IN (stno)),

     -- Get cohort

     TAB_6 AS (SELECT DISTINCT STUDYID AS STUDY,
                               CAST(SUBJECT AS VARCHAR) AS SUBJECT,
                               ACTCHRTCOL AS COHORT ,
                               ACTARMCOL AS ARM
                FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_SV_VIEWS.SV_CSDM
                WHERE DOMAIN = ''CSDM'' AND (ACTCHRTCOL IS NOT NULL OR ACTARMCOL IS NOT NULL) AND STUDYID IN (stno)
                ORDER BY STUDYID, SUBJECT),

    -- Get datapage_ID

    TAB_7 AS (SELECT DISTINCT SOURCE_DATA_PAGE_ID,DCH_SUBJECT_VISIT_ID
              FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_DATA_PAGES_DOLPHIN
              WHERE STUDY IN (stno) AND TYPE = ''CRF''  AND FORM = ''VISIT'' AND ACTIVE_STATUS = ''true''
              AND DELETED_STATUS = ''false'')

--Select and derive columns for final outputs
SELECT DISTINCT SV.STUDY,
                SV.STUDY_ENVIRONMENT,
                SV.COUNTRY,
                TAB_4.INVESTIGATOR_NAME,
                SV.SITE_NUMBER,
                SV.SITE_NAME,
                TAB_5.SITE_STATUS,
                CAST(SV.SUBJECT AS VARCHAR) AS SUBJECT,
                TAB_6.COHORT,
                TAB_6.ARM,
                SV.DCH_SUBJECT_ID,
                SV.SUBJECT_STATUS,
                SV.FOLDER_NAME,
                SV.SHORT_NAME AS VISIT_SHORT_NAME,
                SV.VISIT_SEQUENCE_NUMBER,
                CAST(SV.VISIT_SEQUENCE_NUMBER AS int) AS VISIT_NUM,
                SV.VISIT_NAME AS VISIT,
                SV.DCH_SUBJECT_VISIT_ID,
                SV.VISIT_DATE,
                IFF(SV.TARGET_DATE LIKE ''%0001%'', NULL, SV.TARGET_DATE) AS CRF_PAGE_REFERENCE_DATE,
                MAX(SV.TARGET_DATE) OVER (PARTITION BY SV.STUDY, SV.SUBJECT, SV.VISIT_NAME, SV.FOLDER_NAME) AS TARGET_DATE_DV,
                MAX(SV.OVERDUE_DATE) OVER (PARTITION BY SV.STUDY, SV.SUBJECT, SV.VISIT_NAME, SV.FOLDER_NAME) AS OVERDUE_DATE_DV,
                MAX(TAB_3.DP_VISIT_DT) OVER (PARTITION BY SV.STUDY, SV.SUBJECT, SV.VISIT_NAME, SV.FOLDER_NAME) AS VISIT_DATE_DP,
                MAX(TAB_2.DP_NOTDN) OVER (PARTITION BY SV.STUDY, SV.SUBJECT, SV.VISIT_NAME, SV.FOLDER_NAME) AS NOTDN_DP,
                SV.VISIT_NOT_OCCURRED,
                CASE WHEN SV.OVERDUE_DATE <= CURRENT_DATE THEN DATEDIFF(day, SV.OVERDUE_DATE, CURRENT_DATE)
                     WHEN (SV.OVERDUE_DATE >= CURRENT_DATE AND SV.TARGET_DATE <= CURRENT_DATE) THEN DATEDIFF(day, SV.TARGET_DATE, CURRENT_DATE)
                     WHEN (SV.OVERDUE_DATE IS NULL AND SV.TARGET_DATE <= CURRENT_DATE) THEN DATEDIFF(day, SV.TARGET_DATE, CURRENT_DATE)
                ELSE NULL
                END AS DAYS_OUTSTANDING,
                ACTIVE_STATUS_DP,
                SV.ACTIVE_STATUS,
                SV.DELETED_STATUS,
                DELETED_STATUS_DP,
                CASE WHEN SV.OVERDUE_DATE <= CURRENT_DATE THEN ''Overdue''
                     WHEN (SV.OVERDUE_DATE >= CURRENT_DATE AND SV.TARGET_DATE <= CURRENT_DATE) THEN ''Target''
                     WHEN (SV.OVERDUE_DATE IS NULL AND SV.TARGET_DATE <= CURRENT_DATE) THEN ''Overdue''
                  ELSE ''''
                END AS OVERDUE_DATE_STATUS,
                CASE
                    WHEN SV.SOURCE_SYSTEM = ''ep'' THEN CONCAT(''https://rocheepprod.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(TAB_7.SOURCE_DATA_PAGE_ID))
                    WHEN (SV.SOURCE_SYSTEM = ''usma'' OR SV.SOURCE_SYSTEM = ''pdma'') THEN CONCAT(''https://roche-gma.mdsol.com'',''/MedidataRAVE/SelectRole.aspxpage=CRFPage.aspx&DP='',TO_CHAR(TAB_7.SOURCE_DATA_PAGE_ID))
                    WHEN SV.SOURCE_SYSTEM = ''pred'' THEN CONCAT(''https://rochecred.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(TAB_7.SOURCE_DATA_PAGE_ID))
                    WHEN SV.SOURCE_SYSTEM = ''pdgred'' THEN CONCAT(''https://genentech-edc.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(TAB_7.SOURCE_DATA_PAGE_ID))
                    WHEN SV.SOURCE_SYSTEM = ''pdgred-2'' THEN CONCAT(''https://genentech-edc-2.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(TAB_7.SOURCE_DATA_PAGE_ID))
                    WHEN SV.SOURCE_SYSTEM = ''horizon-1'' THEN CONCAT(''https://rochehorizon1.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(TAB_7.SOURCE_DATA_PAGE_ID))
                    WHEN SV.SOURCE_SYSTEM = ''horizon-2'' THEN CONCAT(''https://rochehorizon2.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(TAB_7.SOURCE_DATA_PAGE_ID))
                ELSE ''''
        END AS RAVE_URL_LINK
FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_SUBJECT_VISITS SV
LEFT JOIN TAB_1 ON SV.STUDY = TAB_1.STUDY AND SV.VISIT_NAME = TAB_1.VISIT_INSTANCE AND SV.DCH_SUBJECT_ID = TAB_1.DCH_SUBJECT_ID
LEFT JOIN TAB_2 ON SV.STUDY = TAB_2.STUDY AND SV.SOURCE_VISIT_ID = TAB_2.INSTANCE_ID AND SV.SUBJECT = TAB_2.SUBJECT
LEFT JOIN TAB_3 ON SV.STUDY = TAB_3.STUDY AND SV.SOURCE_VISIT_ID = TAB_3.INSTANCE_ID AND SV.SUBJECT = TAB_3.SUBJECT
LEFT JOIN TAB_4 ON SV.STUDY = TAB_4.STUDY AND SV.SITE_NUMBER  = TAB_4.SITE_NUMBER
LEFT JOIN TAB_5 ON SV.STUDY = TAB_5.STUDY_NUMBER AND SV.SITE_NUMBER = TAB_5.STUDY_SITE_NUMBER
LEFT JOIN TAB_6 ON SV.STUDY = TAB_6.STUDY AND SV.SUBJECT = TAB_6.SUBJECT
LEFT JOIN TAB_7 ON SV.DCH_SUBJECT_VISIT_ID = TAB_7.DCH_SUBJECT_VISIT_ID
WHERE SV.TYPE = ''CRF'' AND SV.STUDY = stno )
-- Filter overdue visits
WHERE SUBJECT is not NULL
AND (VISIT_NOT_OCCURRED IS NULL OR VISIT_NOT_OCCURRED = ''0'')
AND VISIT_DATE IS NULL
AND ACTIVE_STATUS = ''true''
AND DELETED_STATUS = ''false''
AND ACTIVE_STATUS_DP = ''true''
AND DELETED_STATUS_DP = ''false''
AND TARGET_DATE_DV IS NOT NULL
AND NOTDN_DP IS NULL
AND VISIT_DATE_DP IS NULL
AND TARGET_DATE_DV <= CURRENT_DATE

';
