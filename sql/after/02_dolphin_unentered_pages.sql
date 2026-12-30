CREATE OR REPLACE FUNCTION PDIL_DEV_DCH04.DIS_CORE_DCHADDONS_DOLPHIN_UTILS.DOLPHIN_UNENTERED_PAGES_FINAL("STNO" VARCHAR(16777216))
RETURNS TABLE ("STUDY" VARCHAR(16777216), "COUNTRY" VARCHAR(16777216), "INVESTIGATOR_NAME" VARCHAR(16777216), "SITE_NAME" VARCHAR(16777216), "SITE_STATUS" VARCHAR(16777216), "SITE_NUMBER" VARCHAR(16777216), "SUBJECT" VARCHAR(16777216), "ARM" VARCHAR(16777216), "COHORT" VARCHAR(16777216), "SUBJECT_STATUS" VARCHAR(16777216), "VISIT" VARCHAR(16777216), "VISIT_DATE" DATE, "FORM_NAME" VARCHAR(16777216), "FORM_AUDIT_STATUS" VARCHAR(16777216), "FORM_AUDIT_TIMESTAMP" TIMESTAMP_NTZ(9), "FORM_REPEAT_NUMBER" VARCHAR(16777216), "CONTAINS_CRITICAL_VARIABLE" VARCHAR(16777216), "DAYS_OUTSTANDING" NUMBER(38,0), "VISIT_TYPE" VARCHAR(16777216), "CRF_PAGE_REFERENCE_DATE" DATE, "RAVE_URL_LINK" VARCHAR(16777216))
LANGUAGE SQL
AS '
WITH
RACT AS (
    SELECT DISTINCT STUDY_NUMBER, FORM_OID
    FROM PDIL_PROD.ITR_RDS_RACT_DATA.STUDY_DATA_FIELDS
    WHERE STUDY_NUMBER = STNO
),

SUBJECT_VISIT AS (
    SELECT STUDY,
           CAST(SUBJECT AS VARCHAR) AS SUBJECT,
           VISIT_NAME, TARGET_DATE, OVERDUE_DATE, VISIT_TYPE
    FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_SUBJECT_VISITS
    WHERE STUDY = STNO
      AND ACTIVE_STATUS = true
),

DPR AS (
    SELECT STUDY,
           SOURCE_SYSTEM,
           COUNTRY,
           INVESTIGATOR_NAME,
           SITE_NAME,
           SITE_NUMBER,
           SUBJECT_STATUS,
           CAST(SUBJECT AS VARCHAR) AS SUBJECT,
           VISIT_NAME,
           VISIT_INSTANCE,
           FORM_LONG_NAME,
           FORM,
           FORM_ID,
           FORM_REPEAT_NUMBER,
           FORM_FIELD,
           FIELD_RAW,
           MISSING_CODE,
           VISIT_DATE,
           METADATA_VERSION_ID,
           FORM_NAME AS FORM_NAME_RAW
    FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_DATAPAGERECORDS
    WHERE STUDY = STNO
      AND TYPE  = ''CRF''
      AND FORM NOT IN (''ELTXD'', ''AESTAT'', ''INV'', ''INVS'')
      AND FORM_NAME NOT LIKE ''%Coded''
),

AUD_VISIBLE AS (
    SELECT STUDY, DATAPAGE_ID, FORM_FIELD, AUDIT_SUBCATEGORY_NAME
    FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_AUDIT_RECORDS
    WHERE STUDY = STNO
      AND TYPE  = ''CRF''
      AND AUDIT_SUBCATEGORY_NAME ILIKE ''%visible%''
    QUALIFY ROW_NUMBER() OVER (PARTITION BY STUDY, DATAPAGE_ID, FORM_FIELD
                               ORDER BY SOURCE_TIMESTAMP DESC) = 1
),

FLD AS (
    SELECT STUDY, METADATA_VERSION_ID, FORM_FIELD,
           CONTROL_TYPE, DEFAULT_VALUE, VISIBLE,
           VIEW_RESTRICTION  AS FIELD_VIEW_RESTRICTION,
           ENTRY_RESTRICTION AS FIELD_ENTRY_RESTRICTION
    FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_FIELDS
    WHERE STUDY = STNO AND TYPE = ''CRF''
),

FRM AS (
    SELECT STUDY, METADATA_VERSION_ID, NAME,
           VIEW_RESTRICTION  AS FORM_VIEW_RESTRICTION,
           ENTRY_RESTRICTION AS FORM_ENTRY_RESTRICTION
    FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_FORMS
    WHERE STUDY = STNO AND TYPE = ''CRF''
),

y AS (
    SELECT d.STUDY,
           d.SOURCE_SYSTEM,
           d.COUNTRY,
           d.INVESTIGATOR_NAME,
           d.SITE_NAME,
           d.SITE_NUMBER,
           d.SUBJECT_STATUS,
           d.SUBJECT,
           d.VISIT_NAME,
           d.VISIT_INSTANCE,
           d.FORM_LONG_NAME,
           d.FORM_LONG_NAME AS FORM_NAME,
           d.FORM,
           d.FORM_ID,
           d.FORM_REPEAT_NUMBER,
           d.VISIT_DATE,
           sv.TARGET_DATE,
           sv.OVERDUE_DATE,
           sv.VISIT_TYPE AS VISIT_STATUS,
           d.VISIT_DATE  AS CRF_PAGE_REFERENCE_DATE,
           CASE
               WHEN f.CONTROL_TYPE != ''CheckBox'' AND d.FIELD_RAW    IS NOT NULL AND TRIM(d.FIELD_RAW)    != '''' THEN ''Entered''
               WHEN d.FIELD_RAW IS NOT NULL                                                                        THEN ''Entered''
               WHEN f.CONTROL_TYPE != ''CheckBox'' AND d.MISSING_CODE IS NOT NULL AND TRIM(d.MISSING_CODE) != '''' THEN ''Entered''
               WHEN d.MISSING_CODE IS NOT NULL                                                                     THEN ''Entered''
               WHEN f.CONTROL_TYPE  = ''CheckBox'' AND d.FIELD_RAW = ''1''                                         THEN ''Entered''
               ELSE ''Unentered''
           END AS FIELD_ENTERED,
           -- identical to the original CASE: the audit value wins, else the ALS setup value (#471)
           COALESCE(a.AUDIT_SUBCATEGORY_NAME, f.VISIBLE) AS CURRENT_VISIBLE_STATUS,
           -- 20 ILIKE predicates collapsed to 6 with ILIKE ANY. All four original WHENs returned
           -- ''Remove'', so OR-ing them is equivalent, including the NULL fall-through to ''Keep''.
           -- PDMA studies set INV-1 on every form by design, so form-level INV is ignored there.
           CASE
               WHEN f.FIELD_VIEW_RESTRICTION  ILIKE ANY (''%CRC%'',''%Coordinator%'',''%PI%'',''%Investigator%'',''%INV%'')
                 OR f.FIELD_ENTRY_RESTRICTION ILIKE ANY (''%CRC%'',''%Coordinator%'',''%PI%'',''%Investigator%'',''%INV%'')
                 OR fm.FORM_VIEW_RESTRICTION  ILIKE ANY (''%CRC%'',''%Coordinator%'',''%PI%'',''%Investigator%'')
                 OR fm.FORM_ENTRY_RESTRICTION ILIKE ANY (''%CRC%'',''%Coordinator%'',''%PI%'',''%Investigator%'')
                 OR (d.SOURCE_SYSTEM != ''pdma'' AND fm.FORM_VIEW_RESTRICTION  ILIKE ''%INV%'')
                 OR (d.SOURCE_SYSTEM != ''pdma'' AND fm.FORM_ENTRY_RESTRICTION ILIKE ''%INV%'')
               THEN ''Remove''
               ELSE ''Keep''
           END AS FLAG_RESTRICTION,
           -- Gitlab #424: exclude calendar visits that already have a target date
           CASE
               WHEN d.FORM = ''VISIT'' AND sv.TARGET_DATE IS NULL     THEN ''Keep''
               WHEN d.FORM = ''VISIT'' AND sv.TARGET_DATE IS NOT NULL THEN ''Remove''
               ELSE ''Keep''
           END AS FLAG_VISIT_FORM
    FROM DPR d
    LEFT JOIN AUD_VISIBLE a
           ON d.STUDY      = a.STUDY
          AND d.FORM_ID    = a.DATAPAGE_ID
          AND d.FORM_FIELD = a.FORM_FIELD
    LEFT JOIN FLD f
           ON d.STUDY               = f.STUDY
          AND d.METADATA_VERSION_ID = f.METADATA_VERSION_ID
          AND d.FORM_FIELD          = f.FORM_FIELD
    LEFT JOIN FRM fm
           ON d.STUDY               = fm.STUDY
          AND d.METADATA_VERSION_ID = fm.METADATA_VERSION_ID
          AND d.FORM_NAME_RAW       = fm.NAME
    LEFT JOIN SUBJECT_VISIT sv
           ON d.STUDY          = sv.STUDY
          AND d.VISIT_INSTANCE = sv.VISIT_NAME
          AND d.SUBJECT        = sv.SUBJECT
    WHERE (f.DEFAULT_VALUE IS NULL OR f.DEFAULT_VALUE = ''|'')
      AND FLAG_RESTRICTION         = ''Keep''
      AND CURRENT_VISIBLE_STATUS IN (''Yes'',''SetVisible'')
      AND FLAG_VISIT_FORM          = ''Keep''
),

bb AS (
    SELECT y.STUDY,
           y.SOURCE_SYSTEM,
           y.COUNTRY,
           y.INVESTIGATOR_NAME,
           y.SITE_NAME,
           y.SITE_NUMBER,
           y.SUBJECT_STATUS,
           y.SUBJECT,
           y.VISIT_NAME,
           y.VISIT_INSTANCE,
           y.FORM_LONG_NAME,
           y.FORM_NAME,
           y.FORM,
           y.FORM_ID,
           y.FORM_REPEAT_NUMBER,
           y.VISIT_DATE,
           y.TARGET_DATE,
           y.OVERDUE_DATE,
           y.VISIT_STATUS,
           g.STUDY_NUMBER AS G_STUDY_NUMBER,
           g.FORM_OID     AS G_FORM_OID,
           CASE
               WHEN y.OVERDUE_DATE IS NOT NULL AND y.OVERDUE_DATE <= CURRENT_DATE
                    THEN DATEDIFF(day, y.OVERDUE_DATE, CURRENT_DATE)
               WHEN y.OVERDUE_DATE IS NOT NULL AND y.OVERDUE_DATE >  CURRENT_DATE
                    AND y.TARGET_DATE IS NOT NULL AND y.TARGET_DATE <= CURRENT_DATE
                    THEN DATEDIFF(day, y.TARGET_DATE, CURRENT_DATE)
               WHEN y.OVERDUE_DATE IS NULL
                    AND y.TARGET_DATE IS NOT NULL AND y.TARGET_DATE <= CURRENT_DATE
                    THEN DATEDIFF(day, y.TARGET_DATE, CURRENT_DATE)
               WHEN y.OVERDUE_DATE IS NULL AND y.TARGET_DATE IS NULL
                    AND y.VISIT_DATE IS NOT NULL
                    THEN DATEDIFF(day, y.VISIT_DATE, CURRENT_DATE)
               ELSE 0
           END AS DAYS_OUTSTANDING,
           CASE
               WHEN y.VISIT_STATUS = ''Unscheduled'' AND y.VISIT_DATE IS NOT NULL THEN ''Calendar Visit''
               WHEN y.VISIT_STATUS = ''Unscheduled'' AND y.VISIT_DATE IS NULL     THEN ''Non Calendar Visit''
               WHEN y.VISIT_STATUS = ''Scheduled''                                THEN ''Calendar Visit''
               ELSE ''NA''
           END AS VISIT_TYPE,
           y.CRF_PAGE_REFERENCE_DATE,
           CASE
               WHEN y.SOURCE_SYSTEM = ''ep'' THEN CONCAT(''https://rocheepprod.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(y.FORM_ID))
               WHEN (y.SOURCE_SYSTEM = ''usma'' OR y.SOURCE_SYSTEM = ''pdma'') THEN CONCAT(''https://roche-gma.mdsol.com'',''/MedidataRAVE/SelectRole.aspxpage=CRFPage.aspx&DP='',TO_CHAR(y.FORM_ID))
               WHEN y.SOURCE_SYSTEM = ''pred'' THEN CONCAT(''https://rochecred.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(y.FORM_ID))
               WHEN y.SOURCE_SYSTEM = ''pdgred'' THEN CONCAT(''https://genentech-edc.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(y.FORM_ID))
               WHEN y.SOURCE_SYSTEM = ''pdgred-2'' THEN CONCAT(''https://genentech-edc-2.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(y.FORM_ID))
               WHEN y.SOURCE_SYSTEM = ''horizon-1'' THEN CONCAT(''https://rochehorizon1.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(y.FORM_ID))
               WHEN y.SOURCE_SYSTEM = ''horizon-2'' THEN CONCAT(''https://rochehorizon2.mdsol.com'',''/MedidataRAVE/SelectRole.aspx?page=CRFPage.aspx&DP='',TO_CHAR(y.FORM_ID))
               ELSE ''''
           END AS RAVE_URL_LINK
    FROM y
    LEFT JOIN RACT g
           ON y.STUDY = g.STUDY_NUMBER
          AND y.FORM  = g.FORM_OID
    GROUP BY y.STUDY, y.SOURCE_SYSTEM, y.COUNTRY, y.INVESTIGATOR_NAME, y.SITE_NAME, y.SITE_NUMBER,
             y.SUBJECT_STATUS, y.SUBJECT, y.VISIT_NAME, y.VISIT_INSTANCE, y.FORM_LONG_NAME,
             y.FORM_NAME, y.FORM, y.FORM_REPEAT_NUMBER, y.VISIT_DATE, y.TARGET_DATE,
             y.OVERDUE_DATE, y.VISIT_STATUS, g.STUDY_NUMBER, g.FORM_OID, y.FORM_ID,
             y.CRF_PAGE_REFERENCE_DATE, RAVE_URL_LINK
    HAVING COUNT_IF(y.FIELD_ENTERED = ''Entered'') = 0
),

ca AS (
    SELECT DISTINCT
           STUDYID AS STUDYC,
           CAST(SUBJECT AS VARCHAR) AS SUBJECTC,
           ACTCHRTCOL AS COHORT,
           ACTARMCOL  AS ARM
    FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_SV_VIEWS.SV_CSDM
    WHERE STUDYID = STNO
      AND DOMAIN  = ''CSDM''
      AND (ACTCHRTCOL IS NOT NULL OR ACTARMCOL IS NOT NULL)
),

ss AS (
    SELECT DISTINCT
           CASE WHEN STUDY_NUMBER = ''BO25430'' THEN ''TDM4529g'' ELSE STUDY_NUMBER END AS STUDY_NUMBER,
           STUDY_SITE_NUMBER,
           SITE_CURRENT_STATUS AS SITE_STATUS
    FROM PDIL_PROD.DIS_CORE_RPT_VIEWS.STUDY_SITE_BV_V1
    WHERE SITE_CURRENT_STATUS NOT IN (''Non-Selected'', ''Cancelled'')
      AND (STUDY_NUMBER = STNO OR (STNO = ''TDM4529g'' AND STUDY_NUMBER = ''BO25430''))
),

fi AS (
    SELECT DATAPAGE_ID,
           AUDIT_SUBCATEGORY_NAME AS FORM_AUDIT_STATUS,
           SOURCE_TIMESTAMP       AS FORM_AUDIT_TIMESTAMP
    FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_AUDIT_FORMS
    WHERE STUDY = STNO AND TYPE = ''CRF''
    QUALIFY ROW_NUMBER() OVER (PARTITION BY STUDY, DATAPAGE_ID ORDER BY SOURCE_TIMESTAMP DESC) = 1
)

SELECT bb.STUDY,
       bb.COUNTRY,
       bb.INVESTIGATOR_NAME,
       bb.SITE_NAME,
       ss.SITE_STATUS,
       bb.SITE_NUMBER,
       bb.SUBJECT,
       ca.ARM,
       ca.COHORT,
       bb.SUBJECT_STATUS,
       bb.VISIT_INSTANCE AS VISIT,
       bb.VISIT_DATE,
       bb.FORM_NAME,
       fi.FORM_AUDIT_STATUS,
       fi.FORM_AUDIT_TIMESTAMP,
       bb.FORM_REPEAT_NUMBER,
       CASE
           WHEN bb.STUDY = bb.G_STUDY_NUMBER AND bb.FORM = bb.G_FORM_OID THEN ''TRUE''
           WHEN (SELECT COUNT(*) FROM RACT) > 0                          THEN ''FALSE''
           ELSE ''NA''
       END AS CONTAINS_CRITICAL_VARIABLE,
       bb.DAYS_OUTSTANDING,
       bb.VISIT_TYPE,
       bb.CRF_PAGE_REFERENCE_DATE,
       bb.RAVE_URL_LINK
FROM bb
LEFT JOIN ca ON bb.STUDY = ca.STUDYC       AND bb.SUBJECT     = ca.SUBJECTC
LEFT JOIN ss ON bb.STUDY = ss.STUDY_NUMBER AND bb.SITE_NUMBER = ss.STUDY_SITE_NUMBER
LEFT JOIN fi ON fi.DATAPAGE_ID = bb.FORM_ID
';
