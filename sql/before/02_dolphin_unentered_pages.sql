CREATE OR REPLACE FUNCTION PDIL_PROD.DIS_CORE_DCHADDONS_DOLPHIN_UTILS.DOLPHIN_UNENTERED_PAGES_TEMP("STNO" VARCHAR(16777216))
RETURNS TABLE ("STUDY" VARCHAR(16777216), "COUNTRY" VARCHAR(16777216), "INVESTIGATOR_NAME" VARCHAR(16777216), "SITE_NAME" VARCHAR(16777216), "SITE_STATUS" VARCHAR(16777216), "SITE_NUMBER" VARCHAR(16777216), "SUBJECT" VARCHAR(16777216), "COHORT" VARCHAR(16777216), "ARM" VARCHAR(16777216), "SUBJECT_STATUS" VARCHAR(16777216), "VISIT" VARCHAR(16777216), "VISIT_DATE" DATE, "FORM_NAME" VARCHAR(16777216), "FORM_AUDIT_STATUS" VARCHAR(16777216), "FORM_AUDIT_TIMESTAMP" TIMESTAMP_NTZ(9), "FORM_REPEAT_NUMBER" VARCHAR(16777216), "CONTAINS_CRITICAL_VARIABLE" VARCHAR(16777216), "DAYS_OUTSTANDING" NUMBER(38,0), "VISIT_TYPE" VARCHAR(16777216), "CRF_PAGE_REFERENCE_DATE" DATE, "RAVE_URL_LINK" VARCHAR(16777216))
LANGUAGE SQL
AS '

-- Created By: Charles Ganda
-- Created On: June 30, 2026

-- Select final output
SELECT  STUDY,
        COUNTRY,
        INVESTIGATOR_NAME,
        SITE_NAME,
        SITE_STATUS,
        SITE_NUMBER,
        SUBJECT,
        ARM,
        COHORT,
        SUBJECT_STATUS,
        VISIT_INSTANCE AS VISIT,
        VISIT_DATE,
        FORM_NAME,
        FORM_AUDIT_STATUS,
        FORM_AUDIT_TIMESTAMP,
        FORM_REPEAT_NUMBER,
        CONTAINS_CRITICAL_VARIABLE,
        DAYS_OUTSTANDING,
        VISIT_TYPE,
        CRF_PAGE_REFERENCE_DATE,
        RAVE_URL_LINK FROM (

-- Select actived subject records in VW_SUBJECT_VISIT
-- Info use to derive carlendar and non calendar visits

WITH subject_visit AS (
    SELECT STUDY, CAST(SUBJECT AS VARCHAR) AS SUBJECT, VISIT_NAME, TARGET_DATE, OVERDUE_DATE, VISIT_TYPE, ACTIVE_STATUS
    FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_SUBJECT_VISITS
    WHERE STUDY = STNO AND ACTIVE_STATUS = true
),
-- Create table x, merge VW_DATAPAGERECORDS with VW_SUBJECT_VISITS, VW_FIELDS and VW_FORMS.
-- Filter the form which should be excluded from the unentered page report.
x AS (
SELECT T1.STUDY,
       T1.SOURCE_SYSTEM,
       T1.COUNTRY,
       T1.INVESTIGATOR_NAME,
       T1.SITE_NAME,
       T1.SITE_NUMBER,
       T1.SUBJECT_STATUS,
       CAST(T1.SUBJECT AS VARCHAR) AS SUBJECT,
       T1.VISIT_NAME,
       T1.VISIT_INSTANCE,
       T1.FORM_LONG_NAME,
       T1.FORM_LONG_NAME AS FORM_NAME,
       T1.FORM,
       T1.FORM_ID,
       T1.FORM_REPEAT_NUMBER,
       T1.RECORD_ID,
       T1.FORM_FIELD,
       T1.FIELD_RAW,
       T1.MISSING_CODE,
       T1.VISIT_DATE,
       subject_visit.TARGET_DATE,
       subject_visit.OVERDUE_DATE,
       subject_visit.VISIT_TYPE AS VISIT_STATUS,
       T3.CONTROL_TYPE,
       T3.DEFAULT_VALUE,
       T3.VISIBLE,
       T3.VIEW_RESTRICTION AS FIELD_VIEW_RESTRICTION,
       T3.ENTRY_RESTRICTION AS FIELD_ENTRY_RESTRICTION,
       T4.VIEW_RESTRICTION AS FORM_VIEW_RESTRICTION,
       T4.ENTRY_RESTRICTION AS FORM_ENTRY_RESTRICTION,
       T1.VISIT_DATE AS CRF_PAGE_REFERENCE_DATE,
       T5.AUDIT_SUBCATEGORY_NAME
FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_DATAPAGERECORDS T1
-- Join T5(VW_AUDIT_RECORDS ORDER BY SOURCE_TIMESTAMP DESC, get the reocrd which SOURCE_TIMESTAMP is the biggest.)
-- T5 has the field VISIBLE/INVISIBLE information
-- (Update in July 2025, for #471)
-- deal with VW_AUDIT_RECORDS as T5
FULL JOIN (
	SELECT
        STUDY,
        DATAPAGE_ID,
        FORM_FIELD,
        AUDIT_SUBCATEGORY_NAME
    FROM (
        SELECT
            STUDY,
            SOURCE_TIMESTAMP,
            DATAPAGE_ID,
            FORM_FIELD,
            AUDIT_SUBCATEGORY_NAME,
            ROW_NUMBER() OVER (
                PARTITION BY STUDY, DATAPAGE_ID, FORM_FIELD
                ORDER BY SOURCE_TIMESTAMP DESC
            ) AS rn
        FROM
            PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_AUDIT_RECORDS
        WHERE AUDIT_SUBCATEGORY_NAME ILIKE ''%visible%''
AND TYPE = ''CRF''
AND STUDY = STNO ) ranked_records
    WHERE rn = 1  -- get the most recent record.
) T5 ON
    T1.STUDY = T5.STUDY
    AND T1.FORM_ID = T5.DATAPAGE_ID
    AND T1.FORM_FIELD = T5.FORM_FIELD
-- T3 has the field initial setup information, like DEFAULT, VISIBLE and FIELD RESTRICTION, the same as ALS/database setup.

LEFT JOIN (SELECT * FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_FIELDS WHERE STUDY = STNO AND TYPE = ''CRF'') T3
ON T1.STUDY = T3.STUDY AND T1.METADATA_VERSION_ID = T3.METADATA_VERSION_ID AND T1.FORM_FIELD = T3.FORM_FIELD
-- T4 has the form initial setup information, like FORM RESTRICTION, the same as ALS/database setup.

LEFT JOIN (SELECT * FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_FORMS WHERE STUDY = STNO AND TYPE = ''CRF'') T4
ON T1.STUDY = T4.STUDY AND T1.METADATA_VERSION_ID = T4.METADATA_VERSION_ID AND T1.FORM_NAME = T4.NAME

-- subject_visit has the subject visit information, like TARGET_DATE, OVERDUE_DATE, VISIT_STATUS.
LEFT JOIN subject_visit
ON T1.STUDY = subject_visit.STUDY AND T1.VISIT_INSTANCE = subject_visit.VISIT_NAME AND T1.SUBJECT = subject_visit.SUBJECT

WHERE T1.STUDY = STNO AND T1.TYPE = ''CRF'' AND T1.FORM NOT IN (''ELTXD'', ''AESTAT'',''INV'',''INVS'') AND T1.FORM_NAME NOT LIKE (''%Coded'')

),
-- Create field FIELD_ENTERED: Either FIELD_RAW or MISSING_CODE is not blank, then the field was entered with data.
-- To ensure there is no view restriction or entry restriction form and fields in the table.
-- To exclude the invisible fields from the table.
t AS (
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
       FORM_NAME,
       FORM,
       FORM_ID,
       FORM_REPEAT_NUMBER,
       RECORD_ID,
       FORM_FIELD,
       FIELD_RAW,
       MISSING_CODE,
       VISIT_DATE,
       TARGET_DATE,
       OVERDUE_DATE,
       VISIT_STATUS,
       FIELD_VIEW_RESTRICTION,
       FIELD_ENTRY_RESTRICTION,
       FORM_VIEW_RESTRICTION,
       FORM_ENTRY_RESTRICTION,
       CONTROL_TYPE,
       DEFAULT_VALUE,
       -- VISIBLE,
       CRF_PAGE_REFERENCE_DATE,
    CASE
         WHEN CONTROL_TYPE != ''CheckBox'' AND FIELD_RAW IS NOT NULL AND trim(FIELD_RAW) != '''' THEN ''Entered''
         WHEN FIELD_RAW IS NOT NULL THEN ''Entered''
         WHEN CONTROL_TYPE != ''CheckBox'' AND MISSING_CODE IS NOT NULL AND trim(MISSING_CODE) != '''' THEN ''Entered''
         WHEN MISSING_CODE IS NOT NULL THEN ''Entered''
         WHEN CONTROL_TYPE = ''CheckBox'' AND FIELD_RAW = ''1'' THEN ''Entered''
         ELSE ''Unentered''
     END AS FIELD_ENTERED,
    -- New field added for field VISIBLE/INVISIBLE status.
    -- (Update in July 2025, for #471)
     CASE
         WHEN AUDIT_SUBCATEGORY_NAME IS NULL THEN VISIBLE
         WHEN AUDIT_SUBCATEGORY_NAME IS NOT NULL THEN AUDIT_SUBCATEGORY_NAME
     END AS CURRENT_VISIBLE_STATUS,
    CASE
         WHEN FIELD_VIEW_RESTRICTION ILIKE ''%CRC%''
              OR FORM_VIEW_RESTRICTION ILIKE ''%CRC%''
              OR FIELD_ENTRY_RESTRICTION ILIKE ''%CRC%''
              OR FORM_ENTRY_RESTRICTION ILIKE ''%CRC%''
         THEN ''Remove''

         WHEN FIELD_VIEW_RESTRICTION ILIKE ''%Coordinator%''
              OR FORM_VIEW_RESTRICTION ILIKE ''%Coordinator%''
              OR FIELD_ENTRY_RESTRICTION ILIKE ''%Coordinator%''
              OR FORM_ENTRY_RESTRICTION ILIKE ''%Coordinator%''
         THEN ''Remove''

         WHEN FIELD_VIEW_RESTRICTION ILIKE ''%PI%''
              OR FORM_VIEW_RESTRICTION ILIKE ''%PI%''
              OR FIELD_ENTRY_RESTRICTION ILIKE ''%PI%''
              OR FORM_ENTRY_RESTRICTION ILIKE ''%PI%''
         THEN ''Remove''

         WHEN FIELD_VIEW_RESTRICTION ILIKE ''%Investigator%''
              OR FORM_VIEW_RESTRICTION ILIKE ''%Investigator%''
              OR FIELD_ENTRY_RESTRICTION ILIKE ''%Investigator%''
              OR FORM_ENTRY_RESTRICTION ILIKE ''%Investigator%''
         THEN ''Remove''

         -- Refer to Implementation Plan for Ongoing Studies in PDMA URL, all the forms need to set INV-1 entry restriction.
         -- So in the code, if SOURCE_SYSTEM = pdma, the forms still included in the unentered page check pool.
         -- For other URL studies, if FIELD_ENTRY_RESTRICTION ILIKE INV%, excluded from the check pool.
         -- It is a common issue for PDMA studies, have many forms view_restriction with INV-1.


        WHEN FIELD_VIEW_RESTRICTION ILIKE ''%INV%''
              OR (SOURCE_SYSTEM != ''pdma'' AND FORM_VIEW_RESTRICTION ILIKE ''%INV%'')
            --OR FORM_VIEW_RESTRICTION ILIKE ''%INV%''
            --OR FORM_VIEW_RESTRICTION ILIKE ''%INV%''
              OR FIELD_ENTRY_RESTRICTION ILIKE ''%INV%''
            --OR FIELD_ENTRY_RESTRICTION ILIKE ''%INV%''
              OR (SOURCE_SYSTEM != ''pdma'' AND FORM_ENTRY_RESTRICTION ILIKE ''%INV%'')
            --OR (SOURCE_SYSTEM != ''pdma'' AND FORM_ENTRY_RESTRICTION ILIKE ''%INV%'')

         THEN ''Remove''
         ELSE ''Keep''
      END AS FLAG_RESTRICTION,
      -- Gitlab issue #424; Exclude carlendar visit when the target date is not null
      CASE WHEN FORM = ''VISIT'' AND TARGET_DATE IS NULL THEN ''Keep''
           WHEN FORM = ''VISIT'' AND TARGET_DATE IS NOT NULL THEN ''Remove''
      ELSE  ''Keep''
      END AS FLAG_VISIT_FORM
 FROM x
 WHERE (DEFAULT_VALUE IS NULL OR DEFAULT_VALUE = ''|'')
 AND FLAG_RESTRICTION = ''Keep''
 -- Filter out the CURRENT_VISIBLE_STATUS equal to ''Yes'' or ''SetVisible''
 -- (Update in July 2025, for #471)
 AND CURRENT_VISIBLE_STATUS in (''Yes'',''SetVisible'')
 ),
  -- Gitlab issue #424 exclusion
 y AS (SELECT *
       FROM t
       WHERE FLAG_VISIT_FORM = ''Keep''),

-- To get the information if the study with critical data.
rs AS (
		SELECT DISTINCT
			STUDY_NUMBER,
		   ''TRUE'' AS RACT_STUDY
		   FROM
        PDIL_PROD.ITR_RDS_RACT_DATA.STUDY_DATA_FIELDS
        WHERE STUDY_NUMBER = STNO),
g AS (
    SELECT DISTINCT
        STUDY_NUMBER,
        FORM_OID
    FROM PDIL_PROD.ITR_RDS_RACT_DATA.STUDY_DATA_FIELDS
    WHERE STUDY_NUMBER = STNO
)
SELECT  y.STUDY,
        y.COUNTRY,
        y.INVESTIGATOR_NAME,
        y.SITE_NAME,
        y.SITE_NUMBER,
        y.SUBJECT_STATUS,
        CAST(y.SUBJECT AS VARCHAR) AS SUBJECT,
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
CASE
    WHEN y.OVERDUE_DATE IS NOT NULL
         AND y.OVERDUE_DATE <= CURRENT_DATE
         THEN DATEDIFF(''day'', y.OVERDUE_DATE, CURRENT_DATE)

    WHEN y.OVERDUE_DATE IS NOT NULL
         AND y.OVERDUE_DATE >  CURRENT_DATE
         AND y.TARGET_DATE   IS NOT NULL
         AND y.TARGET_DATE   <= CURRENT_DATE
         THEN DATEDIFF(''day'', y.TARGET_DATE, CURRENT_DATE)

    WHEN y.OVERDUE_DATE IS NULL
         AND y.TARGET_DATE  IS NOT NULL
         AND y.TARGET_DATE  <= CURRENT_DATE
         THEN DATEDIFF(''day'', y.TARGET_DATE, CURRENT_DATE)

    WHEN y.OVERDUE_DATE IS NULL
         AND y.TARGET_DATE  IS NULL
         AND y.VISIT_DATE   IS NOT NULL
         THEN DATEDIFF(''day'', y.VISIT_DATE, CURRENT_DATE)

ELSE 0
END AS DAYS_OUTSTANDING,

  -- Gitlab issue #461, inclusion of visits as defined in guidance
    CASE
         WHEN VISIT_STATUS = ''Unscheduled'' AND y.VISIT_DATE IS NOT NULL  THEN ''Calendar Visit''
         WHEN VISIT_STATUS = ''Unscheduled'' AND y.VISIT_DATE IS NULL THEN ''Non Calendar Visit''
         WHEN VISIT_STATUS = ''Scheduled'' AND y.VISIT_DATE IS NOT NULL  THEN ''Calendar Visit''
         WHEN VISIT_STATUS = ''Scheduled'' AND y.VISIT_DATE IS NULL  THEN ''Calendar Visit''
       ELSE ''NA''
    END AS VISIT_TYPE,

    CASE
        WHEN y.STUDY = g.STUDY_NUMBER AND y.FORM = g.FORM_OID THEN ''TRUE''
        WHEN rs.RACT_STUDY = ''TRUE'' THEN ''FALSE''
        ELSE ''NA''
    END AS CONTAINS_CRITICAL_VARIABLE,

       COUNT(CASE WHEN y.FIELD_ENTERED = ''Entered'' THEN 1 ELSE NULL END) as count,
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

LEFT JOIN RS ON rs.STUDY_NUMBER = y.STUDY
LEFT JOIN g  ON y.STUDY = g.STUDY_NUMBER AND y.FORM = g.FORM_OID
-- LEFT JOIN ca ON y.STUDY = ca.STUDY AND y.SUBJECT = ca.SUBJECT
-- LEFT JOIN ss ON y.STUDY = ss.STUDY_NUMBER AND y.SITE_NUMBER = ss.STUDY_SITE_NUMBER

GROUP BY y.STUDY,y.COUNTRY,y.INVESTIGATOR_NAME,y.SITE_NAME,y.SITE_NUMBER,y.SUBJECT_STATUS,y.SUBJECT,y.VISIT_NAME,y.VISIT_INSTANCE,y.FORM_LONG_NAME,y.FORM_NAME,y.FORM,y.FORM_REPEAT_NUMBER,y.VISIT_DATE,y.TARGET_DATE,y.OVERDUE_DATE,y.VISIT_STATUS,g.STUDY_NUMBER, g.FORM_OID,y.FORM_ID,rs.RACT_STUDY,y.CRF_PAGE_REFERENCE_DATE,RAVE_URL_LINK
HAVING count = 0 ) bb

LEFT JOIN
-- Add cohort data
(SELECT DISTINCT STUDYID AS STUDYC,
                         CAST(SUBJECT AS VARCHAR) AS SUBJECTC,
                           ACTCHRTCOL AS COHORT,
                           ACTARMCOL AS ARM
       FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_SV_VIEWS.SV_CSDM
       WHERE DOMAIN = ''CSDM'' AND (ACTCHRTCOL IS NOT NULL OR ACTARMCOL IS NOT NULL) AND STUDYID IN (STNO)
       ORDER BY STUDYID, SUBJECTC) ca

ON bb.STUDY = ca.STUDYC AND bb.SUBJECT = ca.SUBJECTC

LEFT JOIN
-- Add site status
(SELECT * FROM (SELECT DISTINCT  CASE WHEN STUDY_NUMBER = ''BO25430'' THEN ''TDM4529g'' ELSE STUDY_NUMBER
                    END AS STUDY_NUMBER,
                           STUDY_SITE_NUMBER,
                           SITE_CURRENT_STATUS AS SITE_STATUS
           FROM PDIL_PROD.DIS_CORE_RPT_VIEWS.STUDY_SITE_BV_V1
           WHERE SITE_CURRENT_STATUS NOT IN (''Non-Selected'', ''Cancelled'')
           ORDER BY STUDY_NUMBER, STUDY_SITE_NUMBER)
          WHERE STUDY_NUMBER = STNO) ss

ON bb.STUDY = ss.STUDY_NUMBER AND bb.SITE_NUMBER = ss.STUDY_SITE_NUMBER

LEFT JOIN
-- Add Form/page Audit status #424
(SELECT * FROM (SELECT DATAPAGE_ID, AUDIT_SUBCATEGORY_NAME AS FORM_AUDIT_STATUS, SOURCE_TIMESTAMP AS FORM_AUDIT_TIMESTAMP,
           ROW_NUMBER() OVER(PARTITION BY STUDY, DATAPAGE_ID ORDER BY SOURCE_TIMESTAMP DESC) AS row_num
    FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_AUDIT_FORMS
    WHERE TYPE = ''CRF''
    AND STUDY = STNO)
    WHERE row_num = 1) fi

ON fi.DATAPAGE_ID = bb.FORM_ID
';
