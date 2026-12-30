CREATE OR REPLACE FUNCTION PDIL_PROD.DIS_CORE_DCHADDONS_DOLPHIN_UTILS.DOLPHIN_SUBJECTS("STNO" VARCHAR(16777216))
RETURNS TABLE ("STUDY" VARCHAR(16777216), "COUNTRY" VARCHAR(16777216), "INVESTIGATOR_NAME" VARCHAR(16777216), "SITE_NUMBER" VARCHAR(16777216), "SITE_NAME" VARCHAR(16777216), "SITE_STATUS" VARCHAR(16777216), "COUNTRY_STUDY_MANAGER" VARCHAR(16777216), "SUBJECT" VARCHAR(16777216), "SUBJECT_STATUS" VARCHAR(16777216), "COHORT" VARCHAR(16777216), "ARM" VARCHAR(16777216), "VISIT" VARCHAR(16777216))
LANGUAGE SQL
AS '
WITH t0 AS (
-- subject list
SELECT STUDY, COUNTRY, SITE_NUMBER, SITE_NAME, CAST(SUBJECT AS VARCHAR) AS SUBJECT, SUBJECT_STATUS
FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_SUBJECTS
WHERE STUDY = STNO
AND STUDY_ENVIRONMENT = ''prod''
AND TYPE = ''CRF''
AND DELETED_STATUS = FALSE
AND STALE_STATUS = FALSE
AND ACTIVE_STATUS = TRUE
),
/* get INVESTIGATOR_NAME from VW_STUDY_SITES */
tinv AS (
SELECT DISTINCT STUDY, SITE_NUMBER, INVESTIGATOR_NAME FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_VIEWS.VW_STUDY_SITES
WHERE STUDY = STNO
AND STUDY_ENVIRONMENT = ''prod''
AND TYPE = ''CRF''
),
t4 AS (
/* get actual cohort or arm info */
-- ACTCHRTCOL AS COHORT
-- ACTARMCOL AS ARM
SELECT STUDYID AS STUDY,
                CAST(SUBJECT AS VARCHAR) AS SUBJECT,
                ACTCHRTCOL as COHORT ,
                ACTARMCOL as ARM
FROM PDIL_PROD.DIS_DCH_FINAL_LIVE_SV_VIEWS.SV_CSDM
WHERE DOMAIN = ''CSDM''
AND STUDY = STNO
),
t7 AS (
/* get site status */
SELECT CASE WHEN STUDY_NUMBER = ''BO25430'' THEN ''TDM4529g''
                ELSE STUDY_NUMBER
                END AS STUDY,
                STUDY_SITE_NUMBER AS SITE_NUMBER,
                SITE_CURRENT_STATUS AS SITE_STATUS
FROM PDIL_PROD.DIS_CORE_RPT_VIEWS.STUDY_SITE_BV_V1
WHERE SITE_CURRENT_STATUS NOT IN (''Non-Selected'', ''Cancelled'')
AND STUDY_NUMBER = STNO
),
/* [July 2025 New] Calculate COUNTRY_STUDY_MANAGER */
col_info AS (
        SELECT
            study_country,
            person,
            person_type,
            status,
            email,
            phone_number,
            start_date,
            end_date,
            study_team_role
        FROM PDIL_PROD.DIS_VVC_OUT_VIEWS.STUDY_PERSON_V2_0
        WHERE study_team_role IN (''Country Management'',''Country Management, POC'')
        AND study_number = STNO
        AND end_date IS NULL
        AND status = ''Active''
      ),
t_csm AS(
    SELECT
        study_country AS COUNTRY,
        ARRAY_TO_STRING(
            ARRAY_AGG(
                CASE
                    WHEN POSITION(''('' IN email) > 0
                    THEN
                        CASE
                            WHEN study_team_role LIKE ''%POC%''
                            THEN TRIM(SUBSTRING(email, 1, POSITION(''('' IN email) - 1)) || ''(POC)''
                            ELSE TRIM(SUBSTRING(email, 1, POSITION(''('' IN email) - 1))
                        END
                    ELSE
                        CASE
                            WHEN study_team_role LIKE ''%POC%''
                            THEN email || '' (POC)''
                            ELSE email
                        END
                END
            ),
            '','' || CHAR(13) || CHAR(10)
        ) AS COUNTRY_STUDY_MANAGER
    FROM
        col_info
    WHERE
        STATUS = ''Active''
    GROUP BY
        COUNTRY
)
/*combine above all */
SELECT DISTINCT t0.STUDY, t0.COUNTRY, tinv.INVESTIGATOR_NAME, t0.SITE_NUMBER, t0.SITE_NAME,
       t7.SITE_STATUS,
       t_csm.COUNTRY_STUDY_MANAGER,
       t0.SUBJECT,
       t0.SUBJECT_STATUS,
       t4.COHORT,
       t4.ARM,
       NULL AS VISIT
FROM t0
LEFT JOIN tinv
ON t0.STUDY = tinv.STUDY AND t0.SITE_NUMBER = tinv.SITE_NUMBER
LEFT JOIN t4
ON t0.STUDY = t4.STUDY AND t0.SUBJECT = t4.SUBJECT
LEFT JOIN t7
ON t0.STUDY = t7.STUDY AND t0.SITE_NUMBER = t7.SITE_NUMBER
/* [July 2025 New] Join t_csm */
LEFT JOIN t_csm
    ON t0.COUNTRY = t_csm.COUNTRY
ORDER BY
    t0.STUDY,
    t0.COUNTRY,
    tinv.INVESTIGATOR_NAME,
    t0.SITE_NAME,
    t0.SITE_NUMBER,
    t0.SUBJECT
';
