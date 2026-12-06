-- Run on AI Server DB. Existing active OpenAI service and -system API key
-- account are required. Never put secrets into this script or its output.
\set ON_ERROR_STOP on
BEGIN;
CREATE TEMP TABLE sc_function_result (function_id uuid) ON COMMIT PRESERVE ROWS;
DO $$
DECLARE s integer; f uuid; n bigint;
BEGIN
 SELECT uid INTO STRICT s FROM aiservice WHERE lower(name)='openai' AND status=1;
 IF NOT EXISTS (SELECT 1 FROM servaccount a JOIN servauth b ON b.servaccount_fk=a.uid
   WHERE a.service_fk=s AND a.acctname='-system' AND a.status=1 AND a.authmethod=1 AND b.status=1) THEN
   RAISE EXCEPTION 'An active system OpenAI API-key account is required'; END IF;
 LOCK TABLE servfunction IN SHARE ROW EXCLUSIVE MODE;
 SELECT count(*) INTO n FROM servfunction WHERE aiservice_fk=s AND label='structured_intelligence' AND status=1;
 IF n>1 THEN RAISE EXCEPTION 'Ambiguous active structured function'; END IF;
 IF n=0 THEN
   INSERT INTO servfunction (aiservice_fk,label,pricingRule,privilegeRule,endpoint,category)
   VALUES (s,'structured_intelligence','provider-metered','dedicated-silverctrl-account','https://api.openai.com/v1/responses',ARRAY['text','structured']) RETURNING eid INTO f;
 ELSE SELECT eid INTO STRICT f FROM servfunction WHERE aiservice_fk=s AND label='structured_intelligence' AND status=1; END IF;
 INSERT INTO pg_temp.sc_function_result VALUES (f);
END $$;
COMMIT;
SELECT function_id FROM pg_temp.sc_function_result;
