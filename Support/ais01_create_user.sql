\set ON_ERROR_STOP on
-- Required psql variable: username. Only new service identities; no upsert.
-- Output includes a one-time high-entropy service token. Capture securely;
-- do not send output to CI logs, shell history, or shared transcripts.
BEGIN;
WITH new_account AS (
 INSERT INTO account(name) VALUES (:'username') RETURNING uid,eid,name
), token AS MATERIALIZED (
 SELECT 'ais_' || replace(uuid_generate_v4()::text,'-','') || replace(uuid_generate_v4()::text,'-','') AS value
), verifier AS (
 INSERT INTO authentication(account_fk,method,secret)
 SELECT uid,2,encode(sha256(convert_to(token.value,'UTF8')),'hex') FROM new_account CROSS JOIN token
 RETURNING account_fk
)
SELECT a.uid,a.eid,a.name,t.value AS one_time_secret FROM new_account a JOIN verifier v ON v.account_fk=a.uid CROSS JOIN token t;
COMMIT;
