\set ON_ERROR_STOP on
-- Required psql variables: provider, provider_account. Reads key from environment.
-- Use an appropriately secured administrative DB connection with statement/parameter
-- logging disabled. Existing provider credentials remain in servauth (legacy schema).
\getenv provider_key AIS_PROVIDER_KEY
BEGIN;
SELECT uid AS pid FROM aiservice WHERE lower(name)=lower(:'provider') AND status=1 \gset
LOCK TABLE servaccount IN SHARE ROW EXCLUSIVE MODE;
-- Create only if absent; never overwrite or rotate an active account implicitly.
INSERT INTO servaccount(service_fk,acctname,authmethod)
SELECT :pid,:'provider_account',1 WHERE NOT EXISTS (SELECT 1 FROM servaccount WHERE service_fk=:pid AND acctname=:'provider_account');
SELECT uid AS paid FROM servaccount WHERE service_fk=:pid AND acctname=:'provider_account' AND status=1 AND authmethod=1
 AND (SELECT count(*) FROM servaccount WHERE service_fk=:pid AND acctname=:'provider_account')=1 \gset
LOCK TABLE servauth IN SHARE ROW EXCLUSIVE MODE;
-- A pre-existing active credential is an error; use the documented rotation transaction.
CREATE TEMP TABLE ais_key_input (secret text NOT NULL CHECK (btrim(secret)<>'')) ON COMMIT DROP;
INSERT INTO ais_key_input VALUES (:'provider_key');
SELECT 1 AS ready WHERE NOT EXISTS (SELECT 1 FROM servauth WHERE servaccount_fk=:paid AND status=1) \gset
INSERT INTO servauth(servaccount_fk,idlabel,secret) SELECT :paid,:'provider_account',secret FROM ais_key_input;
COMMIT;
\unset provider_key
SELECT :paid::integer AS provider_account_uid;
