\set ON_ERROR_STOP on
-- Explicit account suspension, revoke all active credentials and sessions. No deletion.
BEGIN;
SELECT uid AS aid FROM account WHERE name=:'username' \gset
UPDATE account SET status=2 WHERE uid=:aid;
UPDATE authentication SET status=2 WHERE account_fk=:aid AND status=1;
INSERT INTO ccancel(connection_fk,reason)
SELECT c.uid,'account suspended' FROM cconnection c WHERE c.account_fk=:aid
 AND NOT EXISTS(SELECT 1 FROM ccancel x WHERE x.connection_fk=c.uid);
COMMIT;
