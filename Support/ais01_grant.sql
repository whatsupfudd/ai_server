\set ON_ERROR_STOP on
-- Required: username, deployment_id, function_id, provider_account.
-- Optional max_output_tokens; empty means no enforced token ceiling at this layer.
\if :{?max_output_tokens}
\else
\set max_output_tokens ''
\endif
BEGIN;
SELECT uid AS aid FROM account WHERE name=:'username' AND status=1 \gset
SELECT c.uid AS cid,c.aiservice_fk AS pid FROM deploymentcap c
 JOIN modeldeployment d ON d.uid=c.deployment_fk JOIN aimodel m ON m.uid=d.model_fk
 JOIN servfunction f ON f.uid=c.function_fk JOIN aiservice p ON p.uid=c.aiservice_fk
 WHERE d.eid=:'deployment_id'::uuid AND f.eid=:'function_id'::uuid
 AND c.status=1 AND d.status=1 AND m.status=1 AND f.status=1 AND p.status=1 \gset
SELECT a.uid AS paid FROM servaccount a WHERE a.service_fk=:pid AND a.acctname=:'provider_account' AND a.status=1 AND a.authmethod=1
 AND (SELECT count(*) FROM servauth k WHERE k.servaccount_fk=a.uid AND k.status=1)=1
 AND EXISTS(SELECT 1 FROM servauth k WHERE k.servaccount_fk=a.uid AND k.status=1 AND btrim(k.secret)<>'') \gset
-- Explicit grant operation can reactivate/update a previously provisioned row.
INSERT INTO resourcegrant(account_fk,capability_fk,aiservice_fk,provider_account_fk,max_output_tokens)
VALUES (:aid,:cid,:pid,:paid,nullif(:'max_output_tokens','')::integer)
ON CONFLICT(account_fk,capability_fk,provider_account_fk) DO UPDATE SET status=1,max_output_tokens=excluded.max_output_tokens
RETURNING eid AS grant_id;
COMMIT;
