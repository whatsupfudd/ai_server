\set ON_ERROR_STOP on
-- No credentials in these results. Required variable username.
SELECT a.uid,a.eid,a.name,a.status FROM account a WHERE a.name=:'username';
SELECT d.description FROM ais_resource_description d JOIN account a ON a.uid=d.account_fk
 WHERE a.name=:'username' ORDER BY d.function_eid,d.deployment_eid,d.grant_uid;
SELECT g.eid AS grant_id,g.status,d.eid AS deployment_id,f.eid AS function_id,
 p.name AS provider, d.wire_model, pa.acctname AS provider_account,g.max_output_tokens
FROM resourcegrant g JOIN account a ON a.uid=g.account_fk
 JOIN deploymentcap c ON c.uid=g.capability_fk JOIN modeldeployment d ON d.uid=c.deployment_fk
 JOIN servfunction f ON f.uid=c.function_fk JOIN aiservice p ON p.uid=g.aiservice_fk
 JOIN servaccount pa ON pa.uid=g.provider_account_fk WHERE a.name=:'username' ORDER BY g.uid;
