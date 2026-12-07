\set ON_ERROR_STOP on
-- Required psql variables: provider, function_label, endpoint, developer,
-- model_name, model_revision, wire_model, protocol, capability.
-- Optional: constraints (JSON object), region. No credentials or grants.
\if :{?constraints}
\else
\set constraints '{}'
\endif
\if :{?region}
\else
\set region ''
\endif
BEGIN;
INSERT INTO aiservice(name,description) VALUES (:'provider',:'provider') ON CONFLICT DO NOTHING;
SELECT uid AS pid FROM aiservice WHERE lower(name)=lower(:'provider') AND status=1 \gset
LOCK TABLE servfunction IN SHARE ROW EXCLUSIVE MODE;
INSERT INTO servfunction(aiservice_fk,label,pricingrule,privilegerule,endpoint,category)
SELECT :pid,:'function_label','provider-metered','explicit-resource-grant',:'endpoint',ARRAY[:'capability']::varchar(32)[]
WHERE NOT EXISTS (SELECT 1 FROM servfunction WHERE aiservice_fk=:pid AND label=:'function_label');
-- Refuse a mismatched existing function or ambiguous labels rather than change it.
SELECT uid AS fid,eid AS function_eid FROM servfunction WHERE aiservice_fk=:pid AND label=:'function_label'
 AND endpoint=:'endpoint' AND status=1
 AND (SELECT count(*) FROM servfunction WHERE aiservice_fk=:pid AND label=:'function_label')=1 \gset
INSERT INTO aimodel(developer,name,revision) VALUES (:'developer',:'model_name',:'model_revision') ON CONFLICT DO NOTHING;
SELECT uid AS mid FROM aimodel WHERE developer=:'developer' AND name=:'model_name' AND revision=:'model_revision' AND status=1 \gset
INSERT INTO modeldeployment(aiservice_fk,model_fk,wire_model,protocol,region)
VALUES (:pid,:mid,:'wire_model',:'protocol',:'region') ON CONFLICT DO NOTHING;
SELECT uid AS did,eid AS deployment_eid FROM modeldeployment WHERE aiservice_fk=:pid AND model_fk=:mid
 AND wire_model=:'wire_model' AND protocol=:'protocol' AND region=:'region' AND status=1 \gset
INSERT INTO deploymentcap(deployment_fk,aiservice_fk,function_fk,capability,constraints)
VALUES (:did,:pid,:fid,:'capability',:'constraints'::jsonb) ON CONFLICT DO NOTHING;
SELECT uid AS capid FROM deploymentcap WHERE deployment_fk=:did AND function_fk=:fid
 AND capability=:'capability' AND constraints=:'constraints'::jsonb AND status=1 \gset
COMMIT;
SELECT :'function_eid'::uuid AS function_id, :'deployment_eid'::uuid AS deployment_id, :capid::bigint AS capability_id;
