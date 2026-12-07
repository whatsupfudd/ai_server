\set ON_ERROR_STOP on
-- Apply once, after model_1.sql and the SilverCtrl 001 migration if installed.
BEGIN;
ALTER TABLE account ADD COLUMN status integer NOT NULL DEFAULT 1 CHECK (status IN (1,2,3));
-- Refuse ambiguous historical identity rather than silently merging accounts.
CREATE UNIQUE INDEX ais_account_name_uq ON account(name);
CREATE UNIQUE INDEX ais_account_eid_uq ON account(eid);
CREATE UNIQUE INDEX ais_provider_name_uq ON aiservice(lower(name));
CREATE UNIQUE INDEX ais_function_eid_uq ON servfunction(eid);
ALTER TABLE cconnection ADD COLUMN session_eid uuid NOT NULL DEFAULT uuid_generate_v4();
CREATE UNIQUE INDEX ais_session_eid_uq ON cconnection(session_eid);
CREATE INDEX ais_session_account_idx ON cconnection(account_fk);
CREATE INDEX ais_cancel_connection_idx ON ccancel(connection_fk);
COMMENT ON COLUMN authentication.method IS '1 legacy exact verifier; 2 SHA256 of high-entropy service token (not for human passwords)';
ALTER TABLE servfunction ADD UNIQUE(uid,aiservice_fk);
ALTER TABLE servaccount ADD UNIQUE(uid,service_fk);
CREATE TABLE aimodel (
 uid bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
 eid uuid NOT NULL UNIQUE DEFAULT uuid_generate_v4(),
 developer text NOT NULL CHECK (btrim(developer)<>''),
 name text NOT NULL CHECK (btrim(name)<>''),
 revision text NOT NULL CHECK (btrim(revision)<>''),
 status integer NOT NULL DEFAULT 1 CHECK (status IN (1,2,3)),
 UNIQUE(developer,name,revision)
);
CREATE TABLE modeldeployment (
 uid bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
 eid uuid NOT NULL UNIQUE DEFAULT uuid_generate_v4(),
 aiservice_fk integer NOT NULL REFERENCES aiservice(uid),
 model_fk bigint NOT NULL REFERENCES aimodel(uid),
 wire_model text NOT NULL CHECK (btrim(wire_model)<>''),
 protocol text NOT NULL CHECK (btrim(protocol)<>''),
 region text NOT NULL DEFAULT '',
 status integer NOT NULL DEFAULT 1 CHECK (status IN (1,2,3)),
 UNIQUE(aiservice_fk,wire_model,protocol,region), UNIQUE(uid,aiservice_fk)
);
CREATE TABLE deploymentcap (
 uid bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
 deployment_fk bigint NOT NULL,
 aiservice_fk integer NOT NULL,
 function_fk integer NOT NULL,
 capability text NOT NULL CHECK (btrim(capability)<>''),
 constraints jsonb NOT NULL DEFAULT '{}' CHECK (jsonb_typeof(constraints)='object'),
 status integer NOT NULL DEFAULT 1 CHECK (status IN (1,2,3)),
 FOREIGN KEY(deployment_fk,aiservice_fk) REFERENCES modeldeployment(uid,aiservice_fk),
 FOREIGN KEY(function_fk,aiservice_fk) REFERENCES servfunction(uid,aiservice_fk),
 UNIQUE(deployment_fk,function_fk), UNIQUE(uid,aiservice_fk)
);
CREATE TABLE resourcegrant (
 uid bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
 eid uuid NOT NULL UNIQUE DEFAULT uuid_generate_v4(),
 account_fk integer NOT NULL REFERENCES account(uid),
 capability_fk bigint NOT NULL,
 aiservice_fk integer NOT NULL,
 provider_account_fk integer NOT NULL,
 status integer NOT NULL DEFAULT 1 CHECK (status IN (1,2,3)),
 max_output_tokens integer CHECK (max_output_tokens > 0),
 created_at timestamptz NOT NULL DEFAULT now(),
 FOREIGN KEY(capability_fk,aiservice_fk) REFERENCES deploymentcap(uid,aiservice_fk),
 FOREIGN KEY(provider_account_fk,aiservice_fk) REFERENCES servaccount(uid,service_fk),
 UNIQUE(account_fk,capability_fk,provider_account_fk)
);
CREATE INDEX ais_grant_account_idx ON resourcegrant(account_fk,status);
-- No implicit grant from servaccess: its function-level permission is too broad.
-- Ambiguous active credentials are not resolved by timestamp or arbitrary order.
CREATE VIEW ais_active_resource AS
SELECT g.uid AS grant_uid, g.eid AS grant_eid, g.account_fk, u.eid AS account_eid,
 d.eid AS deployment_eid, m.eid AS model_eid, f.eid AS function_eid,
 g.provider_account_fk, p.uid AS provider_uid, p.eid AS provider_eid,
 p.name AS provider_name, p.description AS provider_description,
 f.uid AS function_uid, f.label AS function_label, f.pricingrule, f.privilegerule, f.endpoint, f.category,
 m.developer, m.name AS model_name, m.revision, d.wire_model, d.protocol, d.region,
 c.capability, c.constraints, g.max_output_tokens, a.acctname AS provider_account_name,
 k.idlabel AS credential_label, k.secret
FROM resourcegrant g
JOIN account u ON u.uid=g.account_fk
JOIN deploymentcap c ON c.uid=g.capability_fk AND c.aiservice_fk=g.aiservice_fk
JOIN modeldeployment d ON d.uid=c.deployment_fk AND d.aiservice_fk=c.aiservice_fk
JOIN aimodel m ON m.uid=d.model_fk
JOIN servfunction f ON f.uid=c.function_fk AND f.aiservice_fk=c.aiservice_fk
JOIN aiservice p ON p.uid=g.aiservice_fk
JOIN servaccount a ON a.uid=g.provider_account_fk AND a.service_fk=p.uid
JOIN LATERAL (SELECT x.idlabel,x.secret FROM servauth x
 WHERE x.servaccount_fk=a.uid AND x.status=1 AND btrim(x.secret)<>''
 AND (SELECT count(*) FROM servauth y WHERE y.servaccount_fk=a.uid AND y.status=1)=1) k ON true
WHERE g.status=1 AND u.status=1 AND c.status=1 AND d.status=1 AND m.status=1
 AND f.status=1 AND p.status=1 AND a.status=1 AND a.authmethod=1
 AND EXISTS (SELECT 1 FROM authentication au WHERE au.account_fk=u.uid AND au.status=1 AND au.method IN (1,2));
-- Public projection excludes provider credentials and endpoint details.
CREATE VIEW ais_resource_description AS
SELECT grant_uid, account_fk, account_eid, function_eid, deployment_eid, wire_model,
 jsonb_build_object('grantId',grant_eid,'deploymentId',deployment_eid,'modelId',model_eid,
 'functionId',function_eid,'providerId',provider_eid,'provider',provider_name,
 'functionLabel',function_label,'developer',developer,'model',model_name,'revision',revision,
 'wireModel',wire_model,'protocol',protocol,'region',region,'capability',capability,
 'constraints',constraints,'maxOutputTokens',max_output_tokens,'providerAccount',provider_account_name) AS description
FROM ais_active_resource;
ALTER TABLE crequest ADD COLUMN resource_grant_fk bigint REFERENCES resourcegrant(uid);
ALTER TABLE crequest ADD COLUMN resource_snapshot jsonb CHECK (resource_snapshot IS NULL OR jsonb_typeof(resource_snapshot)='object');
-- Preserve the SC ledger and wire format; historical rows have NULL provenance.
ALTER TABLE sc_structured_request ADD COLUMN resource_grant_fk bigint REFERENCES resourcegrant(uid);
ALTER TABLE sc_structured_request ADD COLUMN resource_snapshot jsonb CHECK (resource_snapshot IS NULL OR jsonb_typeof(resource_snapshot)='object');
-- Usage storage contract; adapters populate it in EXP-02, not synthetic zeroes.
CREATE TABLE providerusage (
 uid bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
 request_fk integer NOT NULL UNIQUE REFERENCES crequest(uid),
 provider_request_id text,
 input_tokens bigint CHECK (input_tokens>=0),
 output_tokens bigint CHECK (output_tokens>=0),
 cached_input_tokens bigint CHECK (cached_input_tokens>=0),
 raw_usage jsonb NOT NULL CHECK (jsonb_typeof(raw_usage)='object'),
 created_at timestamptz NOT NULL DEFAULT now(),
 CHECK (cached_input_tokens IS NULL OR input_tokens IS NULL OR cached_input_tokens<=input_tokens)
);
COMMIT;
