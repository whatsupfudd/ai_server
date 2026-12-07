\set ON_ERROR_STOP on
-- Run only on a disposable migrated database. No network calls or real secrets.
BEGIN;
DO $$
DECLARE a integer; b integer; p integer; otherp integer; f integer; pa integer; wrongpa integer;
 m bigint; d bigint; cap bigint; g bigint; req integer; s uuid:=uuid_generate_v4();
 tag text:='ais01-test-'||uuid_generate_v4()::text; token text:='test-only-not-a-real-provider-key';
BEGIN
 INSERT INTO account(name) VALUES(tag||'-a') RETURNING uid INTO a;
 INSERT INTO account(name) VALUES(tag||'-b') RETURNING uid INTO b;
 INSERT INTO authentication(account_fk,method,secret) VALUES
 (a,2,encode(sha256(convert_to(token,'UTF8')),'hex')),(b,2,encode(sha256(convert_to(token,'UTF8')),'hex'));
 IF NOT EXISTS(SELECT 1 FROM authentication WHERE account_fk=a AND method=2 AND secret=encode(sha256(convert_to(token,'UTF8')),'hex')) THEN RAISE EXCEPTION 'verifier'; END IF;
 INSERT INTO cconnection(account_fk,session_eid,token) VALUES(a,s,'test-hash');
 INSERT INTO aiservice(name,description) VALUES(tag,'fixture') RETURNING uid INTO p;
 INSERT INTO aiservice(name,description) VALUES(tag||'-other','fixture') RETURNING uid INTO otherp;
 INSERT INTO servfunction(aiservice_fk,label,pricingrule,privilegerule,endpoint,category)
 VALUES(p,'message','fixture','fixture','https://example.invalid',ARRAY['text']) RETURNING uid INTO f;
 INSERT INTO servaccount(service_fk,acctname) VALUES(p,tag) RETURNING uid INTO pa;
 INSERT INTO servaccount(service_fk,acctname) VALUES(otherp,tag) RETURNING uid INTO wrongpa;
 INSERT INTO servauth(servaccount_fk,idlabel,secret) VALUES(pa,'fixture',token);
 INSERT INTO aimodel(developer,name,revision) VALUES(tag,'test','rev1') RETURNING uid INTO m;
 INSERT INTO modeldeployment(aiservice_fk,model_fk,wire_model,protocol) VALUES(p,m,'test-model','fixture') RETURNING uid INTO d;
 INSERT INTO deploymentcap(deployment_fk,aiservice_fk,function_fk,capability) VALUES(d,p,f,'text-generation') RETURNING uid INTO cap;
 INSERT INTO resourcegrant(account_fk,capability_fk,aiservice_fk,provider_account_fk,max_output_tokens) VALUES(a,cap,p,pa,100) RETURNING uid INTO g;
 IF (SELECT count(*) FROM ais_active_resource WHERE grant_uid=g AND account_fk=a)<>1 THEN RAISE EXCEPTION 'grant missing'; END IF;
 IF EXISTS(SELECT 1 FROM ais_active_resource WHERE grant_uid=g AND account_fk=b) THEN RAISE EXCEPTION 'cross-user grant'; END IF;
 IF EXISTS(SELECT 1 FROM ais_resource_description WHERE grant_uid=g AND description::text LIKE '%'||token||'%') THEN RAISE EXCEPTION 'credential in public projection'; END IF;
 BEGIN
  INSERT INTO resourcegrant(account_fk,capability_fk,aiservice_fk,provider_account_fk) VALUES(b,cap,p,wrongpa);
  RAISE EXCEPTION 'cross-provider account accepted';
 EXCEPTION WHEN foreign_key_violation THEN NULL; END;
 INSERT INTO servauth(servaccount_fk,idlabel,secret) VALUES(pa,'second','fixture2');
 IF EXISTS(SELECT 1 FROM ais_active_resource WHERE grant_uid=g) THEN RAISE EXCEPTION 'ambiguous credentials accepted'; END IF;
 UPDATE servauth SET status=2 WHERE servaccount_fk=pa AND idlabel='second';
 INSERT INTO crequest(account_fk,function_eid,params,resource_grant_fk,resource_snapshot)
 SELECT account_fk,function_eid,'{}'::jsonb,grant_uid,description FROM ais_resource_description WHERE grant_uid=g RETURNING uid INTO req;
 IF req IS NULL THEN RAISE EXCEPTION 'admission missing'; END IF;
 UPDATE resourcegrant SET status=2 WHERE uid=g;
 IF EXISTS(SELECT 1 FROM ais_active_resource WHERE grant_uid=g) THEN RAISE EXCEPTION 'revoked grant accepted'; END IF;
 IF NOT EXISTS(SELECT 1 FROM crequest WHERE uid=req AND resource_grant_fk=g AND resource_snapshot->>'wireModel'='test-model') THEN RAISE EXCEPTION 'historical snapshot lost'; END IF;
 UPDATE resourcegrant SET status=1 WHERE uid=g;
 UPDATE modeldeployment SET status=2 WHERE uid=d;
 IF EXISTS(SELECT 1 FROM ais_active_resource WHERE grant_uid=g) THEN RAISE EXCEPTION 'disabled model deployment visible'; END IF;
 UPDATE modeldeployment SET status=1 WHERE uid=d;
 UPDATE account SET status=2 WHERE uid=a;
 IF EXISTS(SELECT 1 FROM ais_active_resource WHERE grant_uid=g) THEN RAISE EXCEPTION 'disabled account visible'; END IF;
 UPDATE account SET status=1 WHERE uid=a;
 INSERT INTO ccancel(connection_fk,reason) SELECT uid,'fixture' FROM cconnection WHERE session_eid=s;
 IF EXISTS(SELECT 1 FROM cconnection c WHERE c.account_fk=a AND c.session_eid=s AND NOT EXISTS(SELECT 1 FROM ccancel x WHERE x.connection_fk=c.uid)) THEN RAISE EXCEPTION 'revoked session'; END IF;
 RAISE NOTICE 'PASS AIS-EXP-01 catalogue / grants / credential ambiguity / snapshot / revocation';
END $$;
ROLLBACK;
