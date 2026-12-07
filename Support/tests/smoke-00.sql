-- Run only on a disposable AI Server database after installing model_1.sql.
-- Exercises the shape of the new atomic write and account-scoped asset links.
-- No actual provider is invoked. All fixture changes are rolled back.
\set ON_ERROR_STOP on
begin;
do $$
declare
  owner_id int;
  other_id int;
  request_id int;
  asset_id int;
  response_id int;
  target uuid;
  result_asset uuid;
  n int;
begin
  insert into account(name) values ('ais-exp-00-fixture-owner') returning uid into owner_id;
  insert into account(name) values ('ais-exp-00-fixture-other') returning uid into other_id;
  insert into crequest(account_fk,function_eid,params)
    values(owner_id,uuid_generate_v4(),'{}') returning uid,eid into request_id,target;
  insert into asset(contentType,size) values('image/png',3) returning uid,eid into asset_id,result_asset;
  with result_row as (
    insert into cresponse(crequest_fk,kind,content) values(request_id,2,
      jsonb_build_object('version',1,'parts',jsonb_build_array(
        jsonb_build_object('type','text','content','first'),
        jsonb_build_object('type','asset','assetEId',result_asset),
        jsonb_build_object('type','json','content',jsonb_build_object('answer',42))))::text)
      returning uid,eid
  ), links as (
    insert into assetresponselink(response_fk,asset_fk)
      select r.uid,a.asset_id from result_row r cross join unnest(array[asset_id]::int[]) a(asset_id)
      returning uid
  ), terminal as (
    insert into reqexec(crequest_fk,kind) select request_id,1 from result_row returning uid
  ) select uid into response_id from result_row;
  select count(*) into n from cresponse r left join assetresponselink l
    on l.response_fk=r.uid and r.kind=5 where r.crequest_fk=request_id;
  if n<>1 then raise exception 'Expected one JSON result row, got %', n; end if;
  if not exists(select 1 from reqexec where crequest_fk=request_id and kind=1) then
    raise exception 'Missing completion event';
  end if;
  if not exists(select 1 from asset a join assetresponselink l on l.asset_fk=a.uid
    join cresponse r on r.uid=l.response_fk join crequest q on q.uid=r.crequest_fk
    where q.account_fk=owner_id and a.eid=result_asset and a.status=1 and l.status=1) then
    raise exception 'Owner cannot access linked asset';
  end if;
  if exists(select 1 from asset a join assetresponselink l on l.asset_fk=a.uid
    join cresponse r on r.uid=l.response_fk join crequest q on q.uid=r.crequest_fk
    where q.account_fk=other_id and a.eid=result_asset and a.status=1 and l.status=1) then
    raise exception 'Cross-account access';
  end if;
  if exists(select 1 from crequest where account_fk=other_id and eid=target) then
    raise exception 'Cross-account request access';
  end if;
  raise notice 'AIS-EXP-00 SQL smoke assertions passed';
end $$;
rollback;
