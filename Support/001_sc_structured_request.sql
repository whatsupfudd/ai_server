-- Install in AI Server's own DB/search_path (the schema containing account).
-- No automatic replay of a provider request after a process crash.
CREATE TABLE sc_structured_request (
 account_fk integer NOT NULL REFERENCES account (uid),
 request_id uuid NOT NULL,
 request_body jsonb NOT NULL CHECK (jsonb_typeof(request_body)='object'),
 state text NOT NULL DEFAULT 'running' CHECK (state IN ('running','completed','failed','unknown')),
 deadline timestamptz NOT NULL DEFAULT clock_timestamp()+interval '90 seconds',
 result jsonb,
 failure_code text,
 created_at timestamptz NOT NULL DEFAULT clock_timestamp(),
 completed_at timestamptz,
 PRIMARY KEY (account_fk,request_id),
 UNIQUE (request_id),
 CHECK ((state='running' AND completed_at IS NULL AND result IS NULL AND failure_code IS NULL)
 OR (state='completed' AND completed_at IS NOT NULL AND result IS NOT NULL AND failure_code IS NULL)
 OR (state IN ('failed','unknown') AND completed_at IS NOT NULL AND result IS NULL AND failure_code IS NOT NULL))
);
