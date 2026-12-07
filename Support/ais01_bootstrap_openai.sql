\set ON_ERROR_STOP on
-- Catalogue only: the generic adapter is implemented in AIS-EXP-02.
-- Required variables: model_name, model_revision, wire_model. Select a model
-- actually available under the intended provider account; no implicit default.
\set provider openai
\set function_label responses
\set endpoint 'https://api.openai.com/v1/responses'
\set developer OpenAI
\set protocol openai.responses
\set capability generate
\set constraints '{"operations":["text-generation","structured-generation","tool-calling"],"qualification":"pending-ais-exp-02"}'
\ir ais01_register_resource.sql
