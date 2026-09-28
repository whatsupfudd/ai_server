# AI Server

**A shared HTTP interface for invoking AI services and retrieving their text,
audio, and image outputs.**

AI Server is the application-facing AI service layer in the
[FUDD ecosystem](https://github.com/whatsupfudd). Its Haskell application,
**`aiserver`**, combines a Servant API, PostgreSQL service and request records,
provider-specific adapters, and S3-compatible asset storage.

A client authenticates, invokes a registered function by UUID, receives a
request UUID, and retrieves the result later. Text results are stored in
PostgreSQL; generated media is stored as an asset in S3 and retrieved through
the server. This lets applications share provider configuration and result
handling instead of implementing each integration independently.

> **Status:** development implementation, package version `0.1.0.0`. The
> invocation and result-storage path is implemented for selected providers.
> Several API routes and job-management features are placeholders. Access
> control and credential handling need hardening before exposure to untrusted
> clients. Start in a trusted development environment.

## Contents

- [What AI Server does](#what-ai-server-does)
- [Provider support](#provider-support)
- [Build](#build)
- [Prepare the environment](#prepare-the-environment)
- [Make a first request](#make-a-first-request)
- [API reference](#api-reference)
- [Architecture](#architecture)
- [Operational limits](#operational-limits)
- [Development and contributions](#development-and-contributions)
- [License](#license)

## What AI Server does

- **Centralizes service definitions:** active providers and their functions
  are loaded from PostgreSQL at startup.
- **Separates client and provider credentials:** clients obtain a server JWT;
  provider API keys are resolved internally from service-account records.
- **Dispatches typed requests:** an invocation identifies a registered
  function and supplies parameters and content in a common JSON envelope.
- **Returns promptly:** provider execution runs in a background Haskell thread
  after the request record has been created.
- **Stores outputs:** text replies become response records; audio and image
  bytes become S3-backed assets linked to those responses.
- **Supports downstream applications:** generation tools, media pipelines,
  and other FUDD applications can use the same submit-and-retrieve interface.

### Relationship to Batcher

| Project | Current role |
| --- | --- |
| **AI Server** (`aiserver`) | HTTP service for individual function invocations, provider dispatch, response records, and generated assets |
| **[Batcher](https://github.com/whatsupfudd/ai_batcher)** (`docproc`) | Template/source expansion and database-backed batch submission, polling, collection, and file export |

They are complementary projects. This repository does not currently delegate
invocations to Batcher, and its background threads are not a durable batch
queue. Shared execution through FUDD's HFSM and broader orchestration remain
architectural directions rather than implemented integrations here.

## Provider support

The following matrix describes the dispatch code in this repository. It does
not certify current provider model availability or successful live execution.

| Service name in `aiservice` | Implemented function labels | Current scope |
| --- | --- | --- |
| `elevenlabs` | `text_to_speech`, `list_voices`, `list_models` | Speech becomes an asset; list operations return JSON stored as text |
| `fishaudio` | `text_to_speech` | Speech generation and MP3 asset storage |
| `anthropic` | `message` | Single-message text generation |
| `googleai` | `message`, `text_to_image`, `text_to_speech` | Text replies and inline media decoded into assets |
| `flux` | `text_to_image` | Image submission, provider polling, and generated-image download |
| `deepseek`, `groq`, `kimi`, `llama`, `openai`, `qwen` | None in the invocation dispatcher | Explicitly return an unimplemented-service error |

Some labels are recognized before reaching an unimplemented branch:
Anthropic `list_models` and `model_info`; Google AI `chain_of_thought`,
`text_to_video`, and `edit_image`; and Flux `edit_image`. Do not register these
as working functions solely because their labels appear in a module.

Provider settings are partly hard-coded. For example, ElevenLabs speech uses
`eleven_v3`; Fish Audio uses the `s1` model header; Anthropic sends a maximum
of 1,024 tokens even though it parses a `max_tokens` parameter. Google image
generation currently requests `9:16` and `1K`. Inspect the adapter when changing
models, output settings, or provider API versions.

## Build

The project uses Stack and Hpack. [stack.yaml](stack.yaml) selects
**Stackage LTS 22.44** with `system-ghc: true`; install a compatible GHC.
The application depends on `unix`, so use a Unix-like development environment.

```bash
git clone https://github.com/whatsupfudd/ai_server.git
cd ai_server
```

Before building, resolve the local dependency in `stack.yaml`:

```text
../../../../Haskell/Minio/minio-hs
```

Point that entry at the compatible Minio checkout used by your environment.
Its revision is not pinned in this repository. Replacing it with a released
package requires compatibility verification.

```bash
stack build
stack exec aiserver -- --help
```

The package and executable are both named `aiserver`. Repository metadata in
`package.yaml` still refers to an older GitHub location; this project's source
is [whatsupfudd/ai_server](https://github.com/whatsupfudd/ai_server).

## Prepare the environment

You need PostgreSQL, an existing S3-compatible bucket, a JWT signing key, and
credentials for at least one implemented provider. The invocation path currently
requires S3 configuration even for a text-only provider call.

### 1. Configure the application

Configuration-file selection uses this precedence:

1. `--config PATH` or `-c PATH`.
2. Environment variable `aiserverCONF`, with that exact capitalization.
3. `~/.fudd/aiserver/config.yaml`.

The help text's `~/.aiserver/config.yaml` default is outdated. The loader
currently accepts the `.yaml` extension, not `.yml`.

Create `~/.fudd/aiserver/config.yaml` outside the repository:

```yaml
server:
  host: "127.0.0.1"
  port: 8886

db:
  host: "127.0.0.1"
  port: 5432
  user: "aiserver"
  passwd: "REPLACE_WITH_DATABASE_PASSWORD"
  dbase: "aiserver"

jwt:
  jEnabled: true
  keyFile: "$HOME/.fudd/aiserver/jwkConf.json"

# Disabled for the local curl examples below.
cors:
  oEnabled: false

s3store:
  host: "http://127.0.0.1:9000"
  region: "us-east-1"
  bucket: "aiserver"
  accessKey: "REPLACE_WITH_S3_ACCESS_KEY"
  secretKey: "REPLACE_WITH_S3_SECRET_KEY"
```

Use a bare hostname or IP for `server.host`, without `http://`. This overrides
the unsuitable URL-shaped runtime default. Adjust storage endpoint, region,
and credentials for your service; the asset-ingestion path expects the bucket
to exist already.

Protect the configuration file and signing key with restrictive permissions.
`jwt.keyFile` supports the `$VARIABLE/path` form shown above. Database and S3
fields are literal strings, with no general environment-variable expansion.

`AISERVER_HOME` changes the default signing-key directory, not the
configuration-file lookup. `jwt.jEnabled: false` selects a temporary signing
key; it does **not** remove authentication from the route types, and tokens
signed with that temporary key do not survive a restart.

For a browser client, enable CORS and list its exact origin:

```yaml
cors:
  oEnabled: true
  allowed:
    - "http://localhost:8885"
```

The current private-route CORS policy requires an `Origin` header. With CORS
enabled, command-line clients may need to send an allowed origin too. CORS is
not a substitute for authorization.

### 2. Prepare PostgreSQL and service records

[Support/model_1.sql](Support/model_1.sql) describes the database model and
enables `uuid-ossp`. It is not a versioned migration or complete bootstrap
system: there are no bundled client accounts, provider credentials, or service
function seeds.

**Correct the table-creation order before applying it to an empty database.**
`KnowConn` references `OntoNode` before that table is created. In a reviewed
local copy of the SQL, move the `KnowConn` definition after `ontology` and
`OntoNode`. Apply that copy with `psql -v ON_ERROR_STOP=1` using a role with
the necessary database and extension privileges. Existing tables are not
upgraded by `CREATE TABLE IF NOT EXISTS`.

Provision the following records through your database administration process:

| Record | Required relationship or value |
| --- | --- |
| `account` | Client account with a name and generated `eid` |
| `authentication` | Linked client credential; the current login query uses `method = 1` and compares `secret` directly |
| `aiservice` | Active provider with a dispatch name from the support matrix |
| `servfunction` | Active function linked by `aiservice_fk`, with an implemented `label` and generated `eid` |
| `servaccount` | Active provider account with `acctName = '-system'` |
| `servauth` | Credential linked to that provider account; `secret` is the provider API key |

The `servfunction` definition also requires `pricingRule`, `privilegeRule`,
`endpoint`, and `category`. These are metadata fields in the current dispatch
path: adapter code supplies the actual HTTP endpoint, and pricing or privilege
rules are not executed as policies.

The schema comment calling authentication method 1 “md5” does not implement
password hashing. The login code performs a direct comparison with the
submitted string. Use development credentials while addressing the security
limits below.

Provider keys are read from PostgreSQL, not from variables such as
`OPENAI_API_KEY` or `ANTHROPIC_API_KEY`. Keep one unambiguous matching credential
for each active `-system` provider account: the invocation lookup expects at
most one row and does not filter `servauth.status` or select the newest row.

Find the function UUIDs for your environment with:

```sql
SELECT s.name AS service, f.label AS function, f.eid AS function_uuid
FROM aiservice AS s
JOIN servfunction AS f ON f.aiservice_fk = s.uid
WHERE s.status = 1 AND f.status = 1
ORDER BY s.name, f.label;
```

Service definitions are loaded at startup. Restart after changing the active
service/function catalogue. `/client/listServices` currently returns example
data and must not be used to discover actual function UUIDs.

### 3. Create a signing key

Use an existing managed JWK or generate a new one with the provided helper.
Create the directory first, and generate only when no key already exists:

```bash
mkdir -p "$HOME/.fudd/aiserver"
chmod 700 "$HOME/.fudd/aiserver"
stack ghci aiserver:lib
```

In GHCi:

```haskell
import qualified HttpSup.JWT as JWT
import System.Directory (getHomeDirectory)
homeDir <- getHomeDirectory
result <- JWT.saveNewJWKToFile (homeDir <> "/.fudd/aiserver/jwkConf.json")
either putStrLn (const (putStrLn "JWK saved")) result
```

The helper writes the private JWK and a `.pub` companion. Do not print or
commit the private key. After leaving GHCi, restrict its permissions:

```bash
chmod 600 "$HOME/.fudd/aiserver/jwkConf.json"
chmod 600 "$HOME/.fudd/aiserver/config.yaml"
```

### 4. Start the server

```bash
stack exec aiserver -- server
```

Or select a configuration explicitly:

```bash
stack exec aiserver -- --config /path/to/config.yaml server
```

The server connects to PostgreSQL, loads the signing key and active service
definitions, constructs its S3 connection, and starts Warp. Startup does not
verify every provider credential or prove that each provider endpoint works.

## Make a first request

The examples assume the local configuration above, a provisioned client, and
an active ElevenLabs `text_to_speech` function. They require `curl` and `jq`.
The invocation sends paid work to the configured provider.

### 1. Authenticate

Create a private `login.json` containing your development credentials:

```json
{
  "username": "REPLACE_WITH_CLIENT_NAME",
  "secret": "REPLACE_WITH_CLIENT_SECRET"
}
```

```bash
umask 077
chmod 600 login.json
AI_SERVER_URL='http://127.0.0.1:8886'
curl --fail-with-body --silent --show-error \
  -H 'Content-Type: application/json' \
  --data-binary @login.json \
  "$AI_SERVER_URL/login" > login-response.json

AI_SERVER_JWT=$(jq -er \
  'select(.tag == "AuthenticatedLR") | .contents.jwt' \
  login-response.json)
```

The login response uses Aeson's tagged-sum representation:
`AuthenticatedLR`, `UnauthorizedLR`, or `ErrorLR`. A successful response
contains `contents.clientInfo`, `contents.connID`, and `contents.jwt`.
Check the tag even when the HTTP response is successful.

### 2. Invoke the function

Save this as `request.json`, replacing `function` with the actual
`servfunction.eid` for ElevenLabs `text_to_speech`:

```json
{
  "function": "REPLACE_WITH_FUNCTION_UUID",
  "context": null,
  "parameters": {},
  "content": "Hello from the FUDD AI Server.",
  "files": [],
  "references": []
}
```

The empty parameter object uses the adapter's default voice. To select a
voice available to your provider account, use
`"parameters": {"voice": "YOUR_VOICE_ID"}`.

```bash
curl --fail-with-body --silent --show-error \
  -H "Authorization: Bearer $AI_SERVER_JWT" \
  -H 'Content-Type: application/json' \
  --data-binary @request.json \
  "$AI_SERVER_URL/invoke" > invocation.json

AI_REQUEST_ID=$(jq -er '.requestEId' invocation.json)
```

The response contains `requestEId`, `contextEId`, `status`, and `result`.
An initial `status: "OK"` with `result: null` acknowledges request recording;
it does not mean the provider completed successfully. `contextEId` currently
duplicates the request UUID and is not a working conversation-context handle.

### 3. Retrieve the result

```bash
curl --fail-with-body --silent --show-error \
  -H "Authorization: Bearer $AI_SERVER_JWT" \
  "$AI_SERVER_URL/invoke/response?tid=$AI_REQUEST_ID" > response.json

jq '.status, .result.result' response.json
```

Repeat the retrieval after a short delay while the result is pending, with a
timeout appropriate to the operation. Inspect the **nested result tag**:

| `.result.result.tag` | Meaning and action |
| --- | --- |
| `NoResponseYetRK` | No stored answer or recorded failure was found; poll again within your timeout |
| `TextBlockRK` | Read `.result.result.contents.content`; `format` identifies plain text, JSON, base64, or Markdown |
| `AssetRK` | Read `.result.result.contents.assetEId` and download the asset |
| `AbortedRK` | Recorded failure; outer `status` is `ABORT`, with details in the tagged contents |

Pending replies also have outer `status: "OK"`. An unknown request UUID can
produce `NoResponseYetRK`, so retain and use the ID returned by submission.
For `JsonTF`, the text-block content is a JSON string that needs a second JSON
decode if your client wants its structured value.

### 4. Download generated audio

After receiving `AssetRK`:

```bash
AI_ASSET_ID=$(jq -er \
  '.result.result | select(.tag == "AssetRK") | .contents.assetEId' \
  response.json)

curl --fail-with-body --silent --show-error \
  -H "Authorization: Bearer $AI_SERVER_JWT" \
  "$AI_SERVER_URL/asset/$AI_ASSET_ID" \
  --output speech.mp3
```

The asset route returns bytes and the stored media type. Choose the filename
for the actual output format: Google speech assets can contain raw PCM rather
than an MP3 or WAV container. Downloading an asset does not transcode it.

## API reference

Routes are defined in [Routing.ClientR](src/Routing/ClientR.hs); request and
response shapes are in [Api.RequestTypes](src/Api/RequestTypes.hs) and
[Api.ResponseTypes](src/Api/ResponseTypes.hs). There is no `/v1` prefix.

### Implemented request path

| Method and route | Purpose |
| --- | --- |
| `POST /login` | Authenticate a database-backed client and return a JWT |
| `POST /invoke` | Record and dispatch a registered function invocation |
| `GET /invoke/response?tid=UUID` | Read a stored result or report pending/aborted state |
| `GET /asset/UUID` | Read asset metadata and retrieve the S3 object |

Use a bearer JWT for client calls. Although private routes are grouped under
Servant authentication, handler-level enforcement is incomplete; see the
security limitations below. The login response supplies a token in JSON;
do not assume a browser login cookie is set automatically.

### Invocation fields

| Field | JSON type | Current interpretation |
| --- | --- | --- |
| `function` | UUID string | Identifies `servfunction.eid`, not a provider name or model ID |
| `context` | UUID string or `null` | Accepted by the request type; not used to assemble conversation history |
| `parameters` | Object | Common adapter extraction retains string-valued entries; numeric and boolean values are skipped |
| `content` | JSON value | Implemented adapters expect a JSON string containing the input text |
| `files` | Array of UUID strings | Accepted but not resolved into inputs by the implemented invocation path |
| `references` | Array of UUID strings | Accepted but not used to assemble prior requests or context |

For example, model selection where supported is
`"parameters": {"model": "PROVIDER_MODEL_ID"}`. A numeric option consumed by
the string parameter map must also be a string. Each adapter determines which
parameters it actually uses; this is not a transparent provider-API proxy.

### Declared routes with placeholder behavior

| Route group | Current behavior |
| --- | --- |
| `GET /help` | Static help fragment, not generated API documentation or a readiness check |
| `GET /client/:clientId` | Fabricated client data |
| `POST /client` | Password/preferences handlers share the same method and path; they are placeholders, not distinct usable endpoints |
| `GET /client/listServices` | Fabricated catalogue entry |
| `POST /repeat` | Returns an acknowledgement without replaying work |
| `POST /invoke/resource` | Returns a fabricated error response |
| `GET /retrieve/:requestId` | Placeholder; use `/invoke/response?tid=...` |
| `POST /storage`, `GET /storage/:itemId`, `DELETE /storage/:itemId` | Placeholder responses; these do not implement general asset upload, download, or deletion |
| `/admin`, `/admin/:svcId`, `/admin/quota/:clientId`, `/admin/newClient` | Placeholder administration handlers |

The optional `mode` query on response retrieval and `p` query on asset retrieval
are logged but do not currently select alternate representations.

## Architecture

The working path is implemented by `Service.Opers`, rather than the experimental
job-manager modules:

```mermaid
sequenceDiagram
    participant C as Client
    participant A as AI Server
    participant D as PostgreSQL
    participant P as Provider
    participant S as S3
    C->>A: POST /invoke
    A->>D: Record request
    A-->>C: Request UUID
    Note over A,P: Provider work runs in a forked thread
    A->>P: Invoke registered function
    P-->>A: Text or media
    opt Media result
        A->>S: Store asset bytes
    end
    A->>D: Store response and execution outcome
    C->>A: GET /invoke/response
    A->>D: Look up result
    A-->>C: Text or asset UUID
```

The background call can begin before the acknowledgement reaches the client;
the diagram shows the logical interaction, not a strict scheduling guarantee.

### Persistence and execution

`processInvocation` records the account, function UUID, and parameters in
`crequest`, resolves the provider and its `-system` credential, then forks the
provider call. Responses are written to `cresponse`; `ReqExec` records terminal
outcomes. Binary results use `Asset` and `AssetResponseLink`, with the asset
UUID as the S3 object key.

The input text, files, references, and requested context are not persisted by
`serializeInvocation`. The database records therefore do not yet provide a
complete replayable input history.

The schema also describes sessions, memories, knowledge, service access, and
financial records. Their presence does not establish working conversation
memory, retrieval-augmented generation, policy enforcement, or billing.

### Source map

| Area | Source |
| --- | --- |
| CLI and configuration | [Options.Cli](src/Options/Cli.hs), [Options.ConfFile](src/Options/ConfFile.hs), [Options](src/Options.hs) |
| Server construction | [Commands.Server](src/Commands/Server.hs), [Api.Serve](src/Api/Serve.hs) |
| Routes and handlers | [Routing.ClientR](src/Routing/ClientR.hs), [Routing.ClientH](src/Routing/ClientH.hs) |
| Authentication | [Api.Session](src/Api/Session.hs), [HttpSup.JWT](src/HttpSup/JWT.hs) |
| Request dispatch and result persistence | [Service.Opers](src/Service/Opers.hs), [DB.Opers](src/DB/Opers.hs) |
| Provider catalogue and credentials | [Service.DbOps](src/Service/DbOps.hs), [Service.Types](src/Service/Types.hs) |
| Provider adapters | [ElevenLabs](src/Service/ElevenLabs.hs), [FishAudio](src/Service/FishAudio.hs), [Anthropic](src/Service/Anthropic.hs), [GoogleAI](src/Service/GoogleAI.hs), [Flux](src/Service/Flux.hs) |
| Asset metadata and bytes | [Assets.Storage](src/Assets/Storage.hs), [Assets.S3Ops](src/Assets/S3Ops.hs) |
| Database model | [Support/model_1.sql](Support/model_1.sql) |
| Experimental execution helpers | [Service.JobManager](src/Service/JobManager.hs), [Service.RemoteJobs](src/Service/RemoteJobs.hs) |

## Operational limits

### Security and access control

The current implementation is intended for a trusted deployment while these
issues are addressed:

- Login compares stored and submitted secrets directly and does not enforce
  the authentication row's status. Login and other diagnostic paths can log
  credentials, tokens, provider headers, or full input content.
- Response and asset handlers do not check `AuthResult` or ownership. UUIDs
  identify objects; they do not authorize access to them.
- `checkValidClient` uses the account UID as a connection UID, and its aggregate
  query can accept a missing connection. It is not reliable session-revocation
  enforcement.
- JWT creation passes no standard expiration to `makeJWT`; the custom
  `ClientInfo.expiry` field is not explicitly enforced by the handlers.
- Provider keys are shared through `-system` accounts. Service-access rows,
  privilege rules, quotas, and admin roles are not enforced by dispatch.

Keep credentials and logs private. A public deployment needs explicit
authentication and ownership checks, password handling, token expiry and
revocation, request limits, and TLS termination; enabling JWT or CORS alone
does not supply these controls.

### Reliability and result handling

| Area | Current behavior |
| --- | --- |
| Background execution | One `forkIO` per invocation; no wired bounded queue, durable claim, or restart recovery |
| Failure handling | Returned adapter errors are recorded, but uncaught exceptions can terminate a worker without recording failure |
| Retries and cancellation | No general automatic retry, idempotency-key contract, or working cancellation endpoint |
| Multiple results | Storage can create multiple response rows, while retrieval expects at most one; multi-output retrieval is incomplete |
| Mixed text and assets | The dispatcher persists assets but drops accompanying text in the mixed-result branch |
| Structured results | `ComplexReplySR` is not persisted by the current result partitioning |
| Storage consistency | Object upload, asset registration, response linking, and completion are separate operations; failures can leave partial records or orphaned objects |
| Asset downloads | The HTTP asset handler materializes the object in memory; large downloads need resource planning |
| Accounting | Provider usage may be decoded inside adapters, but there is no complete usage, pricing, quota, or billing pipeline |

`Service.JobManager` contains an in-memory STM queue prototype, but the HTTP
invocation path does not use it. Its status lookup, cancellation, and statistics
return placeholders. `Service.RemoteJobs` is experimental and is likewise not
wired into normal requests.

If polling stays pending, inspect `crequest`, `reqexec`, `cresponse`, asset
records, and server logs before resubmitting. A new invocation creates a new
request and may incur another provider charge. Back up PostgreSQL and the
asset bucket together.

### Command-line tools

```bash
stack exec aiserver -- --help
stack exec aiserver -- version
stack exec aiserver -- --config /path/to/config.yaml server
```

Global `--config` and `--debug` options precede the command. Configuration is
loaded before command dispatch; parser-generated `--help` can run without it.

`test SUBCMD` is a developer S3 diagnostic, not a test suite. It currently
lists the bucket without applying `SUBCMD` as a prefix and prints the S3
configuration, including credentials. Avoid it in shared logs. YAML fields
such as `debug`, `primaryLocale`, `server.cache`, and database pool tuning
options are declared but not applied by the current option merger.

## Development and contributions

Report reproducible problems through
[GitHub issues](https://github.com/whatsupfudd/ai_server/issues). Include the
commit, route or command, provider/function label, and redacted input and
response. Never include provider keys, login tokens, or private media.

```bash
stack build
stack test
```

[test/Spec.hs](test/Spec.hs) currently only prints
`Test suite not yet implemented`; a passing command does not verify the
invocation lifecycle.

To add a provider or function:

1. Implement its adapter using the existing `ServiceContext`, `InvokeRequest`,
   and `ServiceResult` types.
2. Wire its service name and function label into dispatch.
3. Provision the service/function and provider-account records; restart to
   reload the catalogue.
4. Check request encoding, text/asset persistence, failure recording, and
   retrieval with a small controlled request.
5. Update the provider matrix and add regression coverage for the behavior.

FUDD's **SPPM** priorities guide improvements:

- **Security:** authorization and ownership, credential redaction, token
  lifecycle, and account isolation.
- **Productivity:** reproducible bootstrap data, real service discovery,
  useful errors, and predictable client response shapes.
- **Performance:** bounded concurrency, connection reuse, resource limits,
  and streaming large assets.
- **Maintainability:** typed adapter boundaries, schema migrations, complete
  request records, and tests for asynchronous failure and recovery.

Follow the existing Haskell conventions, including `OverloadedRecordDot`,
explicit request/response types, and Hasql SQL statements. Edit
[package.yaml](package.yaml) as the Hpack package definition and keep the
generated Cabal file consistent.

## License

BSD 3-Clause. See [LICENSE](LICENSE).
