# Commands

Reference for every `rebar3 nova` command. Run `rebar3 help nova <command>` for the flags of one command.

## `nova serve`: Auto-reload development server

Starts the application with auto-reload. Source file changes are automatically compiled and hot-loaded. Editing the router re-registers its routes, so new routes work without a restart.

```
$ rebar3 nova serve
```

File watching uses the [fs](https://hex.pm/packages/fs) library. On Linux and the BSDs it needs `inotifywait` from inotify-tools (`apt install inotify-tools`, `dnf install inotify-tools`, `pacman -S inotify-tools`). Without it, serve prints a warning and runs without reloading.

Serve takes the `rebar3 shell` flags `--config`, `--name`, `--sname`, `--setcookie`, `--script` and `--apps`.

The commands that read routes (`routes`, `audit`, `openapi`, `doctor`, `gen_test`) build the route table with the project's own Nova, which must be 0.18 or later.

## `nova routes`: List compiled routes

Lists the compiled routes, one per line, sorted, with method, path and handler.

```
$ rebar3 nova routes
```

## `nova gen_controller`: Generate a controller

Scaffolds a controller module with stub functions for CRUD actions.

```
$ rebar3 nova gen_controller --name users
===> Created src/controllers/myapp_users_controller.erl

$ rebar3 nova gen_controller --name users --actions list,show
===> Created src/controllers/myapp_users_controller.erl
```

**Options:**

| Flag | Required | Default | Description |
|------|----------|---------|-------------|
| `--name`, `-n` | yes |: | Controller name |
| `--actions`, `-a` | no | `list,show,create,update,delete` | Comma-separated actions to generate |

Generated functions take the Nova request map and return stub responses:
- `list/1`, `show/1`, `update/1` return `{json, #{~"message" => ~"TODO"}}`
- `create/1` returns `{json, 201, #{}, #{~"message" => ~"TODO"}}`
- `delete/1` returns `{status, 204}`

The output is erlfmt-formatted, so `rebar3 fmt --check` passes right after generating.

If the file already exists, the command skips it with a warning.

## `nova gen_resource`: Generate a full resource

Combines controller generation, JSON schema creation, and prints route snippets to add to your router.

```
$ rebar3 nova gen_resource --name products
===> Created src/controllers/myapp_products_controller.erl
===> Created priv/schemas/product.json
===>
===> Add these route groups to your router:
===>   #{prefix => "",
===>     routes => [
===>         {"/products", fun myapp_products_controller:list/1, #{methods => [get]}},
===>         {"/products/:id", fun myapp_products_controller:show/1, #{methods => [get]}}
===>     ]},
===>   #{prefix => "",
===>     %% Placeholders: replace require_bearer/1 with your security function
===>     %% and myapp_body_limit with a plugin that refuses large bodies. Until
===>     %% both exist, these routes fail closed.
===>     security => fun myapp_auth_security:require_bearer/1,
===>     %% Says that the security function does not read the decoded body.
===>     %% Nova 0.18 and earlier do not read this key.
===>     security_reads_body => false,
===>     %% The group sets its own plugins instead of inheriting a global body
===>     %% decoder that reads any size of body. Nova 0.18 and earlier run
===>     %% pre_request/4 before security. A later Nova runs it once security
===>     %% let the request through, and asks a plugin of yours in this group
===>     %% to have pre_security/4, which it runs before security.
===>     plugins => [
===>         {pre_request, myapp_body_limit, #{}},
===>         {pre_request, nova_request_plugin, #{decode_json_body => true}},
===>         {pre_request, nova_json_schemas, #{}}
===>     ],
===>     routes => [
===>         {"/products", fun myapp_products_controller:create/1, #{methods => [post], extra_state => #{json_schema => "schemas/product.json"}}},
===>         {"/products/:id", fun myapp_products_controller:update/1, #{methods => [put], extra_state => #{json_schema => "schemas/product.json"}}},
===>         {"/products/:id", fun myapp_products_controller:delete/1, #{methods => [delete]}}
===>     ]}
```

Create, update and delete come in a group of their own behind a `security` function, so pasting the snippet does not make the writes public. Until you replace the placeholders with your own security function and body limit plugin, those routes fail closed. The group lists its own plugins, with a body limit ahead of the body decoder. Nova 0.18 and earlier run pre-request plugins before security, where an inherited global body decoder would read a body of any size from a request without a token; a later Nova runs them once security has let the request through, and warns about a group whose security function may expect the decoded body, and about a plugin of your own in such a group that has no `pre_security/4`, the callback it runs before security: give the body limit plugin one, which can refuse on the `content-length` header without reading the body. `security_reads_body => false` says that the function does not read it; remove the line, and list the decoder under `plugins_before_security`, if yours does. Nova 0.18 and earlier do not read the key. A group's plugins replace the global ones, so `nova_json_schemas` is listed again when a route has a `json_schema`.

**Options:** Same as `gen_controller`.

The JSON schema is placed in `priv/schemas/{singular}.json` as a starting point: a draft-06 schema (the newest draft [nova_json_schemas](https://github.com/novaframework/nova_json_schemas) validates) with a required `name`. The resource name is naively singularized by stripping a trailing "s".

## `nova gen_test`: Generate a Common Test suite

Scaffolds a CT suite with a test case per route of `myapp_{name}_controller`, using `httpc`.

```
$ rebar3 nova gen_test --name users
===> Created test/myapp_users_controller_SUITE.erl
```

**Options:**

| Flag | Required | Default | Description |
|------|----------|---------|-------------|
| `--name`, `-n` | yes |: | Resource name |

The paths, prefixes included, come from the compiled routes; with no routes for the controller yet, the suite assumes the `gen_resource` routes under `/{name}`. The generated suite starts `inets` and the application in `init_per_suite`, reads the port from the `nova` `cowboy_configuration` it runs with, uses `1` for path bindings and sends `{"name": "test"}` as the body, so it passes against the generated controller. Adapt the expectations as you implement the actions.

## `nova gen_auth`: Generate email/password authentication

Generates a migration, user and token schemas, an accounts module, a security module, session, registration and user controllers and a Common Test suite, for a project that uses [Kura](https://github.com/Taure/kura) and `bcrypt`, and prints the route groups to add to the router.

```
$ rebar3 nova gen_auth
```

The controllers store the session token of a user who registers, logs in or changes password or email with the call the project's Nova has for it: `nova_session:sign_in(Req, Key, Token)`, which moves the client to a new session id, on a Nova later than 0.18, and `nova_session:set(Req, Key, Token)` on Nova 0.18 and earlier. The generator does not overwrite files, so after upgrading Nova change the four `set` calls to `{ok, _SignedIn} = nova_session:sign_in(Req, Key, Token)` by hand. Logging out deletes the whole session. The protected route group says `security_reads_body => false`: its security function reads the session, not the decoded body.

## `rebar3 new nova_websocket`: Generate a WebSocket controller

A `rebar3 new` template rather than a `rebar3 nova` command. Run it from the application root:

```
$ rebar3 new nova_websocket chat
===> Writing src/controllers/chat_ws_controller.erl
```

The module implements the `nova_websocket` behaviour with stub `init/1`, `websocket_init/1`, `websocket_handle/2`, `websocket_info/2` and `terminate/3` callbacks. Route it with `protocol => ws`:

```erlang
{"/chat", chat_ws_controller, #{protocol => ws}}
```

## `nova openapi`: Generate OpenAPI 3.0.3 or 3.1.0 spec

Generates an OpenAPI JSON specification, 3.0.3 by default, from compiled controller routes, the JSON schemas found in `priv/schemas/` and the Erlang types named by `json_type` routes. Static files, error pages and inline funs are left out.

```
$ rebar3 nova openapi
===> OpenAPI spec written to /path/to/myapp/priv/assets/openapi.json

$ rebar3 nova openapi --prefix /api --output docs/openapi.json
$ rebar3 nova openapi --title "My API" --api-version 1.0.0
$ rebar3 nova openapi --openapi 3.1
$ rebar3 nova openapi --compare schemas/user.json user_api:new_user
```

**Options:**

| Flag | Required | Default | Description |
|------|----------|---------|-------------|
| `--output`, `-o` | no | `priv/assets/openapi.json` | Output file path |
| `--title`, `-t` | no | app name | API title |
| `--api-version`, `-v` | no | `0.1.0` | API version string |
| `--prefix`, `-p` | no | (every route) | Only document paths under this prefix, e.g. `/api` |
| `--openapi` | no | `3.0` | `3.0` writes OpenAPI 3.0.3, `3.1` writes 3.1.0 |
| `--compare`, `-c` | no | | A schema file to compare with a type, followed by `module:type`. Prints the differences and writes no spec |

Responses follow the method: `201` for POST, `204` for DELETE and `200` otherwise, plus `400` when the route has a request schema and `404` when the path has parameters. A route's `extra_state => #{json_schema => "schemas/x.json"}`, the key [nova_json_schemas](https://github.com/novaframework/nova_json_schemas) validates request bodies with, becomes the request body schema of POST, PUT and PATCH operations; it is not used to describe responses. Schemas are read from `priv/schemas` and its subdirectories and named by their relative path, so `priv/schemas/v1/user.json` is the component `v1.user`. Symlinked files and directories under `priv/schemas` are skipped with a warning, so the spec cannot pick up files from elsewhere on the machine. `$schema` and `$id` are dropped from the component schemas, which OpenAPI 3.0 does not allow.

A `$ref` to another schema file is resolved against the file it is in and points at that file's component: `"address.json"` becomes `#/components/schemas/address` and `"../tag.json#/properties/id"` becomes `#/components/schemas/tag/properties/id`. A fragment-only ref such as `#/definitions/x` is rooted at its own component. Absolute URIs are kept as written. Local paths (`file:` URIs and drive paths) and file refs that match no schema under `priv/schemas` are kept too, with a warning.

### Typed request bodies

A route with `extra_state => #{json_type => {Module, Type}}`, the typed mode of nova_json_schemas, gets its request body schema from the Erlang type. The schema is derived with [spectra](https://hex.pm/packages/spectra) when the command runs, from the compiled project, and named `Module.Type` (`user_api.new_user`; `{type, page, 1}` gives `user_api.page_1`, `{record, user}` gives `user_api.user`). A route with both `json_schema` and `json_type`, a type spectra cannot read, two types with one component name, or a type whose name is also a schema file's component name stops the command with an error.

spectra writes JSON Schema 2020-12, the dialect of OpenAPI 3.1. With `--openapi 3.1` the type schemas are used as spectra writes them. With the default 3.0 they are rewritten into the 3.0 dialect:

| JSON Schema 2020-12 | OpenAPI 3.0 |
| --- | --- |
| `$schema`, `$id`, `$comment` | dropped |
| `"type": [T, "null"]` | `"type": T, "nullable": true` |
| `"type": [A, B]` | `anyOf` with one schema per type |
| `"type": "null"` | `"nullable": true, "enum": [null]` |
| `anyOf` with a `{"type": "null"}` branch | the other branches made nullable; a lone branch is unwrapped |
| `enum` holding `null` | kept, with `"nullable": true` |
| `"const": V` | `"enum": [V]` |
| `"exclusiveMinimum": N` / `"exclusiveMaximum": N` | `"minimum": N, "exclusiveMinimum": true` / `"maximum": N, "exclusiveMaximum": true` |
| `"examples": [V, ...]` | `"example": V` |
| `prefixItems` | `items` (an `anyOf` of the positions), plus `maxItems` when `"items": false` |
| `propertyNames` | dropped (3.0 cannot say it) |

Other keywords are kept. The JSON schema files are used as before; only their `$schema` and `$id` are dropped.

spectra writes `"additionalProperties": false` for a map type with only fixed keys, but its decoder ignores unknown keys, so the spec is stricter than the server (andreashasse/spectra#212).

### Comparing a schema file with a type

When you move a route from `json_schema` to `json_type`, `--compare` shows what the type would change:

```
$ rebar3 nova openapi --compare schemas/user.json user_api:new_user
===> Comparing priv/schemas/user.json with user_api:new_user (OpenAPI 3.0)
  /properties/age/maximum: file 120, type 150
  /properties/email: only in file: {"type":"string"}
  /required: file ["age","name"], type ["age","name","role"]
```

The file is a path relative to `priv`, as in `json_schema`, or any path to a file. Both schemas are put in the dialect `--openapi` selects before they are compared, and `required` and `enum` are compared as sets. No spec is written.

By default the spec goes to `priv/assets`, which apps made with `rebar3 nova new` serve under `/assets`; the `rebar3 new nova` templates do not serve that directory. It lists every route, so pass `--output` with a path outside `priv/assets` to keep it private. No Swagger UI page is written: earlier versions wrote a `swagger.html` that loaded Swagger UI from a CDN. Serve a self-hosted copy if you want one.

## `nova middleware`: Show plugin/middleware chains

Displays global plugins and per-route-group plugin chains, preserving the grouping defined in your router's `routes/1` function.

```
$ rebar3 nova middleware

=== Global Plugins ===
  (none)

=== Route Groups (myapp_router) ===

  Group: prefix=/  security=false
  Plugins:
    (inherits global: none)
  Routes:
    GET /heartbeat -> myapp_health_controller:heartbeat
    GET /health -> myapp_health_controller:health
    STATIC /assets/[...] -> assets
    WS /ws -> myapp_ws (websocket)
    STATUS 404 -> myapp_error_controller:not_found

  Group: prefix=/api  security=fun myapp_auth:validate_token/1
  Plugins:
    pre_request: nova_cors_plugin #{allow_origins => <<"*">>}
    pre_request: nova_request_logger #{level => info}
  Routes:
    GET /users -> myapp_users_controller:list
    POST /users -> myapp_users_controller:create
```

Groups that don't specify their own `plugins` key inherit from the global Nova plugin configuration. The routes are those `routes/1` returns for the `environment` in sys.config, or for the default of the project's Nova when it is not set: `dev` up to Nova 0.18, `prod` for a later one.

## `nova config`: Show Nova configuration

Displays the settings Nova reads from `sys.config`, grouped by the application env each one is read from, with current values or `(default)` when using built-in defaults. `json_lib` and `use_sessions` belong to the bootstrap application; a value set under `nova` instead is pointed out. The defaults are those of the project's Nova: an unset `environment` is `dev` up to Nova 0.18 and `prod` for a later one.

```
$ rebar3 nova config

=== Nova Configuration ===

  {nova, [...]}
    bootstrap_application     myapp
    environment               dev
    cowboy_configuration      #{port => 8080}
    plugins                   [] (default)
    use_stacktrace            false (default)
    render_error_pages        true (default)
    use_strict_routing        false (default)
    session_manager           nova_session_ets (default)
    dispatch_backend          persistent_term (default)

  {myapp, [...]}
    json_lib                  json (default)
    use_sessions              true (default)
```

Warns if `bootstrap_application` is not set.

With a Nova later than 0.18 in the project, the settings that Nova checks when it starts are listed under `nova` as well:

```
    non_canonical_paths       reject (default)
    trusted_origins           same_host (default)
    csrf_token                undefined (default)
    secret_key_base           set (not shown)
    max_sessions              1000000 (default)
    plugins_before_security   [] (default)
```

The value of `secret_key_base` is never printed. A setting that Nova no longer has and does not start with is listed with the one to use instead.

## `nova audit`: Audit route security

Checks compiled routes for common security issues and prints findings grouped by severity. The routes are those of the application and of the `nova_apps` declared for it in sys.config (nested ones included), compiled for one Nova environment, so routes that `routes(prod)` returns are audited with `--env prod`. The first line of the report says what was audited, what was not and which config `nova_apps` came from. `nova_apps` are read from the shell config unless `--config` names another; with an `--env` other than `dev` and no `--config`, the report notes that the dev config was used. A `.config.src` works: `${VAR}` and `${VAR:-Default}` are replaced from the environment or the default before it is read, as relx does. The audit sets the Nova environment and the `router_module`s from the config only while it compiles the routes.

`audit` and `openapi` read Nova's route records as nova 0.18.1 defines them. A route whose handler they do not recognise, as a later nova that changes those records would cause, is left out of the report and named in a warning; upgrade rebar3_nova when you see one.

```
$ rebar3 nova audit --env prod --config config/prod_sys.config.src

=== Security Audit ===

  Audited routes(prod) of myapp. Not covered: static files and error pages. nova_apps read from config/prod_sys.config.src.

  WARNINGS:
    POST /users (myapp_users_controller) has no security
    PUT /users/{id} (myapp_users_controller) has no security
    DELETE /users/{id} (myapp_users_controller) has no security

  INFO:
    GET /users (myapp_users_controller) has no security
    GET /health (myapp_health_controller) has no security

  Summary: 3 warning(s), 2 info(s)
```

**Options:**

| Flag | Required | Default | Description |
|------|----------|---------|-------------|
| `--env`, `-e` | no | `dev` | Nova environment passed to the routers' `routes/1` |
| `--config`, `-c` | no | the shell config | sys.config or `.config.src` to read `nova_apps` (and `router_module`) from |
| `--strict`, `-s` | no | `false` | Fail when there are warnings, for CI |

**Rules checked:**
- **Warning**: Mutation methods (POST, PUT, DELETE, PATCH) without a security callback
- **Warning**: Wildcard method (`'_'`) matching all HTTP methods on a route (once per route)
- **Info**: GET routes without a security callback

Static file routes, error pages, websocket and other cowboy handlers, and routes served outside `nova_router` (such as `arizona_nova` routes) are not audited; the coverage line names them. Findings are sorted by path and method.

## `nova doctor`: Diagnose project health

Runs a suite of read-only checks against the current project and reports findings grouped by section. Each finding has a level (`ok`, `warning`, or `error`). Ok findings are collapsed by default; pass `-v` to expand them.

```
$ rebar3 nova doctor

=== Nova Doctor ===

✅ Toolchain
    (3 ok, run with -v for detail)

✅ Project structure
    (3 ok, run with -v for detail)

⚠️ Configuration    1 warning(s)
    ! json_lib is set under nova
        hint: Nova reads json_lib from the bootstrap application; move it to {myapp, [...]}

✅ Routes
    (55 ok, run with -v for detail)

✅ Dependencies
    (2 ok, run with -v for detail)

⚠️ Security hygiene    1 warning(s)
    ! erl_crash.dump in project root
        hint: Delete it (already gitignored)

✅ Build artifacts
    (2 ok, run with -v for detail)

--
Summary: 67 ok, 2 warning(s), 0 error(s)
```

**Sections:**

| Section | Checks |
|---------|--------|
| `toolchain` | OTP version, rebar3 version, `.tool-versions` or `mise.toml` pinning |
| `project` | `bootstrap_application` set, the router (`router_module` or `<app>_router`) exports `routes/1`, `.app.src` lists `nova` in `applications` |
| `config` | `json_lib` (read from the bootstrap app) is loaded and exports `encode/1` and `decode/1`; `{json_lib, json}` is an error with a Nova whose request decoding expects `{ok, Term}`; `json_lib` set under `nova`; Cowboy port; `session_manager`, `use_sessions`, and the unused `session_backend` key. With a Nova later than 0.18: an unset `environment` (read as `prod`), and the settings that Nova checks when it starts (`non_canonical_paths`, `trusted_origins`, `csrf_token`, `secret_key_base`, `max_sessions`, `plugins_before_security`), checked by the project's Nova itself, so a value it does not start with is an error here; a setting it no longer has; `{csrf_token, stateless}` without `secret_key_base`; one of them set under the bootstrap app, where Nova does not read it. The value of `secret_key_base` is in no finding |
| `routes` | Every compiled route resolves to an exported handler (or captured fun); flags duplicate `{method, path}` pairs; names a route group setting that Nova refuses to compile the routes with |
| `deps` | `rebar.lock` committed, active profiles |
| `security` | `erl_crash.dump` and `.env` presence vs `.gitignore` (asked of `git check-ignore` in a git repository; otherwise a whole `.gitignore` line, so `.envrc` does not count), and a literal `-setcookie` in `config/vm.args(.src)` (a warning, so projects from 0.13.4 and earlier still pass) |
| `build` | `_build/default` and app `ebin` exist |

**Options:**

| Flag | Required | Default | Description |
|------|----------|---------|-------------|
| `--only` | no | (all) | Comma-separated section ids to run |
| `--skip` | no | (none) | Comma-separated section ids to skip |
| `-v`, `--verbose` | no | `false` | Expand `ok`-level findings, not just warnings/errors |
| `-s`, `--strict` | no | `false` | Exit with code 1 if any warnings are reported (useful in CI) |

Exit code is `0` when there are no errors. Errors always fail; warnings only fail under `--strict`.

```
$ rebar3 nova doctor --only routes
$ rebar3 nova doctor --skip toolchain,deps -v
$ rebar3 nova doctor --strict
```

## `nova release`: Build a release

Runs `rebar3 as <profile> release`. It does not touch the OpenAPI spec: run `rebar3 nova openapi` with your options (`--prefix /api` to document only the API, `--output` to write outside the public `priv/assets`) as a separate command before releasing if the spec should be refreshed. Do not chain them with `rebar3 do`: the default-profile compile `openapi` needs would leave ErlyDTL templates out of the release.

```
$ rebar3 nova release
===> Building release with profile 'prod'
===> Release built successfully with profile 'prod'

$ rebar3 nova release --profile staging
```

**Options:**

| Flag | Required | Default | Description |
|------|----------|---------|-------------|
| `--profile`, `-p` | no | `prod` | Release profile to use |
