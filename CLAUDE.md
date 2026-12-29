# rebar3_nova

Rebar3 plugin for scaffolding and managing Nova framework projects.

## Build
```bash
rebar3 compile
```

## Commands provided
```bash
rebar3 new nova myapp        # Create new Nova project
rebar3 nova serve            # Dev server with file watching + hot reload
rebar3 nova routes           # List compiled routes
rebar3 nova gen_controller   # Generate controller module
rebar3 nova gen_resource     # Generate controller + schema + route snippets
rebar3 nova gen_test         # Generate CT test suite
rebar3 nova gen_auth         # Generate email/password auth scaffolding
rebar3 nova openapi          # Generate OpenAPI spec to priv/assets/ (--prefix /api, --output)
rebar3 nova middleware       # Show plugin/middleware chains
rebar3 nova config           # Show Nova configuration
rebar3 nova audit            # Security audit of routes
rebar3 nova doctor           # Diagnose project health (toolchain, config, routes, build, ...)
rebar3 nova release          # Build release (rebar3 as <profile> release)
```

## Key modules
- `rebar3_nova.erl` — plugin registration, rebar3 version check
- `rebar3_nova_prv.erl` — base provider (help)
- `rebar3_nova_serve.erl` — dev server with inotify file watching, hot reload via `code:load_binary/3`
- `rebar3_nova_routes.erl` — compiled route listing, one line per route, sorted
- `rebar3_nova_gen_controller.erl` — controller scaffolding
- `rebar3_nova_gen_resource.erl` — full resource scaffolding (controller + schema + routes)
- `rebar3_nova_gen_test.erl` — CT test suite generation
- `rebar3_nova_gen_auth.erl` - email/password auth scaffolding (9 files)
- `rebar3_nova_openapi.erl` - OpenAPI 3.0.3 (or 3.1.0 with --openapi 3.1) spec (outputs to priv/assets/ unless --output); --compare diffs a schema file against a type
- `rebar3_nova_schema.erl` - spectra-derived schemas for `json_type` routes, 2020-12 to OpenAPI 3.0 conversion, schema diff
- `rebar3_nova_middleware.erl` — middleware/plugin chain display
- `rebar3_nova_config.erl` — Nova config display
- `rebar3_nova_audit.erl` — route security audit
- `rebar3_nova_doctor.erl` — project health checks across toolchain, config, routes, deps, security hygiene, build
- `rebar3_nova_release.erl` — release builder (wraps rebar3 release)
- `rebar3_nova_utils.erl` - shared helpers (app name/dir, file writing, `compile_routes/2` with the project's nova, `router_module/1`)
- `rebar3_nova_dispatch.erl` - reads a compiled dispatch table; `handler/1` classifies a route's handler

## Templates
- `priv/templates/nova/` — Erlang project scaffold
- `priv/templates/nova_fullstack/` - Nova + Arizona + Kura scaffold
- `priv/templates/nova_lfe/` — LFE project scaffold
- `priv/templates/nova_plugin.template` — plugin module
- `priv/templates/nova_websocket.template` — WebSocket module

## Architecture
Uses rebar3 provider pattern. Each command is a separate provider module in the `nova` namespace. All depend on `{default, compile}` except `release`, which runs `rebar3 as <profile> release` without compiling the default profile first: a default compile leaves `_build/default` on the code path, and ErlyDTL then skips templates it can already load, so they miss the release.

## Git workflow
Default branch is `master`. NEVER push directly — always create a PR.
