# Generated projects

What `rebar3 new nova`, `rebar3 new nova_fullstack` and `rebar3 nova new` put in a project, and how to run it in production.

## Flags of `rebar3 nova new`

| Flag | Adds |
|------|------|
| `--kura` | `kura` + `kura_postgres`, a repo module, the `{kura, compile}` migration hook, a `{kura, [{repos, ...}]}` config and a `docker-compose.yml` with PostgreSQL. Migrations are a release step, not run at boot (below). |
| `--pgo` | `pgo` with a `{pgo, [{pools, ...}]}` config (not together with `--kura`) |
| `--arizona` | `arizona_nova`, a live page at `/` with a layout, and the `arizona_nova` routes and middleware chain in the configs. Arizona needs OTP 29. |
| `--otel` | `opentelemetry_nova` 0.5 with the OpenTelemetry SDK, metrics SDK and OTLP exporter, `otel_nova_stream_h` first in `stream_handlers`, `otel_nova_plugin` as the first `pre_request` plugin and `opentelemetry_nova:setup()` at start. Dev prints spans to stdout. Prod sends spans and HTTP server metrics over OTLP (below). |
| `--lfe` | LFE sources instead of Erlang |
| `--ci` | A GitHub Actions workflow |
| `--docker` | A multi-stage `Dockerfile` (OTP 29 builder, Debian trixie runtime) |

## Toolchain

Generated projects target OTP 29 and rebar3 3.27 (`.tool-versions`), depend on `{nova, "~> 0.18"}` and list `{rebar3_nova, "~> 0.13"}` as a project plugin.

## Migrations

With `--kura`, and in `nova_fullstack`, the application does not migrate when it starts, so nodes that boot together do not race. Run the migrations once per deploy on the running node, `bin/my_app eval 'kura_migrator:migrate(my_app_repo).'`, or call `kura_migrator:migrate(my_app_repo)` in `rebar3 shell` during development; the generated repo module says the same.

## Releases and distribution

Releases keep distribution private by default: the node is named `my_app@localhost` and distribution is bound to `127.0.0.1`. A development release (`rebar3 release`) uses `config/dev_vm.args.src`, which takes the cookie from `~/.erlang.cookie`. A prod release (`rebar3 as prod release`, and the `--docker` image) uses `config/vm.args.src`, which takes it from the `RELEASE_COOKIE` environment variable, and requires it: a `pre_start` hook in the prod profile (`rel/hooks/require_cookie`, wired through `extended_start_script_hooks`) makes `bin/my_app start`, `daemon`, `foreground` and `console` exit with an error when it is unset or empty. Set it to the same secret on every node, e.g. `export RELEASE_COOKIE="$(openssl rand -hex 32)"` once, stored in your secret manager; `ping`, `stop`, `remote_console` and `rpc` read it too. For a cluster, also switch to `-name my_app@<host>` and drop the `inet_dist_use_interface` line. Keep `-setcookie ${RELEASE_COOKIE}` the last line of the file: an empty value there ends the arguments instead of taking the next one as the cookie. epmd, the port mapper, still listens on all interfaces (`0.0.0.0:4369`); set `ERL_EPMD_ADDRESS=127.0.0.1` in the environment before the first node on the host starts it to keep it on loopback too. The `--docker` image sets it.

## Database TLS and Docker

`config/prod_sys.config.src` reads `secret_key_base` from the `SECRET_KEY_BASE` environment variable. A Nova later than 0.18 signs session ids and CSRF tokens with it and does not start a prod release while the variable is unset; Nova 0.18 and earlier do not read the setting. Make a secret once with `openssl rand -base64 48`, or `base64:encode(crypto:strong_rand_bytes(48)).` in an Erlang shell, keep it in your secret manager and give every node the same one. The development config sets none.

With `--kura` or `--pgo`, the prod config connects to PostgreSQL over TLS, verifying the server certificate against the OS trust store (for `--pgo`, `/etc/ssl/certs/ca-certificates.crt` and a `DATABASE_HOST` that is a host name); set `DATABASE_SSL=false` (`DB_SSL` in `nova_fullstack`) only for a database on the same host or a private network. The `--docker` image runs as an unprivileged `app` user that can write only `log` and the configs rendered into `releases/<vsn>` (the release itself stays owned by root), needs `RELEASE_COOKIE` at run time, and `SECRET_KEY_BASE` with a Nova later than 0.18 (`docker run -e RELEASE_COOKIE="$(openssl rand -hex 32)" -e SECRET_KEY_BASE="$(openssl rand -base64 48)" -p 8080:8080 <image>`), its base images are pinned by digest, and a `.dockerignore` keeps `_build`, `.git` and `.env` out of the build context. The development `docker-compose.yml` publishes PostgreSQL on `127.0.0.1` only.

With `--otel`, the prod config sends spans and, every 10 seconds, the HTTP server metrics over OTLP/HTTP to `OTEL_EXPORTER_OTLP_ENDPOINT` (default `http://localhost:4318`, paths `/v1/traces` and `/v1/metrics`). For a collector that is not on the same host or private network, use an `https://` endpoint and pass its credentials in `OTEL_EXPORTER_OTLP_HEADERS` (e.g. `authorization=Bearer <token>`). It also sets `trust_incoming_context` to `false`, so a client's `traceparent` and `baggage` headers are ignored; set it to `true` only behind a gateway that strips or sets those headers itself.
