# rebar3_nova

[![Hex.pm](https://img.shields.io/hexpm/v/rebar3_nova.svg)](https://hex.pm/packages/rebar3_nova)

rebar3 plugin for the [Nova](https://github.com/novaframework/nova) web framework. It creates Nova projects, runs them with code reloading, generates controllers, resources and test suites, and inspects routes, plugins, configuration and route security.

## Install

Add the plugin to your global rebar3 config, `~/.config/rebar3/rebar.config`:

```erlang
{plugins, [{rebar3_nova, "~> 0.14"}]}.
```

Or run the installer, which adds the same line and leaves the rest of the file as it is:

```bash
bash -c "$(curl -fsSL https://raw.githubusercontent.com/novaframework/rebar3_nova/v0.14.0/install.sh)"
```

The installer and the `install.escript` it runs come from a release tag (`REBAR3_NOVA_REF` picks another). If rebar3 is missing, it offers to install rebar3 3.27.0 and runs it only when its sha256 matches the one GitHub publishes.

## Quick start

```bash
rebar3 new nova my_app
cd my_app
rebar3 nova serve
```

The application answers on [localhost:8080](http://localhost:8080). `rebar3 nova serve` recompiles and reloads changed files; on Linux and the BSDs it needs `inotifywait` from inotify-tools.

## Project templates

```bash
rebar3 new nova my_app                          # Nova with ErlyDTL views
rebar3 new nova_fullstack my_app                # Nova, Arizona live views, Kura and PostgreSQL
rebar3 nova new my_app --kura --arizona --docker
```

`rebar3 nova new` takes `--kura`, `--pgo`, `--arizona`, `--otel`, `--lfe`, `--ci` and `--docker`. [Generated projects](docs/projects.md) describes each flag, migrations, releases, the release cookie and TLS to PostgreSQL.

## Commands

| Command | Does |
|---------|------|
| `rebar3 nova serve` | Runs the application and reloads changed code and routes |
| `rebar3 nova routes` | Lists the compiled routes |
| `rebar3 nova gen_controller --name users` | Generates a controller with list, show, create, update and delete |
| `rebar3 nova gen_resource --name products` | Generates a controller, a JSON schema and route groups to paste |
| `rebar3 nova gen_test --name users` | Generates a Common Test suite for a controller's routes |
| `rebar3 nova gen_auth` | Generates email and password authentication on Kura |
| `rebar3 nova openapi` | Writes an OpenAPI 3.0.3 or 3.1.0 spec from the routes, JSON schemas and `json_type` routes |
| `rebar3 nova middleware` | Shows the global and per-group plugin chains |
| `rebar3 nova config` | Shows the Nova settings and their defaults |
| `rebar3 nova audit` | Reports routes that change data without a security function |
| `rebar3 nova doctor` | Checks toolchain, configuration, routes, dependencies and build |
| `rebar3 nova release` | Builds a release with `rebar3 as <profile> release` |

`rebar3 new nova_websocket chat` writes a WebSocket controller, `src/controllers/chat_ws_controller.erl`.

[Commands](docs/commands.md) has the options and sample output of each.

The commands that read routes (`routes`, `audit`, `openapi`, `doctor`, `gen_test`) compile them with the project's own Nova, which must be 0.18 or later.

## Unreleased changes

To use `master` instead of the Hex release:

```erlang
{plugins, [
    {rebar3_nova, {git, "https://github.com/novaframework/rebar3_nova.git", {branch, "master"}}}
]}.
```

## Build

```bash
rebar3 compile
```

## License

[Apache 2.0](LICENSE)
