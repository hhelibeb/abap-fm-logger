[中文](./README.zh-CN.md) | **English**

# abap-fm-logger

![ABAP 7.40+](https://img.shields.io/badge/ABAP-7.40%2B-blue)
![abapGit](https://img.shields.io/badge/install-abapGit-orange)
[![License](https://img.shields.io/badge/License-Apache_2.0-green.svg)](./LICENSE)

A lightweight logger for ABAP Function Modules (RFC) — manage and troubleshoot FMs like IDocs (`WE10` / `WE19`).

Running in production SAP systems for several years across multiple enterprises, including Fortune Global 500 companies.

## Features

- **Unified Storage**: Persists FM logs in a single transparent table (`ZAFL_LOG`) with parameters serialized as JSON, along with execution time, user, and timestamp.
- **IDoc-like Search (`WE10`)**: Filter logs by FM name, up to 3 custom business keys, status, message, execution time, or JSON payload (substring & regex).
- **IDoc-like Reprocessing (`WE19`)**: Replay logged calls by GUID in batch, with built-in `S_DEVELOP` authority checks and a confirmation prompt in productive clients.
- **Automated Log Retention**: Clean up historical logs by FM, retention days, and status via scheduled background jobs.

## Prerequisites & Installation

- **ABAP Version**: 7.40 or higher
- **Dependency**: `/UI2/CL_JSON` (standard on modern SAP NetWeaver / S/4HANA systems)
- **Installation**: Pull this repository into your SAP system using [abapGit](https://abapgit.org/).

## Quick Start

1. Include `ZAFL_MACROS` in the top include of your Function Group:

```abap
FUNCTION-POOL zzxxxx.
INCLUDE zafl_macros.
```

2. Call the macros inside your Function Module:

```abap
FUNCTION z_fm.

  " Initialize logger (must be placed at the top of the FM)
  /afl/log_init.

  " Optional: save up to 3 custom fields for search
  /afl/set_custom_fields '2020' '1001' '2000000001'.

  " Optional: save a status code and message text for search
  /afl/set_status 'S' 'Processed successfully'.

  " Save log (must be called before every exit point of the FM)
  /afl/save.

ENDFUNCTION.
```

> [!TIP]
> If your business logic has multiple exit points and you want to avoid calling `/afl/save` at each one, move the core logic into an internal FM (e.g. `Z_FM_INT`) and keep the logged FM as a single-exit wrapper — a single `/afl/save` at the end will suffice.

3. Maintain `ZAFL_CONFIG` via `SM30` to enable logging for your FM (`ENABLED = X`) and choose which parameter directions to capture (`IMPORT`, `EXPORT`, `TABLE_IN`, `TABLE_OUT`, `CHANGE`).

For full configuration options, custom column labels, macro constraints, and cleaner rules, see the **[Configuration & Usage Guide](./docs/configuration.md)**.

## Log Viewer (`ZAFL_VIEWER`)

Run report `ZAFL_VIEWER` to search logs, inspect formatted JSON payloads (hotspot click), jump to `SE37`, and reprocess selected records.

![log report](https://github.com/hhelibeb/helloworld/blob/master/log%20report.png)

## Log Cleaner (`ZAFL_HISTORY_CLEANER`)

Configure retention rules per FM in table `ZAFL_CLEANER` (via `SM30`), then schedule report `ZAFL_HISTORY_CLEANER` as a background job (uncheck **Only Check** for actual deletion). See the [Configuration & Usage Guide](./docs/configuration.md#4-history-log-cleaner) for details.

## Upgrade Reminder

> [!WARNING]
> If you are upgrading from a previous version, check whether your local `ZAFL_LOG` table differs from the latest definition. Differences may come from local modifications or from new/widened fields introduced in newer versions. Please review changes manually before activating to avoid data issues.

## License

Licensed under the [Apache License 2.0](./LICENSE).
