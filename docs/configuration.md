[中文](./configuration.zh-CN.md) | **English** | [← Back to README](../README.md)

# Configuration & Usage Guide

This guide covers all configuration tables, macro details, viewer features, and history cleanup rules for `abap-fm-logger`.

---

## 1. Logging Configuration (`ZAFL_CONFIG`)

Maintain table `ZAFL_CONFIG` via transaction `SM30`. Each row controls logging behavior for a single Function Module.

### Basic Settings

| Field | Description |
| :--- | :--- |
| `FNAME` | Name of the Function Module (key). |
| `ENABLED` | Master switch. Logging only takes effect when checked (`X`). |
| `IMPORT` | Capture `IMPORTING` parameters at FM entry. |
| `EXPORT` | Capture `EXPORTING` parameters at `/afl/save`. |
| `TABLE_IN` | Capture `TABLES` parameters at FM entry. |
| `TABLE_OUT` | Capture `TABLES` parameters at `/afl/save`. |
| `CHANGE` | Capture `CHANGING` parameters both at FM entry (`CHANGE_IN`) and at `/afl/save` (`CHANGE_OUT`). |

### Additional Settings

| Field | Description |
| :--- | :--- |
| `NO_COMMIT` | When checked, skips the `COMMIT WORK` statement inside `/afl/save`. Useful when the FM runs inside an external LUW / BAPI transaction where an early commit must be avoided. |
| `NO_AUTH_CHECK` | When checked, bypasses the `S_DEVELOP` authority check during reprocessing in `ZAFL_VIEWER` / `ZCL_AFL_UTILITIES=>RE_PROCESS`. |

### Custom Column Labels

| Field | Description |
| :--- | :--- |
| `CUST_NAME1` | Display column header for `CUST_FIELD1` in `ZAFL_VIEWER`. |
| `CUST_NAME2` | Display column header for `CUST_FIELD2` in `ZAFL_VIEWER`. |
| `CUST_NAME3` | Display column header for `CUST_FIELD3` in `ZAFL_VIEWER`. |

> [!NOTE]
> Custom column headers take effect in `ZAFL_VIEWER` when all returned log rows belong to the same Function Module; otherwise default headers (`CUST_FIELD1`–`CUST_FIELD3`) are shown.

---

## 2. Macro Reference (`ZAFL_MACROS`)

| Macro | Required | Description |
| :--- | :---: | :--- |
| `/afl/log_init.` | Yes | Initializes the logger, detects the current FM name via `SYSTEM_CALLSTACK`, loads `ZAFL_CONFIG`, records start timestamp, and captures input parameters (`IMPORT`, `CHANGE_IN`, `TABLE_IN`). |
| `/afl/set_custom_fields f1 f2 f3.` | No | Sets up to 3 searchable business key fields (`CUST_FIELD1`–`CUST_FIELD3`). |
| `/afl/set_status status message.` | No | Sets the status code (`STATUS`) and message text (`MESSAGE`). |
| `/afl/save.` | Yes | Captures output parameters (`EXPORT`, `CHANGE_OUT`, `TABLE_OUT`), calculates `TIME_COST`, writes to `ZAFL_LOG`, and executes `COMMIT WORK` unless `NO_COMMIT` is checked. |

### Field Types & Length Limits (`ZAFL_LOG`)

| Field | Data Element / Type | Length | Notes |
| :--- | :--- | :---: | :--- |
| `CUST_FIELD1` | `ZAFL_CUST_FIELD1` (`TEXT15`) | 15 | Case-sensitive |
| `CUST_FIELD2` | `ZAFL_CUST_FIELD1` (`TEXT15`) | 15 | Case-sensitive |
| `CUST_FIELD3` | `ZAFL_CUST_FIELD3` (`TEXT40`) | 40 | Case-sensitive |
| `STATUS` | `ZAFL_CUST_STATUS` (`CHAR2`) | 2 | e.g. `'S'`, `'E'`, `'W'` |
| `MESSAGE` | `BAPI_MSG` | 220 | Free-text status message |

### Usage Notes & Limitations

- **Call placement**: `/afl/log_init` reads the top frame of `SYSTEM_CALLSTACK` (`callstack[ 1 ]-blockname`) to identify the FM name. It must be placed directly inside `FUNCTION ... ENDFUNCTION`, not wrapped inside a helper `FORM` or class method.
- **Reference parameters**: Object references (`OREF`) and initial/unbound data references (`DREF`) are automatically skipped to avoid serialization dumps. Bound data references are dereferenced and serialized.
- **Multiple exit points**: If your FM has multiple `RETURN` / `EXIT` / `RAISE` branches, sink the core logic into an internal FM and wrap it with a single-exit logged FM so `/afl/save` is always reached.

---

## 3. Log Viewer & Reprocessing (`ZAFL_VIEWER`)

### Search & Filtering

- **Standard filters**: Function Module, GUID, Custom Fields 1–3, Execution Time (`TIME_COST`), Status, Message (case-sensitive), and Date/Time range (automatically converted using the user's local time zone `sy-zonlo`).
- **Payload search**: Searches across all 6 JSON payload fields (`IMPORT`, `EXPORT`, `TABLE_IN`, `TABLE_OUT`, `CHANGE_IN`, `CHANGE_OUT`). Supports plain substring matching by default or **Regular Expressions** when the regex checkbox is selected.
- **Hit limit & deduplication**: Defaults to 1,000 rows (can be set to unlimited). Checking **Only last record by key** keeps only the latest log entry for each distinct `(FNAME, CUST_FIELD1, CUST_FIELD2, CUST_FIELD3)` combination.

### Interactive ALV Features

- Click a **Function Module** cell to jump directly to `SE37`.
- Click any **JSON payload** cell (`Import Data`, `Export Data`, `Changing In/Out`, `Tables In/Out`) to open a formatted JSON preview (`cl_demo_output=>display_json`).
- Supports saving custom ALV layouts and refreshing results in place.

### Reprocessing & Safeguards

1. Select one or more rows in the ALV and click **Process Selected Item**.
2. **Productive client guard**: If the current client is flagged as Productive (`T000-CCCATEGORY = 'P'`), a confirmation dialog is shown before execution.
3. **Authority check**: Before replaying, `ZCL_AFL_UTILITIES=>FM_AUTHORITY_CHECK` checks authorization object `S_DEVELOP` (`OBJTYPE = 'FUGR'`, `OBJNAME = <function group>`, `ACTVT = '16'`), unless `NO_AUTH_CHECK` is enabled in `ZAFL_CONFIG` for that FM.
4. **Execution**: `ZCL_AFL_UTILITIES=>RE_PROCESS` restores `IMPORT`, `CHANGE_IN`, and `TABLE_IN` parameters from JSON (with type-aware conversion for `DATS`, `TIMS`, `RAW`, and `XSTRING`) and invokes the target FM dynamically. If logging is enabled for that FM, the reprocessed run will generate a new log record.

---

## 4. History Log Cleaner

### Cleaner Rules (`ZAFL_CLEANER`)

Maintain cleanup rules per Function Module in table `ZAFL_CLEANER` via `SM30`:

| Field | Description |
| :--- | :--- |
| `FNAME` | Name of the Function Module (key, validated against `TFDIR`). |
| `ENABLED` | Enable this cleanup rule (`X`). |
| `RETENTION_DAYS` | Number of days to retain logs. Records older than `now - RETENTION_DAYS` are eligible for deletion. |
| `SPECIAL_STATUS` | Optional status filter (e.g. `'S'`). When specified, only logs matching this status are deleted (allowing you to purge successful logs while retaining errors longer). Leave blank to clean all statuses. |

### Running `ZAFL_HISTORY_CLEANER`

| Parameter | Description |
| :--- | :--- |
| `Function Module` (`S_FM`) | Optional filter to restrict cleanup to specific FMs. Leave blank to process all enabled entries in `ZAFL_CLEANER`. |
| `Only Check` (`P_CHECK`) | Dry-run mode, **checked by default**. Counts matching records without deleting them. Uncheck when scheduling a background job for actual cleanup. |
