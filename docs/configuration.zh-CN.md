[English](./configuration.md) | **中文** | [← 返回 README](../README.zh-CN.md)

# 完整配置与使用文档

本文档详细介绍 `abap-fm-logger` 的所有配置表、宏使用说明、日志查看器功能及历史日志清理规则。

---

## 1. 日志配置（`ZAFL_CONFIG`）

通过事务码 `SM30` 维护表 `ZAFL_CONFIG`，每条记录控制一个函数模块的日志行为。

### 基本设置

| 字段 | 说明 |
| :--- | :--- |
| `FNAME` | 函数模块名称（主键）。 |
| `ENABLED` | 总开关，勾选（`X`）后才启用该函数的日志记录。 |
| `IMPORT` | 在函数入口处记录 `IMPORTING` 参数。 |
| `EXPORT` | 在 `/afl/save` 时记录 `EXPORTING` 参数。 |
| `TABLE_IN` | 在函数入口处记录 `TABLES` 参数。 |
| `TABLE_OUT` | 在 `/afl/save` 时记录 `TABLES` 参数。 |
| `CHANGE` | 在函数入口（`CHANGE_IN`）和 `/afl/save`（`CHANGE_OUT`）均记录 `CHANGING` 参数。 |

### 附加设置

| 字段 | 说明 |
| :--- | :--- |
| `NO_COMMIT` | 勾选后跳过 `/afl/save` 中的 `COMMIT WORK` 语句。适用于函数运行在外部 LUW / BAPI 事务中、不能提前提交的场景。 |
| `NO_AUTH_CHECK` | 勾选后，在 `ZAFL_VIEWER` 或 `ZCL_AFL_UTILITIES=>RE_PROCESS` 中重处理该函数时跳过 `S_DEVELOP` 权限检查。 |

### 自定义列标题

| 字段 | 说明 |
| :--- | :--- |
| `CUST_NAME1` | `ZAFL_VIEWER` 中 `CUST_FIELD1` 列的显示标题。 |
| `CUST_NAME2` | `ZAFL_VIEWER` 中 `CUST_FIELD2` 列的显示标题。 |
| `CUST_NAME3` | `ZAFL_VIEWER` 中 `CUST_FIELD3` 列的显示标题。 |

> [!NOTE]
> 当 `ZAFL_VIEWER` 查询结果仅包含同一个函数模块时，会自动应用上述自定义列标题；包含多个函数模块时，仍显示默认标题（`CUST_FIELD1`–`CUST_FIELD3`）。

---

## 2. 宏参考（`ZAFL_MACROS`）

| 宏 | 是否必需 | 说明 |
| :--- | :---: | :--- |
| `/afl/log_init.` | 是 | 初始化日志器：通过 `SYSTEM_CALLSTACK` 自动识别当前函数名、读取 `ZAFL_CONFIG`、记录开始时间戳并采集输入参数（`IMPORT`、`CHANGE_IN`、`TABLE_IN`）。 |
| `/afl/set_custom_fields f1 f2 f3.` | 否 | 设置最多 3 个自定义业务键字段（`CUST_FIELD1`–`CUST_FIELD3`），便于按单据号等业务字段检索。 |
| `/afl/set_status status message.` | 否 | 设置状态码（`STATUS`）与消息文本（`MESSAGE`）。 |
| `/afl/save.` | 是 | 采集输出参数（`EXPORT`、`CHANGE_OUT`、`TABLE_OUT`）、计算耗时 `TIME_COST`、写入 `ZAFL_LOG`，并在未勾选 `NO_COMMIT` 时执行 `COMMIT WORK`。 |

### 字段类型与长度限制（`ZAFL_LOG`）

| 字段 | 数据元素 / 类型 | 长度 | 说明 |
| :--- | :--- | :---: | :--- |
| `CUST_FIELD1` | `ZAFL_CUST_FIELD1`（`TEXT15`） | 15 | 区分大小写 |
| `CUST_FIELD2` | `ZAFL_CUST_FIELD1`（`TEXT15`） | 15 | 区分大小写 |
| `CUST_FIELD3` | `ZAFL_CUST_FIELD3`（`TEXT40`） | 40 | 区分大小写 |
| `STATUS` | `ZAFL_CUST_STATUS`（`CHAR2`） | 2 | 如 `'S'`、`'E'`、`'W'` |
| `MESSAGE` | `BAPI_MSG` | 220 | 消息文本 |

### 使用约束与注意事项

- **调用位置**：`/afl/log_init` 通过 `SYSTEM_CALLSTACK` 顶层栈帧（`callstack[ 1 ]-blockname`）识别函数名，因此必须直接写在 `FUNCTION ... ENDFUNCTION` 顶层，不可封装到子例程（`FORM`）或类方法中调用。
- **引用类型参数**：对象引用（`OREF`）和未绑定的空数据引用（`DREF`）会自动跳过，避免序列化 Dump；已绑定的数据引用会自动解引用后序列化。
- **多出口处理**：若函数模块包含多个 `RETURN` / `EXIT` / `RAISE` 分支，建议将业务逻辑下沉到内部函数模块，外层带日志的函数作为单出口包装，确保末尾只写一次 `/afl/save` 即可覆盖所有路径。

---

## 3. 日志查看与重处理（`ZAFL_VIEWER`）

### 检索与筛选能力

- **常规筛选**：支持按函数模块、GUID、自定义字段 1–3、运行时长（`TIME_COST`）、状态码、消息（区分大小写）以及日期/时间区间筛选（按当前用户时区 `sy-zonlo` 自动换算）。
- **Payload 搜索**：跨全部 6 个 JSON 字段（`IMPORT`、`EXPORT`、`TABLE_IN`、`TABLE_OUT`、`CHANGE_IN`、`CHANGE_OUT`）进行检索，默认按子串包含匹配，勾选正则选项后支持**正则表达式**匹配。
- **命中数与去重**：默认最多显示 1,000 条（可勾选“无限制”）。勾选 **相同 key 数据只显示最后一条** 后，按 `(FNAME, CUST_FIELD1, CUST_FIELD2, CUST_FIELD3)` 分组仅保留最新一条日志。

### ALV 交互能力

- 点击 **Function Module** 单元格直接跳转至 `SE37`。
- 点击任意 **JSON 数据** 单元格（`Import Data`、`Export Data`、`Changing In/Out`、`Tables In/Out`）弹出格式化 JSON 预览（`cl_demo_output=>display_json`）。
- 支持保存 ALV Layout 及界面内刷新数据。

### 批量重处理与安全保护

1. 在 ALV 中选中一条或多条记录，点击工具栏 **Process Selected Item** 执行重处理。
2. **生产 Client 保护**：如果当前 Client 类型为生产环境（`T000-CCCATEGORY = 'P'`），执行前会弹出二次确认框。
3. **权限检查**：执行前会通过 `ZCL_AFL_UTILITIES=>FM_AUTHORITY_CHECK` 校验权限对象 `S_DEVELOP`（`OBJTYPE = 'FUGR'`，`OBJNAME = <函数组>`，`ACTVT = '16'`）；若在 `ZAFL_CONFIG` 中为该函数勾选了 `NO_AUTH_CHECK`，则跳过此检查。
4. **重放机制**：`ZCL_AFL_UTILITIES=>RE_PROCESS` 从日志中还原 `IMPORT`、`CHANGE_IN`、`TABLE_IN` 参数（对 `DATS`、`TIMS`、`RAW`、`XSTRING` 自动走 `ZCL_AFL_JSON` 转换）并动态调用目标函数。若目标函数仍启用了日志，重处理执行也会产生新的日志记录。

---

## 4. 历史日志清理

### 清理规则表（`ZAFL_CLEANER`）

通过 `SM30` 维护表 `ZAFL_CLEANER`，按函数模块定义清理策略：

| 字段 | 说明 |
| :--- | :--- |
| `FNAME` | 函数模块名称（主键，关联检查表 `TFDIR`）。 |
| `ENABLED` | 是否启用该清理规则（`X`）。 |
| `RETENTION_DAYS` | 日志保留天数，早于当前时间减去保留天数的记录将被清理。 |
| `SPECIAL_STATUS` | 可选的状态过滤条件（如 `'S'`）。填写后仅清理该状态的过期日志（例如仅定期清理成功日志、长期保留错误日志）；留空则清理所有状态。 |

### 运行清理报表（`ZAFL_HISTORY_CLEANER`）

| 选择屏幕参数 | 说明 |
| :--- | :--- |
| `函数模块`（`S_FM`） | 可选，限定仅执行指定函数模块的清理规则；留空则处理 `ZAFL_CLEANER` 中所有已启用的规则。 |
| `测试模式`（`P_CHECK`） | **默认勾选**。测试模式下仅统计满足条件的记录数，不实际删除数据；配置后台作业正式清理时需取消勾选。 |
