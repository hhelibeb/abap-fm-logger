[English](./README.md) | **中文**

# abap-fm-logger

![ABAP 7.40+](https://img.shields.io/badge/ABAP-7.40%2B-blue)
![abapGit](https://img.shields.io/badge/install-abapGit-orange)
[![License](https://img.shields.io/badge/License-Apache_2.0-green.svg)](./LICENSE)

轻量级 ABAP 函数模块（RFC）日志记录工具——像处理 IDoc（`WE10` / `WE19`）一样管理和排查函数模块。

已在多家企业（包括世界 500 强）的内部 SAP 生产系统中稳定运行数年。

## 核心特性

- **统一日志存储**：所有函数模块日志统一保存在透明表 `ZAFL_LOG` 中，参数以 JSON 格式存储，并自动记录执行耗时、用户与时间戳。
- **类 WE10 检索体验**：支持按函数名、最多 3 个自定义业务字段、状态码、消息文本、运行时长以及 JSON Payload（支持普通包含与正则表达式）搜索。
- **类 WE19 批量重处理**：通过日志 GUID 批量重放调用记录，内置 `S_DEVELOP` 权限检查与生产 Client 二次确认机制。
- **自动化历史清理**：支持按函数模块配置保留天数与状态条件，配合后台作业定期清理历史日志。

## 环境要求与安装

- **ABAP 版本**：7.40 及以上
- **系统依赖**：`/UI2/CL_JSON`（现代 SAP NetWeaver / S/4HANA 系统通常已内置）
- **安装方式**：使用 [abapGit](https://abapgit.org/) 拉取本仓库至 SAP 系统。

## 快速上手

1. 在函数组的 TOP Include 中引入 `ZAFL_MACROS`：

```abap
FUNCTION-POOL zzxxxx.
INCLUDE zafl_macros.
```

2. 在函数模块中按需调用宏：

```abap
FUNCTION z_fm.

  " 初始化日志器（应始终放在函数开头）
  /afl/log_init.

  " 可选：最多指定 3 个自定义业务字段用于搜索
  /afl/set_custom_fields '2020' '1001' '2000000001'.

  " 可选：保存状态码和消息文本用于搜索
  /afl/set_status 'S' '处理成功'.

  " 保存日志（应在函数每个退出点前调用）
  /afl/save.

ENDFUNCTION.
```

> [!TIP]
> 当真实逻辑存在多个退出点、不想在每个出口都写一遍 `/afl/save` 时，可将业务逻辑下沉到内部函数模块（如 `Z_FM_INT`），让带日志记录的函数模块仅作为单一出口的壳调用它——末尾调用一次 `/afl/save` 即可。

3. 通过 `SM30` 维护表 `ZAFL_CONFIG`，为目标函数勾选 `ENABLED` 及需要记录的参数类型（`IMPORT`、`EXPORT`、`TABLE_IN`、`TABLE_OUT`、`CHANGE`）。

完整的配置项说明、自定义列标题、宏使用约束及清理规则，请参阅 **[完整配置与使用文档](./docs/configuration.zh-CN.md)**。

## 日志查看与重处理（`ZAFL_VIEWER`）

运行报表 `ZAFL_VIEWER` 即可检索日志、点击预览格式化 JSON、跳转至 `SE37` 以及批量重处理选中记录。

![log report](https://github.com/hhelibeb/helloworld/blob/master/log%20report.png)

## 历史日志清理（`ZAFL_HISTORY_CLEANER`）

在表 `ZAFL_CLEANER` 中（通过 `SM30`）按函数模块配置保留天数与清理条件，再将报表 `ZAFL_HISTORY_CLEANER` 调度为后台作业（正式清理时取消勾选 **测试模式**）。详见 [配置与使用文档](./docs/configuration.zh-CN.md#4-历史日志清理)。

## 升级提醒

> [!WARNING]
> 如果您已安装过旧版本，在升级到新版本时，请注意检查本地表 `ZAFL_LOG` 是否与最新版本存在差异。差异可能来自本地手动修改，或新版本扩展了字段 / 加宽了现有字段长度。建议激活前手动确认变更内容，以免造成数据问题。

## 开源协议

基于 [Apache License 2.0](./LICENSE) 开源。
