# book_plot 项目速查（2026-10-25 实测）

> 配套 SKILL.md：`book-plot-field-book`（项目全貌 + 只读规矩）
> 本文件只放**会话级细节**：实测数字、坑位复现步骤、三项目 CLI 对比。

## 一、实测数据（2026-10-25）

| 项 | 值 |
|---|---|
| 路径 | `/Users/m4/GitHub/book_plot`（老文档写的 `~/Documents/GitHub/book_plot` **已失效**）|
| 主库 | `data/field_book.sqlite` 665 MB / **35 表**（老 skill 写 36 —— `sqlite_sequence` 是系统表）|
| 副库 | `data/other_trials.sqlite` 6.3 MB |
| 代码 | `shared/` 36 个 .R（`designplot/` 6 个 + `analysis/` 16 个 + 模块 8 个 + 工具 4 个）|
| 试验 | 31 个（30 已种 + 1 未种：`G-3.1-转基因-群体F1-宿州-20260426`）|
| 三大记录表 | population 5119 / yield_test 9531 / line_selection 947 |
| 排布三表 | `plan_slots` 1,772,824 / `plant_assignments` 320,639 / `plan_runs` 359 |
| 地块模型 | `field_models` 5 行 |
| pm2 | 进程名 `book-plot`，online 42h+，端口 3681，host 0.0.0.0 |

## 二、只读打开库：三种方式实测

```python
import sqlite3
DB = "/Users/m4/GitHub/book_plot/data/field_book.sqlite"
```

| 打开方式 | 结果 |
|---------|------|
| `mode=ro` | ❌ `unable to open database file`（无 `-shm` 旁路文件时打不开）|
| `immutable=1` | ✅ OK，`journal_mode` 显示 delete |
| 普通可写 | ✅ OK，`journal_mode` 显示 wal |

**用 `immutable=1` 前先 `ls data/field_book.sqlite-wal`** —— 它会假装这不是 WAL、看不见 `-wal`，
有未 checkpoint 的写入时会**静默读到旧数据**。2026-10-25 检查时无 `-wal`/`-shm`，数据完整。

## 三、坑位 2 实证：`has_planted` 全是 0

```
designplot_experiments.has_planted = 0  → 31 行（全部）
experiments 表根本沒有 has_planted 列（只有 5 个字段）
experiment_plant_runs 行数 = 30        ← 真实种植事实的权威表
```

**"接生产库的第一件事是抽查字段非空率，不是照列名猜语义"** —— 这条要推广到所有库。

## 四、方向 bug 实证（`design_from_left`）

### 4.1 shiny 传回的是 logical

复现 `app_ui.R:53` 的写法：
```r
choices = list("从左" = TRUE, "从右" = FALSE)
```
`testServer` 实测：
```
选「从左」-> raw 值=TRUE  | class=logical | identical(.,'TRUE')=FALSE | isTRUE()=TRUE
选「从右」-> raw 值=FALSE | class=logical | identical(.,'TRUE')=FALSE | isTRUE()=FALSE
```

### 4.2 排布后果

`designPlot()` 默认参数，`design_from_left=TRUE` vs `FALSE`：
- TRUE：第 5 列是水沟（-77）
- FALSE：第 2 列是纵向观察道（-111）
- 传 `identical(TRUE,"TRUE")` 的结果 **== FALSE 情形**（`identical(bug, fR)` 为 TRUE）

### 4.3 5 处位置

`shared/designplot/app_server.R` 行号：**205 / 750 / 810 / 983 / 1802**

### 4.4 为什么一直没被发现

`app_server.R:983` 那个 reactive 有 `field_models.plan_left` 兜底，
而 5 个地块模型的 `plan_left` 全存着 `1` → 正常路径被兜底掩盖，
只有"手工改方向 + 无地块模型"才暴露。

### 4.5 git 溯源

```
$ git log -S 'isTRUE(input$design_from_left)' --all
（无输出 —— 修复从未进入 git 历史）
```
→ 当年改了但没提交。`identical(...)` 版本由 `e6ccde4`（2026-04-27）等引入。

### 4.6 离线自查（不启服务）

```r
setwd("/Users/m4/GitHub/book_plot")
source("shared/designplot/constants.R"); source("shared/designplot/core_design.R")
identical(designPlot(design_from_left=identical(TRUE,"TRUE")), designPlot(design_from_left=FALSE))
# 修好后应为 FALSE
```

## 五、地块特殊编码（`shared/designplot/constants.R`）

| 编码 | 含义 | 颜色 |
|---|---|---|
| -77 | 水沟 | lightseagreen |
| -111 | 纵向观察道 | darkorange |
| -11 | 横向观察道 | gray |
| -9 | 纵向保护行 | green |
| -99 | 横向保护行 | seagreen |
| -8 | 不能种植 | red |
| -6 | 分组补充保护行 | limegreen |
| -1 | 材料间隔 | silver |
| 0 | 可种植/未种 | yellow |

**矩阵最后 4 列是统计列**（`STAT_COL_COUNT=4`）：间隔 / 总长 / 排数 / 序号
→ 真实数据列数 = `ncol(field) - 4`。

`designPlot()` 默认值：`blocks=20, y=10, bridges=c(9,rep(6,10),rep(3,9)), ww=1, w=.2,
protected_columns=c(3), protected_blocks=c(1,3,4,6), water_columns=c(5), lane_columns=c(9),
p_a=c(56,65,6,8, 34,38,2,5), design_from_left=TRUE, subg=3`

`p_a` 格式：每 4 个数一组 = (起始m, 终止m, 起始行, 终止行)。

**观察道固定第 9 列**是硬约束；`normalizeMirroredColumns()` 在 `design_from_left=FALSE`
时把 protected/water/lane 列镜像 —— 这才是"从右规划"的正确实现路径。

## 六、book_plot **没有 CLI**（2026-10-25 确认）

| 入口 | 类型 |
|------|------|
| `./run.sh` | **仅启动 Shiny**，无子命令 |
| `app.R` | 纯 GUI |
| `test_*.R` ×4 | 测试脚本，路径硬编码 |
| `migrate_*.R` ×2 | 一次性迁移 |
| `参考脚本/` ×10 | 函数库，靠 `source()` |

无 `bin/`、无 `commandArgs()`、无 plumber/API、无 optparse/argparse。

**可脚本化的两条路**：
```r
# ① 排布引擎（纯函数，不启服务不连库）
setwd("/Users/m4/GitHub/book_plot")
source("shared/designplot/constants.R"); source("shared/designplot/core_design.R")
f <- designPlot(blocks=20, y=10, ...)

# ② 分析管线（source() 模块后调）
source("shared/analysis/analysis_column_map.R")  # ...等 14 个
run_analysis(df, module_type = "yield_test")   # shared/mod_analysis.R:24
```

## 七、三项目 CLI 现状对比（2026-10-25）

| 项目 | CLI 形态 | 成熟度 |
|------|---------|--------|
| **soy_cross_v2** | ✅ `./bin/soy <组> <子命令>` | **完整**：11 子命令、备份、事务、dry-run、错误中止；另有 `scripts/apply_cross_plan.R` 一键落库 |
| **Obsidian** | ⚠️ 66 个散装 `scripts/*.py`，**仅 2 个有 argparse** | **半成品**：无统一入口、无子命令、无统一错误处理；已腐化（`fix_pinyin` v1/v2/v3、`fix_parents` v2、`read_xlsx` ×2），29 个含硬编码日期/绝对路径 |
| **book_plot** | ❌ 完全没有 | **无**：只能 `source()` 函数 |

### Obsidian CLI 化的判断（用户问"能吗/有必要吗"）

**能**（66 个 .py 里 2 个已用 argparse，改造只是套壳），**但只值得做 3~4 个高频子命令**：

| 建议子命令 | 背后已有 | 价值来源 |
|---|---|---|
| `obs query --tables` / `obs schema <表>` | 无 | **最高** —— AI 每次查 `06sqlite/field_records.db` 都要手拼 SQL、先 `PRAGMA table_info` 猜列名（本次会话至少 8 次）|
| `obs link-check` | `scripts/check_obsidian_links.py`（0.2s 跑完，但**无退出码**，CI 化需加 `exit 1`）| 中 |
| `obs publish` | 无 | 中 —— CLAUDE.md 强制 pull→改→commit→push，近月 291 commit，双机同步（Win + macOS）下漏 push 是真实风险 |
| `obs search` / `obs new-note` | 无 | 低 |

**不建议做**：通用命令框架、插件系统、配置层 —— 那是把 66 个散装脚本的混乱再包装一层。

**一次性脚本不要动**（`analyze_*` 18 个、`fix_*` 12 个、`read_*` 8 个）：硬编码是它们的历史价值
（记录了当时怎么算的），CLI 化反而会破坏。

**更值的一件事**：`scripts/` 目录本身**没有索引**（只有一个 README.md）。
真正痛点可能不是"没有 CLI"而是"不知道哪个脚本能复用、哪个是一次性的"
→ 给 `scripts/` 建索引 + 把一次性脚本移到 `scripts/_archive/`，比造 CLI 更快解决问题。
