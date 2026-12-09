---
name: book-plot-field-book
description: book_plot（田间记录本生成器，~/GitHub/book_plot）——Shiny 应用 + SQLite 权威库 data/field_book.sqlite + designPlot 排布引擎。当问题涉及该项目的试验清单、田间记录、排布图、地块模型、字段记录表统计时使用。只读为主。**库大小与表数会变，要数字现查（见下方与 CONTEXT.md 的「数据纪律」）**。
---

# book_plot（田间记录本生成器）

项目路径：**`/Users/m4/GitHub/book_plot`**（注意：老文档写的 `~/Documents/GitHub/book_plot` 已失效）
pm2 进程名：`book-plot`，已 online 42h+；重启 `pm2 restart book-plot`

## 一、项目形态

**知识 + 数据 + 代码**，三部分：

| 组成 | 位置 | 规模（2026-10-25 实测） |
|---|---|---|
| 数据（权威） | `data/field_book.sqlite` | ~424 MB / **43 表**（含 8 张 `.plant`/`.sow`）|
| 数据 | `data/other_trials.sqlite` | 6.3 MB（外来试验导入） |
| 代码 | `shared/`（36 个 .R） | 核心在 `shared/designplot/` |
| 入口 | `app.R` + `run.sh` | Shiny 应用 |

### ⭐ 动手前先看仓库里的现成 skill（用户明确要求）

```bash
ls ~/GitHub/book_plot/.dsh/skills/
```

仓库里已有（都已通过 `skills.external_dirs` 挂进 Hermes，可直接 `skill_view`）：
`field-survey-cli`（田间调查/田间备注落库）、`book-plot-field-book`（本 skill）、
`book-plot-plan-storage-slimming`（排布/存储）、`trial-report-writer`（试验报告）、`book-plot`（项目速查）。

⇒ **先查现成 skill，再决定要不要自己写。** 手搭临时方案（手搓 CSV / 直写 SQL / 自写解析器）
会把 CLI 里已经封好的护栏（不插 `*_field_records` 行、回写只 UPDATE 且先预览）全部绕过。

## 二、读库的硬规矩

### ⚠️ 必须用 `immutable=1` 打开

```python
import sqlite3
con = sqlite3.connect("file:/Users/m4/GitHub/book_plot/data/field_book.sqlite?immutable=1", uri=True)
```

实测三种打开方式（2026-10-25）：
- `mode=ro` → **❌ unable to open database file**（无 `-shm` 旁路文件时打不开）
- `immutable=1` → ✅ OK，journal_mode 显示 delete
- 普通可写 → ✅ OK，journal_mode 显示 wal

⚠️ `immutable=1` 的代价：它让 SQLite 假装这不是 WAL，**看不见 `-wal`**。当前 `data/` 下**没有** `-wal`/`-shm`，所以数据是完整的；一旦有未 checkpoint 的写入，`immutable=1` 会**静默读到旧数据**。用之前先 `ls data/field_book.sqlite-wal` 确认。

### ⚠️ `immutable=1` 之后**不要在同一连接里跑 `PRAGMA table_info`**（实测，会把后续查询打成假报障）

`immutable=1` 连接一旦执行过 `PRAGMA table_info('某表')`，**同一连接里后续 `SELECT ... FROM 该表` 会报
`no such table: 该表`** —— 而该表明明在 `sqlite_master` 里、明明有行、`PRAGMA integrity_check` 报 ok。

**⇒ 这是读法造成的假报障，不是库损坏。** 实测对照（同一库同一张表）：

| 读法 | 结果 |
|---|---|
| `immutable=1`，直接 `SELECT COUNT(*)` | ✅ 正常行数 |
| `immutable=1`，**先** `PRAGMA table_info` **再** SELECT | ❌ **no such table** |
| `mode=ro`，直接 SELECT | ✅ 正常行数 |
| `mode=ro`，先 PRAGMA 再 SELECT | ✅ 正常行数 |

**⇒ 两条纪律**：
1. **要么直接查表，要么用 `mode=ro`；用了 `immutable=1` 就不要在同一连接跑 `PRAGMA table_info`。**
   要看表结构 ⇒ **另开一个连接**去跑 PRAGMA，别复用。
2. **看到 `no such table` 先怀疑读法，别宣布库坏了。** 复核手段（两条独立路径，得出同一结论才算结论）：
   ```bash
   sqlite3 -readonly <db> "PRAGMA integrity_check;"                       # 库是否完好
   sqlite3 -readonly <db> "SELECT COUNT(*) FROM <表>;"                    # 独立进程重查
   ```
   本次差点误判「库处于不一致状态、排布明细表不可用」——两条复核都过了才作罢。

**⇒ 逐表体检时**，每张表**单独开一个进程**查最稳（避免任何缓存串扰）：
```python
for t in tabs:
    # 独立连接，或直接用 sqlite3 CLI 逐表查
```

### ⚠️ `data/` 目录：我**不手搓**写，但有 sanctioned 写入口

活着的 SQLite 库 + 两台机器同步 = 库损坏经典方式。这里曾留下 `field_book.sync-conflict-*.sqlite-shm` 残留。

**禁止的是我手写 SQL 改库**（如 `sqlite3 ... UPDATE`、`INSERT INTO *_field_records`）。
用户正常使用时会写库（Shiny 常驻），且有两个合法入口可以代它写 —— 见 **坑 7·b**。
别拿「只读」当理由拒绝用户「记一下」「建个试验」的请求。

### 大表别 select *

`plan_slots` 177 万行、`plant_assignments` 32 万行。先 count，再分页/聚合。

### `users` 表有 `password` 列 —— 不要读、不要导出、不要出现在回答里。

## 三、数据地图（实测行数）

**`data/field_book.sqlite`（~43 表）**

三大田间记录表（与 Obsidian `06sqlite/field_records.db` 同源，行数完全一致）：

| 表 | 行数 | 用途 |
|---|---|---|
| `population_field_records` | ~5741 | 群体（F1–F7） |
| `yield_test_field_records` | ~10386 | 产比（初级产比/多点测试/联合鉴定） |
| `line_selection_field_records` | ~4138 | 株行分离选单 |

⚠️ **行数会变：Shiny 应用常驻运行、每天在写库。** 报数字前先 `stat -f %Sm` 看 mtime，
并现场 `count(*)`，别沿用 skill 里的旧快照（本表只是量级参考）。

⚠️ `line_selection_field_records` 里有 **513 行挂在 `株行TEST`** 这个测试试验名下 —— 别当成真试验。

排布/种植三张核心表：

| 表 | 行数 | 说明 |
|---|---|---|
| `plan_runs` | 359 | 每次排布的参数快照（含 `design_from_left`） |
| `plan_slots` | 1,772,824 | 排布槽位明细 |
| `plant_assignments` | 320,639 | 材料落位明细 |
| `experiment_plant_runs` | 30 | **真实种植事实的权威表** |
| `designplot_experiments` | 31 | 试验主表 |
| `field_models` | 5 | 地块模型（5 个地块） |
| `designplot_experiment_records` | 7018 | 排布记录 |

另有 8 张 `.plant` / `.sow` 表（常规地块1东侧/2西侧/东人工播种、转基因地块1）。

## 四、31 个试验（2026-10-25 实测）

**30 个已种 + 1 个未种**（`G-3.1-转基因-群体F1-宿州-20260426` 未种）。

按 `source_type` 分三类：`population`（群体）/ `line_selection`（株行）/ `yield_test`（产比）。

## 五、这个项目的坑（实测坐实，务必先读）

### 坑 1：`has_planted` 列全是 0，从来没维护过

```
designplot_experiments.has_planted = 0  → 31 行（全部）
```
按它统计会得出"31 个试验一个都没种"的荒谬结论。
**真实种植事实在 `experiment_plant_runs`（30 行 = 30 个试验真种了，另有 1 个没种）。**

> **接生产库的第一件事是抽查字段非空率，不是照列名猜语义。**

### 坑 2：`experiments` 表**没有** `has_planted` 列

`experiments` 只有 5 个字段：`experiment_id, experiment_name, total_rows, created_at, updated_at`。
`has_planted` 在 **`designplot_experiments`** 表里。

### 坑 3：⚠️ "从右规划"方向失效 —— 已实证坐实，2026-10-25 仍未修

`shared/designplot/app_server.R` 有 **5 处**用字符串比较逻辑值：

```r
identical(input$design_from_left, "TRUE")   # 行 205 / 750 / 810 / 983 / 1802
```

UI 定义（`app_ui.R:53`）是 logical 值：
```r
radioButtons("design_from_left", ..., choices = list("从左" = TRUE, "从右" = FALSE))
```

**实测（shiny testServer）**：shiny 传回的是 `class = "logical"`，而 `identical(TRUE, "TRUE")` → `FALSE`。
→ `df_left` **恒为 FALSE**，无论选"从左"还是"从右"，**永远走"从右"分支**。

**实证后果**（跑 `designPlot()` 对比）：
- `design_from_left=TRUE`：第 5 列是水沟（-77）
- `design_from_left=FALSE`：第 2 列是纵向观察道（-111）
- 传 `identical(TRUE,"TRUE")` 的结果 **== FALSE 情形**（已验证 `identical(bug, fR)` 为 TRUE）

**修法**：`isTRUE(input$design_from_left)`（5 处全改）

**历史**：这条 bug 在 git 里**从未被修复过**（`git log -S 'isTRUE(input$design_from_left)'` 无结果）—— 当年改了但没提交。

### 坑 4：观察道固定在第 9 列是硬约束

`designPlot()` 的 `lane_columns` 默认 `c(9)`，水沟 `c(5)`，保护列 `c(3)`。
`normalizeMirroredColumns()` 在 `design_from_left=FALSE` 时会把这些列镜像 —— 这是"从右规划"的正确实现路径。

### 坑 5：地块特殊编码是负数矩阵

`shared/designplot/constants.R`：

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

矩阵**最后 4 列是统计列**（`STAT_COL_COUNT=4`）：间隔 / 总长 / 排数 / 序号。
→ 真实数据列数 = `ncol(field) - 4`。

### 坑 6：`designPlot()` 是纯函数，可脱离 Shiny 跑

`shared/designplot/core_design.R:398`，签名：
```r
designPlot(blocks=20, y=10, bridges=c(9,rep(6,10),rep(3,9)), ww=1, w=.2,
           protected_columns=c(3), protected_blocks=c(1,3,4,6),
           water_columns=c(5), lane_columns=c(9),
           p_a=c(56,65,6,8, 34,38,2,5), design_from_left=TRUE, subg=3)
```
跑它**不要启 Shiny、不要连库**：
```r
setwd("/Users/m4/GitHub/book_plot")
source("shared/designplot/constants.R"); source("shared/designplot/core_design.R")
f <- designPlot()   # 40 x 14 矩阵
```
`p_a` 格式：每 4 个数一组 = (起始m, 终止m, 起始行, 终止行)。

### 坑 7：⭐ 某个试验/编号在库里查不到 —— **先宽匹配，再问一句，然后默认新建**

用户报的试验名/编号在库里搜不到时，**不要第二次还回「库里没有」**，但也
**不要把「从备份恢复」当成默认动作**。按这个顺序走：

```bash
cd ~/GitHub/book_plot
# ① 大小写 + 形近字宽匹配（语音转写常把字母听错）
sqlite3 data/field_book.sqlite "select distinct stageid from line_selection_field_records where lower(stageid) like '%g26b%';"
# ② 还是查不到 → 看是否有删除备份（只能证明「曾经存在」，不构成恢复理由）
ls -lt data/*.bak-before-delete-* | head
```

**形近字表**：`N↔G`、`b↔6`、`l↔1`、大小写。用 `lower(CAST(col AS TEXT)) LIKE '%26b%'` 宽匹配再收窄，
把「口述编号 ↔ 库里编号 ↔ 品种名」三列摆给用户确认一次。

**确认真不存在** ⇒ 问一句「这试验是已经删了，还是还没导入？」，然后按答案分流：

| 用户回答 | 动作 |
|---|---|
| 「删了 / 测试 / 我让删的」 | **直接新建**（`field-survey-cli` §1.5，两个 R 函数）—— 只追加一组试验行 |
| 「删错了，要恢复」 | 才走 `data/field_book.sqlite.bak-before-delete-<EXPERIMENT_ID>-<YYYYMMDD>` 导回 |

⛔ **恢复是整库写回（覆盖风险），新建只追加。** 用户对「你为什么要恢复」会直接不耐烦 ——
「记一下某试验」的意图是要记，不是考古。删就删了，别回头翻备份。

**取证**：SQL 查不到但要用 shell 确认某前缀曾在库里的，`SQLite 删行只是标记、字节还在`：
`strings data/field_book.sqlite | grep -oi '<前缀>[0-9]*'`。

### 坑 7·b：⚠️ 这个库**不是只读的** —— 有 sanctioned 写路径

上面「只读铁律」管的是**我手搓 SQL 直接改库**。用户在正常使用时**会写库**：
Shiny App 常驻在跑，`data/field_book.sqlite` 的 mtime 会变（实测同一会话内从 12-04 跳到当天 13:00）。

合法写入口只有两个：
- **`field-survey-cli` / `Rscript scripts/survey_task.R`** —— 田间调查任务 + 回写田间备注
- **`shared/db_persistence.R` 的 `saveXxxRecord()` / `saveXxxFieldRecord()`** —— 建试验（App「上传 Excel → 保存」调的就是它们）

⇒ 用户说「记一下」「建个试验」时，**这两个入口是允许用的**，别拿「data/ 只读」当理由拒绝。
仍然禁止的是：手写 `INSERT INTO *_field_records`（会让亩产双计数）、绕过 CLI 直接 `sqlite3 ... UPDATE`。

### 坑 8：表名带点号（`.plant` / `.sow`）必须加双引号

`PRAGMA table_info(常规地块1东侧.plant)` → `near ".": syntax error`。
跨表扫描时先 `select name from sqlite_master`，然后一律用 `"{表名}"` 引起来：

```python
for t in tabs:
    cols = [r[1] for r in c.execute(f'PRAGMA table_info("{t}")')]
    n = c.execute(f'select count(*) from "{t}" where ...')
```

### 坑 9：项目里原有的 skill 工具链已失效

`.dsh/skills/book-plot/SKILL.md` 指向的 `projkit`（`~/Documents/0soyhub/lib/projkit/proj.py`）**已不存在**，
备份脚本 `~/Documents/0soyhub/scripts/backup_field_book.py` 也不在了。
→ 用原生 `sqlite3` + `immutable=1` 代替。

## 六、间比法与"矫正产量"（2026-10-25 核实）

用户的间比法口径：**每品种与最近两对照均值比较 → 每重复独立算 → 跨重复平均 → GGE 用两重复产量均值**。

**已实现的部分**：`soyplant::calculate_MuChan_increase_with_multiple_methods()`
- 调用处 `shared/mod_analysis.R:86`（`compute_derived_yield_columns()` 内），按 `place + rp` 分组
- 输出 4 列：`JiaoPingJunDuiZhaoZengChan/WeiCi`（较平均对照）、`JiaoLinJinDuiZhaoZengChan/WeiCi`（**较临近对照 = 间比法**）
- 列名映射见 `shared/analysis/analysis_column_map.R` 的 `PINYIN_TO_REFERENCE`

⚠️ **缺"矫正产量"这一段**：全代码库搜不到 `矫正 / 区位 / 相邻 / 最近 / 间比` 的实现。
若流程第一步"按对照分布校正空间误差"是必需的，当前**没有**。

## 七、9 张空表（别当成数据丢失）

`unified_materials`、`unified_records`、`traits_survey`、`experiment_records`、
`population_materials`、`yield_test_materials`、`line_selection_materials`、
`planting_stack`、`planting_redo_stack` 全部 0 行。
真实数据在 `*_field_records` 三张表里。材料表 vs 记录表的两套设计，文档未说明。

## 八、相关文档

- `.dsh/skills/book-plot/SKILL.md` —— 项目内原始 skill（数据地图详细，但工具路径已失效）
- `README.md` / `DEVELOPMENT.md`
- `docs/配组落库SOP` 在 soy_cross_v2 项目里，与本项目通过 `soy_cross.db` ↔ `field_book.sqlite` 衔接
