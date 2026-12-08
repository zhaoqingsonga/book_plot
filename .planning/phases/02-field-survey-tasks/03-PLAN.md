# PLAN v2 — 田间调查任务（命令行版 · 单性状模板：田间备注）

> 目标：在田间现场用「哪个试验 + 哪些编号 + 哪些性状」三个信息，
> 把"要调查的东西"先写进数据库；**多轮调查的值全部保留**，
> 每条备注自带调查日期；填完的值**手动 + 预览**回写记录本。

---

## 0. 交付状态（2026-12-08）

**Phase 1（命令行版）已完成并验证**，比原计划多了两项：多点试验的 `--place` 过滤、任务的开/关状态。

| 项 | 状态 |
|---|---|
| `shared/survey_tasks.R` 持久层（16 个函数） | ✅ 新增 |
| `shared/db_persistence.R` `initDb()` 挂接幂等建表 | ✅ 改动（1 处，带 `exists()` 守卫） |
| `app.R` 挂载模块 | ✅ 改动（1 行 source） |
| `scripts/survey_task.R` CLI（11 个子命令） | ✅ 新增 |
| `migrate_survey_tasks.R` 存量库补表脚本 | ✅ 新增 |
| `tests/test_survey_tasks.R` testthat 用例 | ✅ 新增，**100 项全绿** |
| `--place` 地点过滤（多点试验同编号在多地各一条） | ✅ 计划外新增 |
| 任务开/关状态（`--close-task` / `--reopen-task` / `--status` 筛选 / 防误改） | ✅ 计划外新增 |

> **后续变更（Phase 5 引入）**：写回记录本的文本格式由 `[2026-12-08] 正文` 改为
> `12-08｜正文`（试验报告「田间评价时间线」只认这个格式），并新增结构化评价维度表
> `survey_task_tags`。详见 `phases/03-field-survey-ui/03-PLAN.md`。

### 验证结果（全部在生产库的**在线备份副本**上跑，正式库未被写入）

| 验证项 | 结果 |
|---|---|
| 三亚试验清单 | 27 个，与查库数字一致，含 2 个"无头表行"的试验 |
| 完整流程 ①~⑫ | 全部跑通（建任务→填值→导出→导回→预览→回写） |
| 多轮合并 | 编号 1/3 各 2 轮 → 按日期升序合并为 `[2026-12-08] …\n[2026-12-20] …` |
| 回写后行数 | 1500 → 1500（**只 UPDATE 不 INSERT**） |
| 分析管线 JSON | 回写前后**逐字节一致**（295,678 字符，含产量统计与晋级/淘汰名单） |
| 落点准确性 | 只写到指定地点的那一行，同编号其他地点 0 行被误写 |
| 原有手写备注 | 完整保留，新轮次追加在后（实测真实数据：`09-22｜叶子还绿着 + 抗病性优良 ⭐` + 新行） |
| 幂等 | 重复回写 → "没有需要回写的内容"，不累加 |
| app.R 加载 | 沙箱内 `source("app.R")` 成功；`initDb()` 自动建出 3 张表 |

### 任务状态设计（计划外新增）

| 概念 | 字段 | 行为 |
|---|---|---|
| 进度 | `n_filled / n_items` | **算出来的**，永远跟事实一致；回答"这轮做完几个" |
| 开/关 | `survey_tasks.status` = `open` \| `closed` | **人标的**，回答"这轮收工了没"；收工后未填的编号标 `skipped`（有意不记，不是漏了） |

防误改：`closed` 任务再写值 / 删除会被拦下，需 `--force` 或先 `--reopen-task`。

### 待办

- **正式库尚未写入**：按"开发用副本、确认后写正式库"的纪律，`data/field_book.sqlite`
  里还没有这 3 张表。执行 `Rscript migrate_survey_tasks.R` 即可补建（纯建表，不动既有数据）。
- Phase 2（Shiny UI）、Phase 3（扩到第 2 个性状）未开始。

---

## 0. 本版相对 v1 的四处变更（按你的指示）

| # | 指示 | 落地 |
|---|---|---|
| 1 | 先做命令行版 | 本版**只交付 CLI**（`scripts/survey_task.R`）。UI 推迟到本版跑通之后再议，不在本版范围 |
| 2 | 先只开发「田间备注」一个字段，作为模板 | 本版**只支持 `TianJianBeiZhu`（田间备注）**。但表结构一次做对，以后加性状**零迁移**（见 §3） |
| 3 | 同一编号多轮调查，值全部保留；备注后面带调查日期 | 每轮 = 一个 task；值表存全部轮次；`value_text` 存**原始文本**、`survey_date` 单独一列；显示/导出时才拼日期（见 §4） |
| 4 | 回写记录本 = 手动 + 预览 | `--preview-writeback` 出 diff，`--writeback` 需二次确认；**多轮备注合并成一段文本**再回写（见 §4.3） |

---

## 1. 目标场景（v2 具体化）

```bash
# ① 找到要查的试验（默认只看三亚）
Rscript scripts/survey_task.R --list-exps --place 三亚

# ② 看这个试验有哪些编号
Rscript scripts/survey_task.R --list-plots --exp YIELD_20261123101712_5872

# ③ 建一轮调查任务（预置"要查的东西"到库）
Rscript scripts/survey_task.R --new --exp YIELD_20261123101712_5872 \
        --codes 1-16 --date 2026-12-08 --stage 花期

# ④ 田里填了值 → 写回（单条或批量 CSV 都行）
Rscript scripts/survey_task.R --add-note --task SFT_20261208... --code 3 --text "花期整齐"
Rscript scripts/survey_task.R --add-note --task SFT_20261208... --file filled.csv

# ⑤ 下一轮调查 → 再建一个 task（同编号可以，不同日期）
Rscript scripts/survey_task.R --new --exp YIELD_20261123101712_5872 \
        --codes 1-16 --date 2026-12-20 --stage 成熟期

# ⑥ 回写记录本前先看 diff，确认后再写
Rscript scripts/survey_task.R --preview-writeback --exp YIELD_20261123101712_5872
Rscript scripts/survey_task.R --writeback --exp YIELD_20261123101712_5872 --yes
```

---

## 2. 事实基线（2026-12-08 实查，非记忆）

| # | 事实 | 出处 |
|---|---|---|
| 1 | 三亚账本共 **27 个试验 / 1741 条编号记录**：群体 14 个 622 条、株行 4 个 930 条、产比 9 个 189 条，`place='海南三亚'` | `data/field_book.sqlite` 三张 `*_field_records` |
| 2 | `fieldid` 在三张表内**全局唯一**（0 重复组），是现成的定位键 | `group by fieldid having count(*)>1` |
| 3 | `TianJianBeiZhu` = 田间备注，T 码 `T026`，`TEXT` 列，三张记录本表都有 | `shared/field_constants.R:25,109`；`shared/import_traits.R:37` |
| 4 | **分析管线读该 `experiment_id` 的全部行、不去重** → 同一编号两行会双计数 | `analysis_load_trial()` → `getXxxFieldRecord()` → `run_analysis()` |
| 5 | 试验下拉不能只查 `*_records` 头表：27 个三亚试验中有 **2 个**（`POP_20261101154642_1369`、`POP_20261130112427_8035`）没有头行 | `population_records` vs `population_field_records` |
| 6 | `*_records.total_rows` 不可信（2124 vs 实际 337；5 个试验写 0）→ 编号数现场 COUNT | 同上 |
| 7 | 已有 `upsertFieldTraitsBatch()` 按 `fieldid` UPDATE 性状列、**不新增行** | `shared/import_traits.R:271` |
| 8 | 田间备注是**纯文本**，不参与任何产量/位次计算 → 回写它对分析结果零影响 | `shared/analysis/*` 中无 `TianJianBeiZhu` 参与计算 |
| 9 | `FIELDID_COL_NAME <- "唯一编号"`，是项目既有填表约定 | `shared/import_traits.R:111` |
| 10 | 环境齐备：R 4.5.3，DBI 1.3.0 / RSQLite 3.54.1 / openxlsx 4.2.8 / testthat 3.3.2 全在 | `Rscript -e 'packageVersion()'` |

---

## 3. 数据模型（新增 3 张表，只服务 1 个性状但一次做对）

```sql
CREATE TABLE IF NOT EXISTS survey_tasks (
  task_id         TEXT PRIMARY KEY,          -- SFT_yyyymmddHHMMSS_xxxx
  experiment_id   TEXT NOT NULL,
  experiment_name TEXT,
  experiment_type TEXT NOT NULL,             -- population | line_selection | yield_test
  place           TEXT,
  stage           TEXT,                      -- 期次标签：苗期/花期/灌浆/成熟期/考种
  survey_date     TEXT NOT NULL,             -- 本轮调查日期 YYYY-MM-DD
  trait_names     TEXT NOT NULL,             -- 本版固定 'TianJianBeiZhu'
  status          TEXT DEFAULT 'open',       -- open | filled | closed
  note            TEXT,
  created_by      TEXT,
  created_at      TEXT NOT NULL,             -- YYYY-MM-DD HH:MM:SS
  updated_at      TEXT NOT NULL
);

CREATE TABLE IF NOT EXISTS survey_task_items (
  item_id    INTEGER PRIMARY KEY AUTOINCREMENT,
  task_id    TEXT NOT NULL,
  fieldid    TEXT NOT NULL,                  -- 定位键，指向 *_field_records
  code       TEXT,                           -- 编号
  name       TEXT,                           -- 品种名
  stageid    TEXT,
  rp         TEXT,
  place      TEXT,
  status     TEXT DEFAULT 'pending',         -- pending | filled | skipped
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  UNIQUE(task_id, fieldid)
);

CREATE TABLE IF NOT EXISTS survey_task_values (
  value_id   INTEGER PRIMARY KEY AUTOINCREMENT,
  task_id    TEXT NOT NULL,
  fieldid    TEXT NOT NULL,
  trait_name TEXT NOT NULL,                  -- 性状字段名，本版 'TianJianBeiZhu'
  value_text TEXT,                           -- 原始备注文本（不含日期）
  survey_date TEXT NOT NULL,                 -- 冗余存本轮日期，方便排序/合并
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  UNIQUE(task_id, fieldid, trait_name)
);
```

索引：`idx_survey_tasks_exp`、`idx_survey_items_task`、`idx_survey_values_task`。
建表：`shared/db_persistence.R` 的 `initDb()` 内 `CREATE TABLE IF NOT EXISTS`（幂等），
与 `traits_survey` 现有写法一致；另出 `migrate_survey_tasks.R` 供存量库补建。

### 3.1 「田间备注」这个模板怎么扩到其它性状

| 扩的东西 | 改哪 | 要不要迁移 |
|---|---|---|
| 加一个性状字段 | `SURVEY_TRAIT_WHITELIST` 加一行（字段名 + 类型 text/number/date + 中文名 + 单位） | **不用**，表结构不变 |
| 该性状的校验规则（数值范围、日期格式） | 白名单里带 `validator` | 不用 |
| 多值性状（如"抗病性"多选） | 值表加 `value_index` 列 | 一次性加列 |

**关键**：`trait_name` 是**字段名字符串**、值是 `value_text`，所以"先做一个字段"和"以后做 89 个字段"是同一套表。
本版把 `trait_names` 列保留成逗号分隔的列表（哪怕只有一个），接口不变，以后加性状不改代码结构。

---

## 4. 多轮备注：怎么存、怎么显示、怎么回写

### 4.1 存

- **一轮调查 = 一个 task**，`survey_date` 不同 → 天然分轮次。
- 值表每行 = (task, fieldid, trait_name)，**全部轮次全部保留**，不覆盖。
- `value_text` 只存**原始文本**（如 `花期整齐，无倒伏`），日期在 `survey_date` 列。
  → 以后想改显示格式，不用洗数据。

### 4.2 显示 / 导出

备注后面跟日期，格式：`内容（YYYY-MM-DD）`，例：`花期整齐，无倒伏（2026-12-08）`。
（这是本版唯一需要你点头的显示格式；库里不这么存，只在输出层拼。）

导出模板（CSV / XLSX）列：

| 唯一编号 | 编号 | 品种名 | 田间备注 | 调查日期 |
|---|---|---|---|---|
| f25bj95c00003 | 3 | WH243005F1-1 | 花期整齐，无倒伏（2026-12-08） | 2026-12-08 |

- `唯一编号` 沿用项目既有约定（`FIELDID_COL_NAME`），导入定位键用它
- `调查日期` 预填本轮日期；导入时若该列有值则优先采用（可跨轮次导入）

### 4.3 回写记录本（手动 + 预览）

记录本里 `TianJianBeiZhu` 只有一列，而我们有 N 轮备注。**回写策略：按日期升序合并成多行文本**：

```
[2026-11-20] 苗期出苗整齐
[2026-12-08] 花期正常，无倒伏
```

回写 SQL（只 UPDATE，不 INSERT）：

```sql
UPDATE yield_test_field_records
   SET TianJianBeiZhu = ?
 WHERE fieldid = ? AND experiment_id = ?
```

- 预览 diff 输出：`唯一编号 / 编号 / 品种名 / 旧值 / 新值(合并后) / 参与轮次数`
- 只处理**已填值**的编号；未填的跳过
- 同一试验下**所有 task 的值一起合并**（不是只合并某一个 task），
  所以 `--preview-writeback` / `--writeback` 的粒度是 **试验**，不是 task

---

## 5. CLI 命令清单（`scripts/survey_task.R`）

沿用 `scripts/analyze_trial.R` 的写法：`--flag value`、`--db` 指定库、`usage()` 帮助、项目根自动定位。

| 命令 | 作用 | 关键参数 |
|---|---|---|
| `--list-exps` | 列出试验（编号数 + 地点） | `--place 三亚`（默认全部）、`--type` |
| `--list-plots` | 列出某试验的编号 | `--exp` |
| `--new` | **建一轮调查任务**（预置要查的东西） | `--exp` `--codes 1-16,20`（支持区间）或 `--all` `--date` `--stage` `--note` |
| `--add-note` | 给本轮编号写备注 | `--task` + (`--code N --text "..."` \| `--file notes.csv`) |
| `--list-tasks` | 列任务 | `--exp` 过滤 |
| `--show` | 看某任务的编号 + 已填备注（含日期） | `--task` |
| `--export` | 导出本轮填写模板 | `--task` `--out notes.xlsx\|.csv` |
| `--import` | 导回填好的文件 | `--task` `--file` |
| `--preview-writeback` | **预览**回写 diff | `--exp` |
| `--writeback` | 执行回写（需 `--yes` 确认） | `--exp` `--yes` |

约定：
- `--db` 默认 `data/field_book.sqlite`，**开发调试一律指向副本**
- 编号 → fieldid 的解析在 `(experiment_id, code)` 范围内做；
  若同一试验内编号重复（多重复 rp），报错并列出候选（fieldid/rp/place），不猜
- 所有写操作走事务；写完打印受影响的行数

---

## 6. 文件清单

| 文件 | 动作 | 说明 |
|---|---|---|
| `shared/survey_tasks.R` | 新增 | 持久层：建表、任务/条目/值的 CRUD、编号解析、合并、回写与预览 |
| `scripts/survey_task.R` | 新增 | CLI 入口（参数解析 + 表格输出 + 确认提示） |
| `shared/db_persistence.R` | 改 | `initDb()` 里加 `ensureSurveyTables(con)`（幂等） |
| `tests/test_survey_tasks.R` | 新增 | testthat 用例（跑在临时库副本上） |
| `migrate_survey_tasks.R` | 新增 | 存量库补建表（可重复执行） |
| `.planning/ROADMAP.md` | 改 | 加 Phase 2 条目 |

不动：`shared/import_traits.R`、`shared/analysis/*`、`shared/mod_*.R`（本版不碰 UI，不碰分析口径）。

---

## 7. 测试计划（TDD，先红后绿）

`tests/test_survey_tasks.R`（testthat 3.3.2 可用），跑在 `tempfile()` 出来的库副本上：

| 用例 | 断言 |
|---|---|
| 建表幂等 | 调两次 `ensureSurveyTables()` 不报错，表存在 |
| 建任务 | 写入 tasks 1 行、items N 行；items 的 fieldid/code/name 与源记录一致 |
| 编号解析 | `--codes 1-16,20` 解析出 17 个编号；越界编号报错 |
| 编号歧义 | 同试验内 code 重复 → 报错并列候选 |
| 写值 | `--add-note` 后 values 有行，`value_text` 为原始文本、`survey_date` 为本轮日期 |
| 多轮保留 | 建两轮 task 写不同值 → values 有 2×N 行，**互不覆盖** |
| 显示拼日期 | `show` / 导出里备注带 `（YYYY-MM-DD）` |
| 合并 | 同编号两轮 → 合并文本按日期升序、每行 `[日期] 内容` |
| 回写预览 | 预览给出 旧值→新值 对，且**不写库**（回写前后 field_records 内容不变） |
| 回写执行 | 只 UPDATE 目标 fieldid 那行；**行数不变**（不 INSERT → 不双计数） |
| 回写边界 | 别的试验的同名编号不受影响；未填值不写 |

另外做一次**端到端手工验证**（Phase 1 末）：
在库副本上对某个三亚产比试验走完 ①~⑥，并跑
`Rscript scripts/analyze_trial.R --exp <ID>` 确认分析不报错、亩产数字不变。

---

## 8. 分期实施

| Phase | 内容 | 验收 |
|---|---|---|
| **1** | schema + `shared/survey_tasks.R` + `tests/` 单测 + `scripts/survey_task.R` 全命令 | 库副本上 ①~⑥ 全通；单测全绿；`analyze_trial.R` 数字不变 |
| **2** | 真实库试跑：拿一个三亚试验建任务、填备注、回写 | 回写 diff 与预期一致；分析无变化 |
| **3** | （后续，暂不排期）Shiny UI「田间调查」页 | — |
| **4** | （后续）扩到第 2 个性状，验证模板可复制 | 白名单加一行即可 |

---

## 9. 风险与对策

| 风险 | 对策 |
|---|---|
| 往 field_records 插行导致亩产双计数 | 架构禁止：任务表独立；回写只 UPDATE 不 INSERT（事实 4、7、8） |
| 写错 fieldid → 备注写到别的材料 | 回写带 `fieldid + experiment_id` 双条件；先 preview 再写 |
| 多轮合并把旧备注覆盖 | 合并时读旧值（`旧值 + "\n" + 新合并段`），预览显示最终全文；旧值非空时明确标 `原有备注` 段 |
| 编号歧义写错材料 | 同试验内 code 重复 → 报错列候选，不猜 |
| `data/` 目录被同步工具搞坏 | 开发全程用**副本**；生产库只在明确确认后写（仓库硬规矩：data/ 只读） |
| CLI 在野外连不上正式库 | `--db` 显式指定；离线也能在本地副本上干活，事后同步 |
| 亩产/晋级口径被手算污染 | 本功能只写文本备注，不产出任何产量结论；分析一律走 `run_analysis()` |

---

## 10. 本版不做（范围外）

- Shiny UI（推迟）
- 除「田间备注」外的任何性状
- 多轮备注的自动冲突消解（本版策略：按日期升序合并，不做智能判断）
- 手机端拍照 / 扫码
- 产量口径、位次、晋级名单

---

## 11. 待你确认（3 个，都很小）

1. **备注的日期显示格式**：`内容（2026-12-08）`（本版默认）还是要 `[2026-12-08] 内容`？
2. **回写粒度**：本版按**试验**合并所有轮次（`--writeback --exp`）；是否要改成"只回写某一个 task 的那一轮"？
3. **CLI 的落库位置**：本机 `data/field_book.sqlite` 副本 → 确认后再写正式库；还是你想指定别的库路径？
