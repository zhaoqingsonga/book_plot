# PLAN — 田间调查 UI（电脑端）

> 把已经跑通的 CLI 能力，做成 Shiny 页面。电脑端优先，手机端不做。
> 前提：内网穿透已有，浏览器能访问 book_plot 页面，联网不是问题。

---

## 0. 范围

| 做 | 不做 |
|---|---|
| 新增导航页「田间调查」 | 手机端适配（后续再说） |
| 视图 1 填值（★ 一键标记） | 原生 APP / PWA / REST API |
| 视图 2 好材料榜 | 除「田间备注」以外的性状 |
| 视图 3 回写预览（diff） | 产量口径、位次、晋级名单（严格走 `run_analysis()`） |
| `flag` 列（★ 结构化） | 改 `traits_survey` 老表 |

---

## 1. 先修一个真问题：写回格式与报告管线不兼容

### 1.1 实测结论

试验报告附录 A「田间评价时间线」会读记录本的 `TianJianBeiZhu` 列
（`shared/analysis/report_field_notes.R`），它认的格式是：

- 轮次标签：`MM-DD｜`（全角竖线），例 `09-22｜叶子还绿着`
- 轮次分隔：`；`（全角分号）
- 库来源另认正文内嵌日期：`8.30` / `9.17` / `8月30日`

实测（`extract_db_notes()` 跑真实数据）：

| 备注文本 | 报告解析结果 |
|---|---|
| `[2026-12-08] 田间表现较好\n[2026-12-08] 不抗除草剂`（**当前实现**） | ❌ 塌成**一条**，无日期标签，`kind=db_memo`（普通人工备注，不进时间线） |
| `12-08｜田间表现较好；12-09｜不抗除草剂` | ✅ 两条，各带日期标签，`kind=db_memo_date` |
| `09-22｜叶子还绿着 + 抗病性优良 ⭐`（生产库既有） | ✅ 同上 |

**结论**：当前写回格式会让试验报告的时间线**丢轮次、丢日期**。这是静默降级——
报告照样生成，只是田间评价那节变糊。必须改。

### 1.2 统一到报告约定的格式

| 层 | 格式 | 理由 |
|---|---|---|
| 结构化表 `survey_task_values.survey_date` | `YYYY-MM-DD` | 完整日期，跨年（2026-12 → 2027-03）不乱 |
| 写回记录本 `TianJianBeiZhu` | `MM-DD｜正文`，多轮用 `；` 连接；带 ★ 的正文末尾追加 ` ⭐` | 与报告管线和生产库既有数据一致；`⭐` 已被报告解析器验证过不受影响 |

### 1.3 连带必须修：合并时不能误删手写行

**当前实现按「日期」删除旧轮次行**（`mergeSurveyNoteText()`）。改成 `MM-DD｜` 格式后
这是**危险的**：生产库里手写备注全是 `MM-DD｜` 格式，一旦日期撞上，
用户手写的行会被我们抹掉。

改为**精确匹配**：

> 旧行被替换 ⟺ 它的日期标签 ∈ 我们记录过的日期 **且** 它的正文 ∈ 我们写过的正文集合

「我们写过的正文集合」= 该材料各轮当前正文 ∪ 被覆盖掉的上一版正文
（`survey_task_values` 加一列 `prev_text`，改值时把旧正文挪过去，单列够用）。

这样：

- 手写行（正文与我们写的不一样）→ **保留**
- 重复回写同一轮 → 正文相同 → 删旧留新，**幂等**
- 同日改内容 → 旧正文在 `prev_text` 里 → 旧行被正确替换，**不留残影**

---

## 2. 核心设计决策

| 决策点 | 选择 | 理由 |
|---|---|---|
| ★ 怎么存 | **`survey_task_tags` 维度表**（`task_id, fieldid, dim, dim_value`），★ = `dim='整体评价' AND dim_value='好'` | ① 一句话常常同时说好几件事（熟得早、粒大、抗性好…），一个 `good` 装不下；② 拆成"维度+取值"多行才能回查；③ 原话仍完整保留在 `value_text` 里，一个字不丢 |
| 维度清单 | `SURVEY_DIM_DICT` 预置 9 个（整体评价/熟期/粒大小/抗性/叶大小/株高/底荚高/株型/倒伏），**可自定义新维度不用改表** | 维度清单从生产库 4163 条真实手写备注 + 用户口述里挖出来，不拍脑袋 |
| 表格用 DT 还是原生 HTML | **原生 HTML** | 需要行内 ★ 点击 + 行内编辑，DT 自定义渲染更绕；仓库现有 `.exp-item` 体系本来就是纯 HTML |
| 任务项上限 | 一个任务最多 1856 个编号（最大试验） | 超过 200 条要分页，否则 DOM 太重 |
| ★ 默认文案 | **「表现好」** | 用户拍板；改文案只改默认值，历史记录不动 |
| ★ 符号 | **`⭐`**，写进备注文本末尾 → `12-08｜表现好 ⭐` | 用户要求"风格统一"：生产库既有手写备注就是 `09-22｜叶子还绿着 + 抗病性优良 ⭐` 这种"正文+⭐"写法，用别的符号会突兀 |
| 回写时机 | 手动 + 预览确认 | 与 CLI 一致，避免误改记录本 |

---

## 3. 数据模型变更

### 3.1 新表 `survey_task_tags`（结构化维度）

```sql
CREATE TABLE IF NOT EXISTS survey_task_tags (
  tag_id     INTEGER PRIMARY KEY AUTOINCREMENT,
  task_id    TEXT NOT NULL,
  fieldid    TEXT NOT NULL,
  dim        TEXT NOT NULL,     -- 维度：整体评价/熟期/粒大小/抗性/…
  dim_value  TEXT,              -- 取值：好/早/大粒/抗病好/…
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  UNIQUE(task_id, fieldid, dim) -- 一个编号在一个任务里每个维度只有一个取值
);
```

**原话层**（`survey_task_values.value_text`）永远保留；**维度层**（本表）是派生出来的，
只用于查询、筛选、导出。两层解耦：正文随便改不影响维度，改维度也不动原话。

### 3.2 `survey_task_values` 加一列

```sql
ALTER TABLE survey_task_values ADD COLUMN prev_text TEXT;  -- 被覆盖掉的上一版渲染文本
```

回写时靠它精确匹配掉旧行（否则改内容 / 取消星标会在记录本里留下残影）。

### 3.3 测试数据已清理，无需迁移

今天写的 3 行旧格式备注与 2 个任务，**已按用户要求全部删除**（记录本还原为 NULL，
任务/条目/值清零，行数 4438 未变）。全库已无旧格式行，因此**不需要格式迁移脚本**。

---

## 4. 持久层 API（`shared/survey_tasks.R` 增改）

### 4.1 改现有

| 函数 | 改动 |
|---|---|
| `surveyNoteLine(date, text)` | 输出格式改 `MM-DD｜正文`（原来是 `[YYYY-MM-DD] 正文`） |
| `mergeSurveyNoteText(old, lines)` | 删除规则改精确匹配（日期 ∈ 我们日期 **且** 正文 ∈ 我们正文 ∪ prev_text） |
| `addSurveyNotes()` | 写值时把旧正文挪到 `prev_text` |
| `writeBackSurveyNotes()` | 合并后的文本用 `；` 连接轮次 |

### 4.2 新增

```r
setSurveyItemTags(task_id, fieldid, tags, db_path)   # 写维度（覆盖式）
getSurveyItemTags(task_id, fieldid, db_path)          # 读维度
setSurveyItemFlag(task_id, fieldid, good, db_path)    # ★ 开关（= 整体评价维度）
applySurveyTags(task_id, codes/fieldids, tags, flag) # 批量应用
listSurveyGoodMaterials(experiment_id = NULL, db_path) # 好材料榜（跨任务跨试验聚合）
listSurveyDimensions()                                 # 维度字典（界面下拉用）
```

### 4.3 CLI 同步（已实现）

```bash
--add-note --task <ID> --code 1 --text "熟得早、粒大、抗病性好" \
         --flag good --tag 熟期=早 --tag 粒大小=大粒 --tag 抗性=抗病好
--list-good [--exp <试验ID>]        # 好材料榜
```

`--tag` 可重复；`--flag good` 与 `--text` 可组合。

---

## 5. UI 设计

### 5.1 页面骨架

新 tab「田间调查」，放在 `app.R` 的「试验管理」之后、「田间种植」之前
（对应 `app.R:108-114` 与 `app.R:115-121` 之间）。

```
fluidRow(
  column(3,  sidebar-panel   # 任务列表 + 筛选 + 新建按钮
  column(9,  ...             # 三个视图（tabPanel 切换）
)
```

模块文件：`shared/mod_survey.R`，照仓库约定写 `survey_ui(id)` + `survey_server(id)`
（`moduleServer(id, function(input, output, session){})`）。

### 5.2 左栏：任务列表

- 筛选：状态（全部/进行中/已收工）、地点（默认「海南三亚」）、试验
- 任务项复用 `.exp-item` 样式，显示：试验名 / 期次 / 日期 / 进度 n/m / 状态胶囊
- 顶部 `+ 新建调查任务` 按钮 → 弹窗（见 5.5）

### 5.3 右栏 · 视图 1「填值」（默认视图）

顶部信息条：

```
G-南繁-4.1-转基因-株行-三亚-20261116   期次 田间表现   2026-12-08
进度 ▓▓▓▓░░ 3/5 已填 3 · 未填 2     [收工] [导出任务单] [导入回填] [回写记录本]
```

表格（原生 HTML）：

| 编号 | 品种名 | 阶段号 | ★ | 田间备注 | 轮次 | 状态 |
|---|---|---|---|---|---|---|
| 1 | ZHH23002F5-1-1 | G26bL001 | ★ | 田间表现较好 | 2 | filled |
| 2 | ZHH23002F5-2-1 | G26bL002 | ☆ | — | 0 | skipped |

交互：

- **★ 点一下 = 记「田间表现较好」，再点一下 = 取消**（`setSurveyItemFlag` + `addSurveyNotes`）
- 备注列点击 → 弹窗改任意文字
- 未填 / skipped 行整行浅灰
- 超过 200 行 → 分页

★ 按钮用仓库现成的行内点击写法（`helpers.R:367` 那种 `onclick` → `Shiny.setInputValue`）。

### 5.4 右栏 · 视图 2「好材料榜」

回答「调查完之后我看的是好看」。

汇总表（一个总表 + 按试验/期次筛选）：

| 试验 | 期次 | 编号 | 品种名 | ★ | 备注 | 日期 |
|---|---|---|---|---|---|---|

顶部统计「共判出 N 份好材料」+ `[导出 CSV]` `[导出 Excel]`
（导出走 `downloadHandler`，复用 `shared/mod_plant.R:704` 的写法）。

### 5.5 右栏 · 视图 3「回写预览」

只显示有变化的行：

| 编号 | 品种名 | 原备注 | 新备注 | 轮次 |
|---|---|---|---|---|

`[确认回写]` 按钮 → `writeBackSurveyNotes()`。

### 5.6 新建任务弹窗

三步：选试验 → 勾编号（搜索 + 全选）→ 勾性状（当前只有「田间备注」一个）。
和 CLI 的 `--new` 参数一一对应。

> ⚠️ 弹窗实现必须避开已知坑：嵌套 `moduleServer` 的 output 在父模块 `showModal` 里取不到，
> 弹窗会空白。要照 `shared/mod_analysis_result.R` 的写法（不套 `moduleServer`，
> 直接传 `input/output/session/ns`），并且**必须真浏览器验证**，`testServer` 会掩盖这个 bug。

### 5.7 新增 CSS 类（`www/styles.css`）

| 类 | 用途 |
|---|---|
| `.survey-item` / `.survey-item.selected` | 任务列表项（仿 `.exp-item`） |
| `.survey-star` / `.survey-star.on` | ★ 按钮（空心 / 实心） |
| `.survey-grid` / `.survey-grid td` | 填值表格 |
| `.survey-flag-good` | 打了 ★ 的行高亮 |
| `.survey-diff-old` / `.survey-diff-new` | 回写 diff 的旧值 / 新值着色 |
| `.survey-progress` | 进度条 |

复用现成的：`.sidebar-panel`、`.card`、`.badge-*`、`.stats-row`、`.stat-badge`、`.action-bar`。

---

## 6. 实施阶段与验收

| Phase | 内容 | 验收 |
|---|---|---|
| **A** | 格式修正（§1.2 / §1.3）+ `flag` / `prev_text` 列 + 持久层增改 + 迁移已有 3 条 | 单测全绿；`extract_db_notes()` 实测我的备注能拆成带日期的轮次；手写行不被删 |
| **B** | CLI 同步（`--flag`） | 命令行能打星 |
| **C** | UI 视图 1（任务列表 + 填值 + ★） | 浏览器实测：建任务 → 点 ★ → 记录本里出现 `12-08｜田间表现较好` |
| **D** | UI 视图 2（好材料榜）+ 视图 3（回写预览） | 浏览器实测：好材料榜能导出；回写预览与实际一致 |
| **E** | 联调 + 边界（大任务分页、弹窗空白、跨试验好材料榜） | 报告时间线里能看到今天记的轮次 |

---

## 7. 风险与对策

| 风险 | 对策 |
|---|---|
| **改写回格式时误删用户手写备注** | 合并删除规则改精确匹配（§1.3）；Phase A 专门写测试：手写 `12-08｜xxx` 不被删 |
| 改格式后老数据（`[YYYY-MM-DD]`）仍留在库里 | Phase A 一次性迁移那 3 条；生产库里其余手写备注本来就不是这个格式，不受影响 |
| ★ 只做成文本，将来没法聚合 | `flag` 独立列，不靠认文本 |
| 弹窗空白（已知坑） | 照 `mod_analysis_result.R` 写法；**必须真浏览器验证** |
| 大任务（1856 编号）拖慢页面 | 超过 200 条分页；表格只渲染当前页 |
| 报告时间线静默降级 | Phase A 的验收标准就是「`extract_db_notes()` 实测能拆出带日期的轮次」 |

---

## 8. 已定决策（用户 2026-12-08 拍板）

| # | 决策 | 结论 |
|---|---|---|
| 1 | ★ 默认文案 | **「表现好」**（第二个选项） |
| 2 | 日期标签格式 | **按报告管线的 `MM-DD`**（写回文本）；结构化表 `survey_task_values.survey_date` 仍存完整 `YYYY-MM-DD` |
| 3 | ★ 是否写进备注文本 | **写**，且符号用 **`⭐`**、放句尾，与生产库既有手写备注风格统一（`12-08｜表现好 ⭐`） |
| 4 | 结构化怎么存 | **两层**：原话层（`value_text`，永不丢）+ 维度层（`survey_task_tags`，可查询）。★ 归入"整体评价"维度，取消原计划的 `flag` 列 |

衍生约定：

- `value_text` 存**原始正文**（如 `表现好`），`flag='good'` 单独存标记；
  写回记录本时渲染成 `<正文> ⭐`。
- 合并时的"我们写过的正文集合"必须用**渲染后的文本**参与比较（含 ` ⭐`），
  否则取消星标后旧行删不掉。

---

## 9. 交付记录

### 2026-12-08 · Phase C/D 完成

**改动文件**

| 文件 | 内容 |
|---|---|
| `shared/mod_survey.R` | 新增。三视图（填值 / 好材料榜 / 回写预览）+ 新建任务弹窗 + 收工/重开 |
| `app.R` | 新增导航页「田间调查」（试验管理之后），挂载 `survey_ui` / `survey_server` |
| `www/styles.css` | 新增 `.survey-*` 样式（任务项、进度条、★、表格、diff、维度网格） |
| `shared/survey_tasks.R` | 新增 `listSurveyTaskRows` / `listSurveyTaskTags` / `replaceSurveyItemTags`；`setSurveyItemFlag` 同步条目状态为 filled，并拦截已收工任务 |
| `tests/test_survey_tasks.R` | 新增填值表、覆盖式维度、收工防线的用例 |

**真浏览器实测**（headless Chrome + CDP，跑在 `data/field_book.sqlite` 的副本上，未碰正式库）

1. 新建任务（三亚·轮回群体 F1，1 个编号）→ 左侧列表出现，右侧自动选中
2. 点 ☆ → 变 ⭐，原话自动填「表现好」，进度 1/1，行状态「已填」
3. 点备注 → 弹窗（8 个可编辑维度，★ 单独管）→ 改原话 + 熟期=早 / 粒大小=大粒 / 抗性=抗病好 → 保存
4. 好材料榜：1 条，试验/期次/日期/编号/原话齐全，导出按钮就位
5. 回写预览：显示 `（空） → 12-08｜熟得早、粒大、抗病好 ⭐`
6. 确认回写 → 记录本 `TianJianBeiZhu` 实际变成 `12-08｜熟得早、粒大、抗病好 ⭐`
7. 收工 → 自动切到「全部」筛选、行状态保留；已收工再点 ★ 被拦下并提示；重新打开正常

**测试**：`testthat` **113 项全绿**。

**截图**：`test_output/survey-ui.png`
