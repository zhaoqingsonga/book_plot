# book_plot 项目契约（CONTEXT）

**田间记录本生成及数据分析系统。** 任何 Agent 或人接手这个项目，**先读本文件**，再动具体文件。

- **本项目是什么、有哪些模块、数据流程、目录结构、CLI 命令、依赖** → 见 `README.md`（已完备，不在此重复）
- **技术细节：记录本子系统 / 分析管线 / 报告生成器三层** → 见 `DEVELOPMENT.md`

**本文件只回答 README 没回答的四件事：我该读什么、我能改什么、我做出什么、我怎么验。**

---

## 一、Inputs（动手之前读这些）

### 权威库（只读）

| 库 | 用途 | 读法 |
|---|---|---|
| `data/field_book.sqlite` | **本项目主库**，田间记录、试验、排布 | `sqlite3.connect("file:...?immutable=1", uri=True)` |
| `data/other_trials.sqlite` | 外部导入试验（区域试验） | 同上 |

**⚠️ 读主库前必须先查 `-wal` 大小**：

```bash
ls -l data/field_book.sqlite-wal
```

**WAL 非 0 字节时 `immutable=1` 会静默读到旧数据。** 这是本项目最容易踩的坑。

**⚠️ 第二个坑（2026-12-10 在 designplot2026 实测发现，同类库同样适用）**：
**`immutable=1` 的连接里一旦跑过 `PRAGMA table_info(...)`，后续 `SELECT ... FROM <表>` 会报 "no such table"**（schema 缓存被破坏）。
**⇒ 要么直接查表，要么用 `mode=ro`；用了 `immutable=1` 就别在同一连接里跑 `PRAGMA table_info`。**
**⇒ 遇到 "no such table" 先怀疑读法，不是库坏了**（该库 `integrity_check` 是 ok 的）。

### 上游 / 旁系项目（数据要通的地方）

- **`~/GitHub/soy_cross_v2`** —— 杂交配组库（`~/GitHub/soy_cross_v2/data/db/soy_cross.db`）。**配组结果 → 组合编号 → 本项目的田间记录**，组合编号是两边对齐的关键字段。写操作走它的 `~/GitHub/soy_cross_v2/bin/soy`，**不要直写它的库**。
### 排布（田间种植规划）——**正源就在本项目里**

- **正源：`~/GitHub/book_plot/shared/designplot/`** —— 6 个 .R 文件，由 `app.R` 第 52-57 行 `source()` 加载，
  界面里是「田间种植」tab（田间规划 / 种植试验 / 种植展示 / 播种列表 / 田间布局图 五个子 tab）。
  **排布、种植、撤销栈、库瘦身的问题都在这里解决，不要去别处找。**
- **`~/GitHub/designplot2026`** —— **2026-04 抽出去后停更的旧分叉，不是正源**（数据全部停在 2026-04-17，8 个月零新增；不在 pm2 里；代码是本项目的旧快照）。
  **2026-11-29 种植功能已合并回本项目**（`feat: 恢复「田间种植」入口`）。
  ⇒ 详见 `~/GitHub/designplot2026/CONTEXT.md` 与 skill `book-plot-plan-storage-slimming`。
- **本项目主库里就有排布数据**：`plan_runs` / `plan_slots` / `plant_assignments` / `field_models` 等表，
  以及按地块名建的 `.plant` / `.sow` 表。**⇒ 排布历史在这里，不在 designplot2026。**

### 跨项目契约（规矩的真正出处）

- **`~/GitHub/soy_cross_v2/CLAUDE.md`** —— 配组库的铁律与能力路由
- **`~/GitHub/Obsidian/CLAUDE.md`** —— Obsidian vault 全库体例（**发布报告进 vault 时适用**）
- **`~/GitHub/Obsidian/02wiki/03-工具方法/大豆育种试验技术指南.md`** —— 田间试验技术规范（**写田间记录、方案、评价前必读**）
- **`~/Documents/0soyhub/03wiki/book/CONTEXT.md`** —— 书稿库契约

### 本项目自带的 skill（**动手前先看对应那个**）

| skill | 管什么 |
|---|---|
| `book_plot` | 文档全文检索 + 库表结构与真实取值（目录名 `book-plot`，SKILL.md 里 `name:` 是 `book_plot`） |
| `book-plot-field-book` | 试验清单、田间记录、排布图、地块模型、字段记录表 |
| `book-plot-plan-storage-slimming` | **排布/种植总纲**：designplot 已拆出、排布数据膨胀与瘦身、种植撤销栈 |
| `field-survey-cli` | 田间调查任务：建任务、记值、打星、回写记录本 |
| `trial-report-writer` | 试验报告撰写铁律与口径规则 |
| `trial-report-agent` | **报告生成执行链**：查配置 → 跑生成器 → 跑自检 → 修 → 发布（**导出脚本在这里**） |

**这些 skill 通过 `~/.hermes/config.yaml` 的 `external_dirs` 全局加载**，各 profile 都能用。

---

## 二、Process（怎么改）

1. **改代码前先定位**：`shared/analysis/` 是分析管线与报告生成器，`shared/mod_*.R` 是各记录本模块，`shared/helpers.R` / `db_persistence.R` / `field_constants.R` 是公共层。
2. **口径只有一处实现**：`shared/analysis/report_rules.R` 是**口径规则单一真相源**。改判据改这里，别在别处再写一套。改完跑 `Rscript scripts/export_report_rules_md.R --check` 看漂移。
3. **改数据库结构** → 走 `migrate_*.R` 迁移脚本，**不手改库**。表结构变更后 `DEVELOPMENT.md` 的「目录结构」段与 README 的表清单要同步。
4. **写操作范围**：本项目的合法写入口是 CLI 与 Shiny 应用。**`data/` 下的 SQLite 不写**（见 Do NOT）。
5. **人工叙述与机器事实分离**：报告里**只有 `叙述.md` 是人工输入**，其余（表、图、口径判定、事实卡）由管线产出。

---

## 三、Outputs（做出什么）

**分析管线产物** → `分析输出/<试验ID>_<类型>/`

- `图表/`、`数据表/`（`yield_ranking` / `promoted` / `eliminated` / `cross_stats` / `parent_stats` / `overview` / `yield_stats` / `growth_stats` / `increase_stats`）
- `分析报告.md` / `.html` / `.xlsx` / `.zip`

**报告生成器产物** → `分析输出/<试验ID>_<类型>/报告/`

- `试验报告.md`（最终交付）、`叙述.md`（**唯一人工输入**）、`事实卡.md`（口径事实与规则触发）
- `slots.json` / `manifest.yml`（块注册表与装配清单）、`试验报告_images/`

**导出到别处**

- **Obsidian vault** → `Rscript scripts/build_trial_report.R --trial <编号> --to-vault --force`
- **飞书文档** → skill `trial-report-agent` 的 `~/.hermes/skills/productivity/trial-report-agent/scripts/md_to_feishu.py`（`**粗体**` 必须解析，写完**回读校验**）
- **《大豆科学》Word** → skill `trial-report-agent` 的 `~/.hermes/skills/productivity/trial-report-agent/scripts/md_to_ddkx_docx.py`（**pandoc 先行**，别直接 python-docx）

> ⚠️ 导出脚本**不在本仓库**，在 skill `trial-report-agent` 里（`~/.hermes/skills/productivity/trial-report-agent/scripts/`）。
> **⇒ 本仓库 `scripts/` 只有 6 个**：`analyze_trial.R`、`build_trial_report.R`、`check_trial_report.R`、`export_report_rules_md.R`、`fix_f1_parent_names.sql`、`rollback_f1_parent_names.sql`、`survey_task.R`。

**⇒ `分析输出/` 已在 `.gitignore`，产物不入库。**

---

## 四、Check（怎么验）

### 每个步骤都有检查点，**过了才往下走**

1. **报告交付自检**（约 74 项）
   ```bash
   Rscript scripts/check_trial_report.R "<分析输出>/<ID>_yield_test/报告/试验报告.md"
   ```
2. **口径规则漂移**
   ```bash
   Rscript scripts/export_report_rules_md.R --check
   ```
3. **报告完整性判据（≠ 退出码 0）**
   - 生成器**会静默失败**：命令成功、文件落盘，但内容残缺。
   - **唯一判据**：事实卡里 `留白（missing_narrative）：0`，且自检全过。
   - **这两个都对之前，不许说「报告生成好了」。**
4. **自检报错先怀疑检查器**：实测多次是检查器错（图题位置假设反了、字符窗口太短、口径用错报告小区层 vs 材料层、wikilink 基准目录错）。**报「链接不存在」之前先去目标目录 `ls` 一遍。**
5. **代码改动**：跑 `test_output/` 下的回归产物（`test_full_pipeline.R` / `test_yield_growth_chart.R` / `test_dup.R` / `test_md_pop_line.R`）。
6. **git 状态**：`git status -sb` 不显示 `ahead N`。

### 人工核查项（脚本查不出来的）

- 报告里的**亲本名称**是否与配组库一致
- 田间措施、试验地、群体观察要点、照片是否**真有人工填**（缺就是留白，不是编造）
- 产量口径是否标明**分母**（对照均值是哪些对照）

---

## 五、Do NOT（明确不做的事）

- ❌ **不写 `data/` 下的任何 SQLite**。该目录曾被同步工具搬过，留下过 `field_book.sync-conflict-*.sqlite-shm` 冲突残留；**活着的 SQLite 库 + 多机同步是库损坏的经典方式**。
- ❌ **不手算产量、增产率、位次、晋级名单**。这四件事（对照离群剔除 1.5×IQR、两套增产基准、位次阈值、倒伏排除）**只在管线里有统一实现**，手算结果与应用界面、导出表全都对不上。
- ❌ **不手改 `试验报告.md`**。它是生成物，改了下次重跑就丢。要改只能改 `叙述.md` 或管线代码。
- ❌ **不绕过管线改口径**。判据只在 `report_rules.R`。
- ❌ **不查不到就编造**。施肥量、日期、照片这类现场细节一律问用户。
- ❌ **不把 designplot 的东西塞回本项目**。它是独立软件、独立库。
- ❌ **不建"试验管理"以外的表格**。产量/位次一律走分析管线。
- ❌ **不改 `.gitignore` 里声明为不入库的东西**（`data/*.sqlite`、`分析输出/`、`graphify-out/`、`data/_backups/`、`*.bak*`、`*.sync-conflict-*`）—— 它们是**有意不入库**的，不是遗漏。
- ❌ **不提交 `分析输出/` 与库文件**。体积大且可重建。

---

## 五点五、⚠️ 排布方向：`design_from_left` 不可信（复算排布的唯一坑）

**2026-11-28 已查明**（原始记录在 `shared/designplot/sqlite_persistence.R` 的注释里）：

- `plan_runs.design_from_left` 列**历史值不可靠** —— 全库 0/1 混杂，且用 `plant_slots` 反推，
  **dfl=0 与 dfl=1 的排布实际都是"从右"（序号 1 在右端）**。
- 同一天（4/27 与 5/15）出现 0/1 混合 ⇒ **历史上有多条写入路径**。
- **⇒ 复算排布必须以 `plan_runs.actual_direction` 列为准，不能信 `design_from_left`。**
  （`actual_direction` 是 v8 才加的列，**历史排布一条都没赶上**，所以旧数据的真实方向无法从库内自证。）

**代码层的 `identical(...)` bug 已于 2026-11-28 修复**（全部改为 `isTRUE(...)`），
**但"代码修好 ≠ 历史数据修好"** —— 新排的才是真的从左。

**⇒ 验证方向/参数是否生效，走三层**（详见 skill `book-plot-plan-storage-slimming`）：

1. **算法层** —— `source(constants.R)` + `source(core_design.R)` 直接调 `designPlot()` 两个方向各跑一次，
   比 `which(m==1)` 落在左半场还是右半场。**纯函数，不开 Shiny、锁屏也能跑。**
2. **代码层** —— `grep -rn '<旧写法>'` 看现状命中数。
3. **数据层** —— `GROUP BY` 查实际分布 + `actual_direction` 非空率。

**⇒ 三层结论常常不一致，不一致本身就是最有价值的发现**，绝不把某一层外推到全案。

**⇒ 判断"某 bug 修没修"只能用 grep 现状判定**，不要引用任何文档或 skill 里的历史结论。

---

## 六、数据与数字的纪律

**⚠️ 本项目的库在动，任何行数、表数、库大小都会过期。**

- **一律现查现用**，不要引用任何文件或记忆里的数字（包括本文件、skill 描述、README）。
  ```bash
  # 表清单与行数
  sqlite3 data/field_book.sqlite ".tables"
  sqlite3 data/field_book.sqlite "SELECT COUNT(*) FROM <表>;"
  ```
- **查法可以写死，数字不能写死。**
- **口径必须带分母**：产量是小区均值还是材料均值？对照均值取哪几个对照？
- 引用库数字时**带查询日期**。

---

## 七、Git

- 当前开发分支：`feat/trial-report-generator-upgrade`（领先 `main` 若干提交）。**改代码在开发分支，合并到 main 需另行确认。**
- **写前 `git pull --ff-only`，写完 `git push`**。
- **`git status` 里不是你改的文件不要 stash、不要 add**（多会话共改本仓库时尤其）。
- 提交前确认没有把 `data/`、`分析输出/`、`graphify-out/` 带进去。

---

## 八、相关契约

- 本项目入口：`README.md`（模块/流程/CLI）、`DEVELOPMENT.md`（技术细节）
- 本项目契约：`CONTEXT.md`（本文件）
- 项目 skill：`~/GitHub/book_plot/.dsh/skills/`（5 个）
- 配组库：`~/GitHub/soy_cross_v2/CLAUDE.md` + `~/GitHub/soy_cross_v2/docs/`
- 知识库：`~/GitHub/Obsidian/CLAUDE.md` + `~/GitHub/Obsidian/02wiki/03-工具方法/`
- 书稿库：`~/Documents/0soyhub/03wiki/book/CONTEXT.md`
