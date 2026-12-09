---
name: book-plot-plan-storage-slimming
description: book_plot 排布与存储瘦身总纲：排布正源判定、库膨胀瘦身、种植撤销栈。
---

# book_plot 排布存储瘦身与实时复算（B 方案）

项目：`/Users/m4/GitHub/book_plot`。读库规矩见 skill `book-plot-field-book`（`immutable=1`，先看 `-wal` 是否 0 字节）。
项目契约：`~/GitHub/book_plot/CONTEXT.md`（读什么/能改什么/做出什么/怎么验/Do NOT）。

**⚠️ 本 skill 里的所有行数/体积都是带日期的快照**（多为 2026-11-28~29 实测）。库在长，数字会变 ——
**任何「核验/判活/对比」都先查当前基线**，别拿这里的数字当判据。

## 零、⚠️ 先读：designplot 模块曾于 2026-10-28 被摘出 app.R，**2026-11-29 已恢复**

> **当前状态：已恢复。** book_plot 的「田间种植」tab 已重新挂上（田间规划 / 种植试验 / 种植展示 /
> 播种列表 / 田间布局图 五个子 tab 全在），仍读 `data/field_book.sqlite`。
> 恢复前的历史背景与操作细节见本节末尾「把种植功能恢复回 book_plot」。

### ⭐⭐ 排布正源是 `book_plot/shared/designplot/`，不是独立软件 designplot2026

**独立软件 `~/GitHub/designplot2026` 是 2026-04 抽出去后停更的旧分叉，不是正在用的那个。**
（它自己也有契约：`~/GitHub/designplot2026/CONTEXT.md`，写成「冻结的旧分叉」定位，含它的已知问题与读库坑。）
判据（**三条独立证据，全部实测过**）：

| 证据 | book_plot 侧 | designplot2026 侧 |
|---|---|---|
| **谁在加载它** | `app.R` 第 52-57 行 `source()` 了全部 6 个文件 | 无人加载 |
| **数据还在长吗** | `plan_runs` 从 2026-04-21 一直到 **2026-11-29**（365 个 plan） | `plan_runs` **全部停在 2026-04-17**（41 个 plan），此后 8 个月零新增 |
| **进程在跑吗** | pm2 `book-plot` online | 不在 pm2 里、端口 3939/3838 无监听 |

**代码量也对得上**：book_plot 侧 `sqlite_persistence.R` 2151 行 / `app_server.R` 2669 行，
designplot2026 侧只有 1146 / 1947 行；5 个同名文件**内容全不相同**（md5 逐一比对）——
**designplot2026 是 book_plot 的旧快照，不是镜像**。

⇒ **用户问「bookplot 和 designplot2026 有什么区别」「我记得当时合并了」时**：
合并**确实发生过**（2026-11-29 `feat: 恢复「田间种植」入口`），方向是**合并回 book_plot**。
用上表三条证据回答，别凭印象。

⇒ **别被「独立仓库 + 自己的库 + 零文档」骗了** —— 孤儿副本往往长得更像正式项目。
判「哪份是活的」看三条：**谁 source 它 / 数据最新到哪天 / pm2 里有没有它**（详见 skill `cross-project-workflow` 铁律 1·三证据判活）。

`app.R` 原第 47-52 行注释掉的整个 designplot 加载块，上方写明原因：

```r
# 田间种植设计模块已拆分为独立软件「田间试验种植规划系统」，本系统不再加载。
# source("shared/designplot/constants.R")
# source("shared/designplot/sqlite_persistence.R")
# source("shared/designplot/parsers.R")
# source("shared/designplot/core_design.R")
# source("shared/designplot/app_ui.R", local = TRUE)
# source("shared/designplot/app_server.R", local = TRUE)
```

切换发生在提交 `7fbf8b6`（提交信息是「加通用分析模块「分析」」，**日期 2026-10-28**）——
**顺手拆的，不是意外丢失。** 该提交信息自述：「app.R 同时带入工作区原有的 designplot 拆分与标题改名改动
（**未拆成单独提交**）」→ 拆分决定不是这次提交做的，是工作区里早躺着的未提交改动被顺手打包，
**所以 git 里查不到「为什么拆」**。

### 时间线（先有独立软件，后关老入口，隔 6 个月）

| 时间 | 事 |
|---|---|
| **2026-04-11** | `~/GitHub/designplot2026` `Initial commit`（独立软件建库） |
| 2026-04-11~13 | 独立软件密集开发（建地块/删地块） |
| **2026-10-28** | book_plot 的入口正式注释掉（混在 `7fbf8b6` 里） |
| **2026-11-29** | 用户要求恢复，三处改毕，重启后 5 个子 tab 全回来 |

### 被摘除期间的表现（用于识别同类问题）

| book_plot 当时有的 tab | 当时没有的 tab |
|---|---|
| 群体 / 单株 / 株行 / 产比 / 试验管理 / E智导入 / 其它试验 / 关于 | 田间规划 / 种植试验 / 种植展示 / 播种列表 / 田间布局图 |

`shared/designplot/` 下 6 个 .R **一直在，只是不被 source**。纯函数仍可手动 source 跑（§二 探针脚本就是这么工作的）。

### 独立软件 `~/GitHub/designplot2026`（**当前状态：停更的旧分叉，不是正源**）

| 项 | 值 |
|---|---|
| 路径 | `/Users/m4/GitHub/designplot2026` |
| 端口 | 3939（book_plot 是 3681） |
| 入口 | `run.sh` → `run_lan.R`；`designplot.R` 是源码装载器 |
| 代码 | `R/`（app_server / app_ui / constants / core_design / parsers / sqlite_persistence），**是 book_plot 侧 4 月的旧快照** |
| **库** | `data/designplot.sqlite` —— 70 MB，**排布数据停在 2026-04-17** |
| schema | `SCHEMA_VERSION <- 2L`（book_plot 侧已到 v8） |
| pm2 | **未运行**（pm2 里只有 book-plot / soy-cross-lan） |
| 启动 | **只能手工起**（`./run.sh` 或 `Rscript run_local.R`）；仓库内的 `ecosystem.config.js` 路径已失效（指 `~/Documents/GitHub/...`，该目录不存在） |

`defaultSqlitePath()` 写死 `file.path("data", "designplot.sqlite")`，**相对路径 = 跟着 cwd 走**。

### 🚨 最大的坑：两个库互不相通（历史事实；**当前状态已变**）

> **⚠️ 本节讲的是「designplot 独立软件活着时」的历史。2026-11-29 种植功能已合并回 book_plot，
> 日常排布写的是 `field_book.sqlite`；`designplot2026` 已停更 8 个月。**
> **⇒ 现在只会在 designplot2026 里看不到 book_plot 排过的历史，是因为它被冻结了，不是因为两个库要同步。**
> 下面三条处置路线（A 改路径 / B 取消注释 / C 写迁移）是**当时**的分岔；**B 已执行**，A/C 不再需要。

book_plot 的 `field_book.sqlite`（402 MB）里有 5 个 `field_models`、30 个 `experiment_plant_runs`、359 条 `plan_runs`。
独立软件的 `designplot.sqlite`（67 MB）里**一条都没有** —— 它在拿空库从零开始。schema 也不兼容（v2 vs v8）。

⇒ **在 designplot2026 里看不到 book_plot 排过的任何历史。** 用户问「我的排布历史呢」时，先问清他在哪个 App 里问。

三条处置路线（**必须先问用户实际在用哪个 App，别擅自选**）：
- **A** 改 `defaultSqlitePath()` 指向 `field_book.sqlite` —— 历史全在，但 v2 schema 撞 v8 库有迁移/读错列风险
- **B** 取消 `app.R` 那 6 行注释，种植功能回归 book_plot —— 库天然正确，但违背当初拆分目的
- **C** 保持独立，写迁移脚本导历史表过去 —— 最干净，需 v8→v2 降级

### 把种植功能恢复回 book_plot（B 路线实操，2026-11-29 **已完成**）

用户明确「还用 field_book.sqlite」后，恢复步骤。**⚠️ 必须改三处，只改第一处不生效**：

| # | 位置 | 被改成了什么 | 恢复写回 |
|---|---|---|---|
| 1 | `app.R:49-55` | 6 行 `source("shared/designplot/*.R")` 全被 `#` 注释 | 取消 `#`（**仅加载代码**）|
| 2 | `app.R` UI 段 `# === 5. 田间种植 ===` | 只剩一行注释「已移至独立软件」 | `tabPanel("田间种植", icon = icon("seedling"), buildDesignplotUI())` |
| 3 | `app.R` server 段（约 243 行）| `# buildDesignplotServer(input, output, session)  # 已拆分至独立软件` | 取消注释 |

**只做第 1 步 → `pm2 restart` 后页面字节数一模一样、tab 根本不出现。**
`source()` 只是把函数装进内存，`navbarPage` 里没有对应 `tabPanel` 就没有入口；server 不调也就没有响应逻辑。
本轮实测：只改 source 重启后页面仍是 **164350 字节**，tab 列表无「田间种植」。三处全改后变 **199638 字节**。

**原文从 git 取，别手写：**

```bash
cd ~/GitHub/book_plot
git show 7fbf8b6^:app.R | sed -n '45,60p'                 # source 块原文
git show 7fbf8b6^:app.R | sed -n '104,112p'               # tabPanel 原文
git show 7fbf8b6^:app.R | grep -n buildDesignplotServer   # server 调用位置
```

**完整操作序列：**

```bash
cd ~/GitHub/book_plot
cp app.R app.R.bak-$(date +%Y%m%d-%H%M%S)          # ① 备份，不能省
sed -i '' '49,55s/^# source(/source(/' app.R       # ② 取消 6 行注释
# ③ 恢复 tabPanel 与 buildDesignplotServer（见上表，用 python heredoc + assert）
Rscript -e 'parse("app.R"); cat("语法OK\n")'        # ④ 验语法
pm2 restart book-plot                               # ⑤ 重启一次
```

**验收判据（别只看 pm2 online）：**

```bash
curl -s -m 20 http://localhost:3681/ -o /tmp/bp.html
wc -c /tmp/bp.html                                   # 164350（无）→ 199638（有）
grep -o 'data-value="[^"]*"' /tmp/bp.html | sort -u  # 必须出现 田间种植
grep -o "田间规划\|种植试验\|种植展示\|播种列表\|田间布局图" /tmp/bp.html | sort | uniq -c
```

5 个子 tab 全绿才算恢复成功。**库不变**：仍读 `data/field_book.sqlite`，5 个 `field_models`、30 个 `experiment_plant_runs`、359 条 `plan_runs` 都在，无需迁数据。
**别把 `designplot2026/data/designplot.sqlite` 当 book_plot 的历史** —— 那是另一个空库。

**⚠️ 工具坑：`patch` 改 `app.R` 会被分页读取卡住**

```
Failed to read file: ... was last read with offset/limit pagination (partial view).
Re-read the whole file before overwriting it.
```

本轮连试两次都被拒，用户直接问「这6行有这么难改吗」。**别硬试 patch，直接换 sed / python：**

```bash
# 多行注释块：sed 区间替换（macOS 必须带 ''）
sed -i '' '49,55s/^# source(/source(/' app.R
sed -i '' 's|^# 旧注释文字$|# 新注释文字|' app.R

# 含中文、多行结构：python heredoc + assert 防误改
python3 - <<'PY'
import io
p = "app.R"
s = io.open(p, encoding="utf-8").read()
old = '''原段落'''
new = '''新段落'''
assert old in s, "未找到目标段落"
io.open(p, "w", encoding="utf-8").write(s.replace(old, new, 1))
print("已恢复")
PY
```

**⚠️ 顺序纪律：没改文件就别重启 pm2。** 用户说「重启 PM2」时若 `app.R` 还没改成功，
正确回应是「**不用重启，文件还没改成功**」+ 说明改完再重启一次。本次用户明确说过
「我说重启PM2，如果没有必要就不用重启」。**重启只做一次，且必须在验过语法之后。**

### 排查「某个功能/tab 不见了」的标准两步

用户说「XX 功能没有了 / 不知道什么时候没的」时，**别先翻 git log，先确认 App 到底渲染出什么**：

```bash
# ① 抓页面数 tab 名。只出来一两个 / 出来的不对 = UI 崩了或模块没被 source
curl -s -m 15 "http://localhost:3681/" -o /tmp/p.html
grep -o 'data-value="[^"]*"' /tmp/p.html | head -20

# ② 看入口有没有 source 它
grep -n "source(" app.R
```

本次实测：页面 tab 是记录本那一套（群体/单株/株行/产比…）而非设计模块 → 再 `grep source` 一眼看到注释块。
**两次调用定位，省掉翻提交历史。** 注意 `pm2 logs` 在这种情况下是**空的**，别指望它。

若确认是被注释掉，用 `git log -L <起>,<止>:app.R` 精确找出是哪次提交、什么时候关的，
别用 `git log --oneline` 肉眼翻。

## 一、问题定义（2026-11-28 实测）

用户口中的「田间规划图有好多镜像、回撤靠镜像、数据库膨胀得快」，**根因不是镜像逻辑，是"整份快照式持久化"**：

| 表 | 行数 | 体积 |
|---|---|---|
| `plan_slots` + 2 个索引 | 858,368 | **256 MB** |
| `plant_assignments` + 2 个索引 | 320,639 | **110 MB** |
| `planting_snapshots`（仅 1 行！） | 1 | **9.4 MB** |
| 真正的田地内容（`.plant`/`.sow`） | — | **< 1 MB** |

库总计 418 MB，**约 340 MB 是同一批排布反复存下的历史版本**。同一试验名最多存了 **36 版**（G-3.3 群体F3）。

> 一张 52 行的种植矩阵快照 9.4 MB —— 因为它把 `plant_assignments` 整套又抄了一份。

## 二、诊断脚本（先跑这个，别靠猜）

```bash
python3 ~/.hermes/profiles/bee/skills/book-plot-field-book/book-plot-plan-storage-slimming/scripts/plan_storage_audit.py
# 判断 plan_slots 到底可不可信（与 .plant/.sow 交叉对账，30 个已种植试验）：
python3 ~/.hermes/profiles/bee/skills/book-plot-field-book/book-plot-plan-storage-slimming/scripts/verify_slot_vs_field.py
# 阶段 1 迁移（先 cp 备份）：
Rscript ~/.hermes/profiles/bee/skills/book-plot-field-book/book-plot-plan-storage-slimming/scripts/apply_schema_v7.R
# 反推排布方向（验证 actual_direction 是否存对）：
python3 ~/.hermes/profiles/bee/skills/book-plot-field-book/book-plot-plan-storage-slimming/scripts/verify_plan_direction.py
# 纯函数探针：从左/从右是否真的生效（不开 Shiny，锁屏也能跑）：
Rscript ~/.hermes/profiles/bee/skills/book-plot-field-book/book-plot-plan-storage-slimming/scripts/probe_design_direction.R
# 恢复/检查/验收「田间种植」入口（三处改动一次做完，带备份与验收）：
python3 ~/.hermes/profiles/bee/skills/book-plot-field-book/book-plot-plan-storage-slimming/scripts/restore_designplot_entry.py --check
python3 ~/.hermes/profiles/bee/skills/book-plot-field-book/book-plot-plan-storage-slimming/scripts/restore_designplot_entry.py --apply
python3 ~/.hermes/profiles/bee/skills/book-plot-field-book/book-plot-plan-storage-slimming/scripts/restore_designplot_entry.py --verify
```

**跑 `verify_slot_vs_field.py` 是任何清理决策的第一步**——它直接回答「plan_slots 里的排布能不能信」。
2026-11-28 实测结论：**30 个已种植试验里只有 4 个与 `.sow` 一致**，其余大幅缺失（最严重丢 98%）。
详见 §六点二。

只读，输出：各表体积排行、同名试验重复版本数、空壳/半壳/疑似调试名分类、**live 中 slots=0 的 plan**（说明排布存储本身在失败）。

关键判据：
- **`experiment_plant_runs`（30 行）才是"真种了"的权威**，不是 `designplot_experiments.has_planted`（全 0，从没维护）。
- **`plant_assignments` 的行 == `plan_slots` 的行，`seq_no` 完全一致**，assignments 只是 slots + 一列材料名。→ 这是 B 方案的前提。

## 三、⚠️ `pruneOrphanPlans()` 是失效函数，别信它

`shared/designplot/sqlite_persistence.R:1471` 的 `pruneOrphanPlans()` 判据是：

```
orphan = plan_runs 里的 plan_id - (plant_assignments ∪ experiment_plant_runs 里出现过的)
```

但 `plant_assignments` 几乎给**每个** plan 都挂了记录 → **孤儿恒为 0，删不掉任何东西**。
实测：359 个 plan，孤儿 0 个。

> 教训：接手一个"现成的清理函数"时，先用 dry_run 跑一遍看它到底能找到几个目标。找到 0 个不代表库是干净的，代表**判据本身失效**。

## 四、C 方案（清理）的风险边界

分三类候选，**只有第三类能安全删**：

| 类别 | 判据 | 数量 | 能不能删 |
|---|---|---|---|
| 半壳版 | `slots=0 AND asg>0` | 156 plan / 138,938 asg | ⚠️ **不能直接删** |
| 调试残留 | 名字/id 含 `TEST`/`测试` | 36 plan | ⚠️ **大部分不能删** |
| 真空壳 | 名字含 TEST 且不在 eper | 3 plan | ✅ 可删（约 8 MB） |

### 半壳版为什么不能删

`slots=0` 意味着**排布槽位从没存成功**，`plant_assignments` 是那些试验**唯一留存的落位凭据**。删了只能靠 `.sow` 表的 X/Y 兜底。

### 「测试名」为什么不能按名字删

36 个候选里，**3 个是 `experiment_plant_runs` 正在使用的真试验**：

```
N-5.2-常规-多点测试-黄淮中南10点-20260527    ← 真试验，名字带"测试"
N-9.9-GY测试-安徽宿州-山东嘉祥-山东潍坊        ← 真试验
G-5.2-转基因-多点测试-8点20260515             ← 真试验
```

**必须按 plan_id 白名单剔除，不能按名字正则删。** 用户的多点测试试验名里就带"测试"。

另需剔除：`planting_snapshots` 里引用的 plan（2026-11-28 仅 1 个）。

## 五、B 方案：排布不存储，实时复算

### 核心事实

`plan_slots` 和 `plant_assignments` **完全冗余**——只要存「参数 + 材料清单」，两者都能从 `designPlot()` + `plant()` 现算出来。

### `designPlot()` 需要 12 个参数，`plan_runs` 只存了 7 个（且 1 个存错）

`designPlot()` 签名（`shared/designplot/core_design.R:398`）：

```r
designPlot(blocks, y, bridges, ww, w,
           protected_columns, protected_blocks,
           water_columns, lane_columns, p_a,
           design_from_left, subg)
```

| 参数 | `plan_runs` 有吗 | 备注 |
|---|---|---|
| `bridges` | ✅ `bridge_layout` | |
| `ww` | ⚠️ 没存（`cross_path_width` 在 `field_models` 不在 `plan_runs`） | |
| `w` | ✅ `row_gap` | |
| `subg` | ✅ `group_rows` | |
| `design_from_left` | ⚠️ **有列但恒为 0**（见下） | |
| `water_columns` / `lane_columns` / `protected_columns` | ❌ 只能从 `field_layout` 字符串反解 | `getWaterLane()` |
| `blocks` | ❌ 可从 `bridge_layout` 拆 | `length(modibridges(...))` |
| `y` | ❌ 可从 `field_layout` 推 | `w_c()$total_cols` |
| `protected_blocks` | ❌ **完全没存** | |
| `p_a` | ❌ **完全没存** | 不能种植地块，4 数一组 |

**结论：现有 7 列不足以复算。** `buildPersistenceMeta`（`app_server.R:195`）只收了 7 个输入。

### `design_from_left` 落库判断是错的 —— 但**列值不是全 0**（重要更正）

`app_server.R:205`（原写法）：`design_from_left = identical(input$design_from_left, "TRUE")`

UI 是 `radioButtons("design_from_left", choices=list("从左"=TRUE,"从右"=FALSE))`，
传过来的是 **logical**。实测：

```r
identical(TRUE,  "TRUE")  # FALSE
identical(FALSE, "TRUE")  # FALSE
isTRUE(TRUE)              # TRUE   ← 正确写法
```

→ 该表达式恒 `FALSE`，只要走这条路径，落库必然是 0。

**⚠️ 但不要据此断言「全库 design_from_left 永远是 0」——2026-11-28 实测库值是 `0 → 42 行 / 1 → 317 行`。**
317 个 1 是旧代码**另一条写入路径**写的（`plan_runs` 还有个未在代码里出现的 `plant_from_left` 列，12 行有值）。
**教训：推断「某列恒为 X」之前必须查库里的实际 GROUP BY 分布，不能只读一处代码就下结论。**
这个误判我当场犯过并被数据推翻——写进这里防止重犯。

修复动作（2026-11-28 已改 `app_server.R` 4 处 `identical(...)` → `isTRUE(...)`：205 / 753 / 813 / 986 / 1806 行附近）。
**但修前必须先查清还有哪条路径在写这个字段**，否则新旧两种来源混在一起，双轨对账会失去意义。

### 修 `design_from_left` 后会怎样（实测）

`designPlot(design_from_left=TRUE)` vs `=FALSE` 矩阵**不相同**：

```
从左: 第2行 → -6 -6 -9 198 197 196 195 194 193 192 191 190
从右: 第2行 → 166 167 168 ... 174 -6 -111 175
```

即「从左」的蛇形编号起点会从右端移回左端。**修完后新排的「从左」才真的是从左。**
老试验不受影响——它们落库的方向标识本来就是「从右」，读出来还是从右。

### 需要的 schema 增补（v7 已落地，2026-11-28）

v7 实际加的列比原计划多——**把 designPlot 12 参数里能直接存的都设成显式列**，别只靠字符串反解：

```sql
-- plan_runs 新增 11 列
ALTER TABLE plan_runs ADD COLUMN blocks INTEGER;          -- 区组数
ALTER TABLE plan_runs ADD COLUMN total_cols INTEGER;      -- y
ALTER TABLE plan_runs ADD COLUMN protect_cols TEXT;       -- protected_columns, 逗号分隔
ALTER TABLE plan_runs ADD COLUMN protect_blocks TEXT;     -- protected_blocks, 逗号分隔
ALTER TABLE plan_runs ADD COLUMN no_plant_params TEXT;    -- p_a 原样
ALTER TABLE plan_runs ADD COLUMN ww REAL;                 -- 横向观察道宽度
ALTER TABLE plan_runs ADD COLUMN water_cols TEXT;
ALTER TABLE plan_runs ADD COLUMN lane_cols TEXT;
ALTER TABLE plan_runs ADD COLUMN plant_start_pos TEXT;
ALTER TABLE plan_runs ADD COLUMN plant_end_pos TEXT;
ALTER TABLE plan_runs ADD COLUMN seed_list_json TEXT;     -- 材料清单冗余快照

-- 材料清单表（复算 plant_assignments 的唯一依据，比 assignments 小 1~2 个数量级）
CREATE TABLE plan_materials (
  material_id INTEGER PRIMARY KEY AUTOINCREMENT,
  plan_id TEXT NOT NULL, seq INTEGER NOT NULL,
  material_name TEXT NOT NULL, rows REAL NOT NULL,
  created_at TEXT NOT NULL,
  UNIQUE(plan_id, seq)
);
```

迁移写在 `initDesignplotDb()` 的 `if (current_ver < 7L)` 段，`SCHEMA_VERSION <- 7L`。
**迁移执行方式**：`source()` 那个 R 文件后直接调 `connectDesignplotDb()` + `initDesignplotDb()`，
不启动 Shiny（脚本见 `scripts/apply_schema_v7.R`）。迁移后必须核 4 个数字
（**基线数字会变**，2026-12-10 实测：`plan_runs` 365 / `plan_slots` 864368 / `plant_assignments` 320639 / `experiment_plant_runs` 30）+ `PRAGMA integrity_check` == ok。
**⇒ 迁移后核验前先查当前基线，别拿旧数字当判据**（数据在长，数字每次都不一样）。

> `initDesignplotDb()` 是一长串 `if (current_ver < N)`，用 patch 追加新版本段时
> **很容易把函数收尾的 `}` 吃掉**。追加后立刻 `parse()` 验语法。

### ⚠️ v7 已迁过的库，往同一版本段里加列会静默失效 —— 必须开 v8

2026-11-28 踩到：v7 迁移跑完之后才决定加 `actual_direction`，把它加在
`if (current_ver < 7L)` 段里 —— **那个段整块被跳过了，列永远加不上。**
对已经迁到 v7 的库，任何后加的列必须**新开一个版本段**：

```r
if (current_ver < 8L) {
  pr <- DBI::dbGetQuery(con, "PRAGMA table_info(plan_runs)")
  if (!("actual_direction" %in% tolower(as.character(pr$name)))) {
    DBI::dbExecute(con, "ALTER TABLE plan_runs ADD COLUMN actual_direction TEXT")
  }
  setSchemaVersion(con, 8L)
}
```

**规律：版本段一旦在某个库上执行过，就冻结了，不能再往里追加内容。** 改 schema 永远开新版本号。

### `actual_direction` —— 复算唯一可靠的方向依据（v8）

`design_from_left` 列的历史值不可信（0/1 混杂且与实际排布方向不符）。
新增 `plan_runs.actual_direction TEXT ('left'/'right')`，由**真正传进 `designPlot()` 的那个值**回写，
不取 UI 原始值。这样无论历史 bug 如何，这列永远反映排布的真实方向，是阶段 2 对账的唯一依据。

### 三阶段落地（别一把切）

1. **补 schema + 补采集**：加列加表，`buildPersistenceMeta` 存全 12 参数 + 材料清单。**行为零变化**，`plan_slots` 照旧写。
2. **双轨对账**：读取时先复算，与 `plan_slots`/`plant_assignments` 逐行比对，**100% 一致后**才切换读路径。
3. **停写 + VACUUM**：确认后停写 slots/assignments，`VACUUM` 回收，库降到约 60 MB。

> **第 2 步不可省。** 排布算错 = 田间种错位，种下去就收不回来。

**阶段 1 的实际难点**（本次踩到）：`buildPersistenceMeta`（`app_server.R:195`）定义在文件前部，
而它需要调用的 `w_c()`（738 行）/ `experimentSeedList()`（1052 行）定义在后面。
R 的 reactive 求值发生在运行时，所以**能跑**，但静态阅读会以为顺序错了。每个调用都用
`tryCatch(..., error=function(e) NULL)` 包住，任一枚举失败不至于整条落库失败。

### 旧数据怎么办

359 个旧 plan 缺 5 个参数，**无法复算**。策略：旧 plan 只读保留，新 plan 才走实时复算；或者把旧数据当"历史快照"留着，B 上线后不再增长。

## 五点五、种植撤销栈：「边种边撤」已支持，库有硬上限（2026-11-29 核实）

用户问的是**实际操作场景**：「种材料时种一点发现种错了，回撤一步再继续种」——不是抽象概念。

### 现状：已实现，且是双栈 + 持久化

| 组件 | 位置 | 说明 |
|---|---|---|
| 撤销栈 `planting_stack` | `sqlite_persistence.R` v4 起 | LIFO 逐级撤销 |
| 恢复栈 `planting_redo_stack` | v5 起 | 撤销后还能反悔回来，与撤销栈对称 |
| 内存栈 `plantingUndoStack` | `app_server.R:183` | 最近 2 次快照，刷新页面清空 |
| 界面按钮 | `app_server.R:1425` `undoExperimentPlantingUi` | 带步数提示 `tags$b(depth)` |

`capturePlantingUndoCheckpoint()`（`sqlite_persistence.R:1433`）在做种植前抓快照，
`restorePlantingUndoCheckpoint()`（1481）回滚。

### 库会不会膨胀？——会增，但封顶

```r
PLANTING_STACK_MAX_DEPTH <- 5L    # sqlite_persistence.R:1830
```
**每地块最多 5 步**，超过自动 `.truncatePlantingStack()` 删最早的（FIFO）。

checkpoint 已是 **v2 瘦身版**（注释在 1429-1432）：
- `plan_runs` / `plan_slots` / `plant_assignments` **不再打包进 checkpoint**
- 它们本就在库里持久化，restore 时按 `plan_id` 重新关联
- 每个 checkpoint 从 ~10 MB → ~50 KB，**栈体积降约 200 倍**

⇒ 单地块顶天 5 × 50 KB ≈ 250 KB；5 个地块 ≈ **1.25 MB**。

**汇报口径（别说错）**：
- ❌ 「数据库不会增大」——错，每撤销一次记一条快照
- ✅ 「不会无限增大，单地块封顶 5 步」

### 已知限制

- **连续种错超过 5 次**，最早的撤销记录会被挤掉，撤不回来。要放宽就改 `PLANTING_STACK_MAX_DEPTH`。
- 注释里写明设计意图：「试验已种下后，回撤反而危险——撤销错一步可能误删数据」，5 步是「误点立即撤销」的应急值，不是长历史。
- 有 `pruneOrphanPlans()` 之外的清理口子：`sqlite_persistence.R:1663` 附近的
  「一次性瘦身：清理持久化栈 + 恢复栈」函数，**仅在确认田间已种完、不需回撤时调用**。

## 六、`.sow` 表是坐标兜底（重要）

4 个地块各一张 `.sow`，合计 28,808 行，**按地块独立存，不挂 plan**：

```
Location | ID | Y | X | XiaoQuChangDu | GuoDaoKuanDu | HangJv | XiaoQuLiShu | XiaoQuHangShu | Number.of.slots | Number
```

`X/Y` 是完整坐标。所以 `plant_assignments` 删了，坐标照样查得到 —— 这是所有清理方案的最后一道保险。

## 六点二、`.sow` 是「完整排布」的基准 —— 实测 28/30 吻合（2026-11-28）

拿 `.sow` 的行数当基准，把 30 个已种植试验的 `designPlot()` 现算结果逐一对账：

| 指标 | 结果 |
|---|---|
| 现算 == `.sow` | **28 / 30** |
| 现算 != `.sow` | 2 / 30（都是同一个试验 `N-9.9-邱老师品系展示-20260607`，现算 40 vs `.sow` 9072） |
| **`plan_slots` == `.sow`** | **只有 4 / 30** |

**结论一：现算是可靠的定位与材料落位来源**（参数够用，能还原地里真实内容）。

**结论二（更要紧）：`plan_slots` 严重失真，不只是占空间，是错的。** 例：

```
G-9.9 河北农科院:  .sow 6448  →  plan_slots 只有 148    （丢 98%）
N-9.9 邱老师展示:  .sow 9072  →  plan_slots 只有 1008   （丢 89%）
G-3.3 群体F3:      .sow 6448  →  plan_slots 只有 276    （丢 96%）
N-3.1 群体F1:      .sow 4968  →  plan_slots 只有 2268   （丢 56%）
```

**B 方案不只是省 380 MB，是把 30 个试验里 28 个的排布从「残缺」修正为「完整」。这是净收益，汇报时要讲。**
剩下 2 个参数有问题的，**单独处理，不要并入批量复算**，否则算错还不自知。

### 判断「库里存残了」还是「当时真只种那么多」—— 三条独立证据

不能看 `plan_slots` 自己（它就是要验证的对象）。要交叉：

1. **`.plant` 表**：田地当前实际内容，偶数行是种植行，格子值 `材料名|子行号|序号`
2. **`.sow` 表**：播种明细，`Y=行号 / X=列号`，按地块存、不挂 plan
3. **`plant_assignments`**：材料落位

2026-11-28 实测 N-3.1：`plan_slots` 21 行 / `plant_assignments` 2124 条落在 row26-45，
但 `.plant` 92 行全满、`.sow` 4968 行覆盖 Y=1~46 全部。
→ **判定：存丢了，不是只种一半。** `.sow` 4968 与现算 4968 完全吻合，实锤。

> 我一开始没验证就猜「存残的那一半可能是真只种了一半」，被`.sow` `.plant` 双证据当场推翻。
> **涉及「库里数据少是不是本来就这么少」，必须查 `.sow`/`.plant`，不能猜。**

### 写复算/对账脚本时的调用前提

`extractPlanSlots()` 定义在 `sqlite_persistence.R` 里，**不在 `core_design.R`**。
脚本里只 source `constants.R` + `core_design.R` + `parsers.R` 会报
`没有"extractPlanSlots"这个函数`。**必须把 `sqlite_persistence.R` 也 source 进来。**

## 六点五、⚠️ 绝不当 ZFS/Btrfs 生产数据用：同目录下有 1.3 GB 陈旧副本

2026-11-28 实测 `data/` 目录：

```
field_book.sqlite                     418 MB   ← 活的
field_book.sqlite.bak-20261122-112224 677 MB   ← 旧的我自己之前留的
field_book.sync-conflict-2026...sqlite 675 MB   ← 同步冲突残留
```

**这 1.3 GB 副本不在 dbstat 统计里，但确实吃磁盘。** 用户问「数据库多大」时要连它们一起报，否则会得出「才 418 MB 还好」的错误结论。

清理这些副本前**必须问用户**——`.bak-` 是我自己做的备份，`sync-conflict-` 可能是另一台机器的较新版本。判断方法见 skill `book-plot-field-book`（只读区）。

## 六点六、验证排布方向/坐标时，先搞清"蛇形编号从哪一行开始"

2026-11-28 我写了一个反推方向的脚本，取 `field_row_index = 2` 看序号 1 在哪一列，
得出「`design_from_left=TRUE` 实际是从右」的结论，**并向用户报告"写入反了"**。

**这是误报。** `applySerpentineNumbering()`（`core_design.R:373`）是：

```r
for(i in rev(safeSeq(2, total_rows, 2)))   # 从【最底部】的偶数行开始往上
```

第 2 行**根本不在第一轮编号里**，取它反推方向必然错。

正确判据：**先在所有 `plan_slots` 里找出 `seq_no = 1` 那一格属于哪个 `field_row_index`，
再在该行内比较"序号 1 的列"与"最大序号的列"，前者在左 = 从左。**

实测（blocks=8/y=40 的标准参数）：
```
design_from_left = TRUE   → 序号1在列4， 最大序号33在列39  → 从左 ✓
design_from_left = FALSE  → 序号1在列36，最大序号33在列1   → 从右 ✓
```

**教训：写验证脚本时，"验证通过/不通过"的判据本身要先被验证。**
本次同一类错误犯了两次（另一次是断言 `design_from_left` 列恒为 0，没查 GROUP BY）。
**结论先落地成脚本输出、再写进汇报 —— 汇报前先自查一遍判据是否站得住。**

## 七、汇报这篇内容时的口径

用户要的是：**先给结论 + 给数字 + 几个方案各自的风险**。
- 不要一上来讲架构，先给「418 MB 里 340 MB 是重复排布」。
- 每个方案必须写清**能省多少、丢什么**。
- 拿不准的边界（比如"这个名字带 TEST 的是不是真试验"）**主动报告并否掉自己的初判**，别闷头执行。

### ⚠️ 单点事实题只给那一行，不附赠推理（2026-11-29 踩到两次）

他问「什么时候关的」→ 我答了时间线 + 两软件时间先后 + 「逻辑清楚了」+ 推测理由，他回：
> **「你说简单一点，什么时候关的。一个日期」**

再往前问「原来用的哪个库」→ 我准备列三条处置路线，他直接说：
> **「这有什么难的。原来用的哪个库，知道吗，回答知道或不知道」**

**规律：他问句里出现「一个日期」「知道或不知道」「简单一点」「就回答…」= 已经在不耐烦，下一句必须是最短答案。**

- ❌ 那一行后面接「顺便说一句」「这里有个隐患」「顺带提醒」
- ❌ 复述他的问题再答
- ❌ 给「因为 A 所以 B」的因果推导 —— 他要推导会追问
- ✅ 「**2026-10-28**」就够
- ✅ 「**知道。`data/field_book.sqlite`。**」就够

同理「要不要重启」这类操作确认：答「不用重启」+ 一句为什么（如「`app.R` 没改成，重启等于白重启」），不要给决策树。

**判断标准：他的问句结构如果是「X 是 Y 吗 / 什么时候 / 哪个 / 知不知道」，答案就不该超过 15 个字。**

### ⚠️ 长篇技术汇报时他会连续喊「简单说 / 说人话」

2026-11-28 一次会话里他说了三次（「简单说」「说人话，简单说」「简单说」），
每次都是我发了一大段带表格+代码块+多级小标题的汇报之后。

**他的意思是：别再堆证据链，给 3~5 句话的状态。** 具体做法：

- 汇报分两层：**默认只发第一层**（结论 3 句 + 下一步一个问句）。他追问再展开证明过程。
- 第一层模板：`①现在什么状态 ②有没有坏 ③下一步做什么`
- **不要**在常规进度汇报里贴 SQL 输出、字段清单、逐条对账表 —— 那些留到他说"展开""为什么"时再给。
- 长表格只在**需要他做决策**时发（比如「清哪一批」，那时表格是决策依据，不算噪音）。
- 每轮结尾必须能让他"收手"：写了「已完成 / 遗留 / 备份路径」三段就够，别再附加建议。

**判断标准：如果我这条消息需要他滚动两屏才看完，就是太长。**

### 用户在这个议题上的具体行为模式（2026-11-28 记录）

1. **他问「有没有风险吗」时，是要你实际去查，不是要你表态说没风险。**
   本次问了之后，查出 4 条真风险（含他自己的真试验会被误删），方案因此被缩范围。
   答「风险不大」而不查 = 失职。
2. **他用单字/短语回你（「.A」「好」「直接B」「好的」），要回读上下文确认指代。**
   本次「好的」到底是「只做阶段1」还是「含修 bug」，指代不明——**遇到歧义先问，别默认**。
3. **进展汇报要分「已完成 / 遗留 / 备份文件路径」三段。** 他每轮都想知道现在能不能收手。
4. **被数据推翻的判断要当场明确更正**，不要含混带过（"我上一轮的判断错了，实际是…"）。
   他专门讨厌推理错却含糊措辞。

5. **系统 prompt / 记忆里的项目状态都可能是过期的 —— 「修没修」只能 grep 现状判定。**
   2026-11-29 教训：我照 system prompt 张口就答「book_plot 的 identical(...) bug 有 5 处没修」，
   用户回「你最好再核实一下啊」，实测发现**早已修好**（app_server.R:776-779 有修复注释）。
   **凡是「某 bug 还在不在 / 某功能有没有」这类事实题，先跑一条 grep 或一条 SQL，别引用任何文档结论。**
   这类误判会被用户当场记住，且他凭记忆质疑时通常是对的。

6. **用户说「好像 / 印象中是…」「我也不太确定」时，别急着纠正他 —— 先假设他对，去实测。**
   同一会话里他说「我排布时永远是从左边往右排的，好像就没从右往左排过」，
   我第一反应是「他的直觉要被数据纠正」；结果**他描述的现象是真的，只是方向命名反了**。
   他用生活化措辞描述现象 → **现象可信，术语不可信**，去量数据再下结论。

7. **不要凭参数名推断语义。** 本次查 plan_runs 没找到 plan_left 就想说「没有」，
   实际真值是 plant_from_left + actual_direction；独立软件里又拼作 plan_left。
   **先 PRAGMA table_info 看真列名，再写查询。**

## 相关

- `book-plot-field-book` —— 项目全貌、读库规矩、`designPlot()` 纯函数跑法
- `book-plot-design-from-left-bug` —— `design_from_left` bug 的根因分析。
  **⚠️ 该 skill 是人工编写的、curator 改不动，且其内容有 2 处需更正，更正内容记在这里：**
  1. 它写「共 5 处，行号 205/750/810/983/1802」。2026-11-28 实际 grep 结果是
     **205 / 753 / 813 / 986 / 1806**。其中 **1802 那处并不是 `identical` 写法**，
     真正的第 4 处是 1806 的 `design_from_left = identical(...)`。
     **行号会漂，改前必须 `grep -n 'identical(input\$design_from_left' shared/designplot/app_server.R`，别照抄行号。**
  2. 它没说清「代码写法恒 FALSE」≠「库里的列值恒为 0」。实测 `plan_runs.design_from_left`
     是 `0 → 42 行 / 1 → 317 行`，317 个 1 来自另一条写入路径。
     **说「某列永远是 X」之前先 `GROUP BY` 查实际分布。**
  3. 缺「修好后排布真的会变」的实测数据 —— 见本 skill §五 `design_from_left` 小节。
  4. **它写「bug 至今仍在，且当年改完从未提交」—— 2026-11-29 复核：已过时，修复已提交。**
     全项目 `grep -rn 'design_from_left' --include='*.R'` 已搜不到任何
     `identical(input$design_from_left, "TRUE")`，全部改为 `isTRUE(...)`；
     `app_server.R:776-779` 留有注释「早期写成 identical(...) 恒为 FALSE，
     导致'从左/从右'永远走同一分支（2026-11-28 修复）」。
     **「这个 bug 修没修」只能用 grep 现状判定，不能引用任何 skill 里的历史结论（包括本 skill）。**
  5. **代码修好 ≠ 历史数据修好 —— 这是最容易漏的一层。**
     2026-11-29 实测 `plan_runs`：**359 行，`actual_direction` 非空 0 行（全 NULL），
     `dir_left`/`dir_right` 均为 0；库内最新排布 `created_at` 最大 = 2026-06-25。**
     `actual_direction` 是 v8（11-28）才加的列，而最后一条排布是 6-25 —— **一条老数据都没赶上。**
     ⇒ 那 359 条历史排布的真实方向**已不可从库内追溯**。`design_from_left` 列
     （1→317 / 0→42）按本文档 §五 核查结论实际都是"从右"，但库内无法自证。
     唯一出路：拿 v7 存下的完整参数**重跑 `designPlot()` 与 `.sow` 对账**（见 §六点二）。
     汇报时必须分三层讲：**算法层正常 / 代码层已修 / 数据层旧记录全脏且不可回溯**。
  6. **三层验证法（2026-11-29 一次定论，推荐照抄）**：
     用户问「某方向/参数到底生效没有」时，别只查一层，按序给三层证据 ——
     ① **算法层**：`source(constants.R)` + `source(core_design.R)` 后直接调 `designPlot()`
        两个方向各跑一次，比 `which(m==1)` 落在左半场还是右半场。
        **纯函数，不用开 Shiny、不用屏幕、锁屏也能跑** —— 这是最有价值的一点，
        用户不在电脑旁时这是唯一能自证的路径（ESP32 板子锁屏时点击输入全无效）。
        最小可跑脚本见 `scripts/probe_design_direction.R`。
     ② **代码层**：`grep -rn '<旧写法>'` 看现状是否 0 命中。
     ③ **数据层**：`GROUP BY` 查实际分布 + `actual_direction` 非空率。
     三层结论常常不一致，**不一致本身就是最有价值的发现**，绝不把某一层结论外推到全案。
  7. **用户凭直觉质疑你结论时，先假设他是对的、去实测，别先辩护。**
     本次他说「我排布时他妈永远是从左边往右排的，好像就没从右往左排过」，
     我原以为他要被纠正；实测后发现他直觉指向的现象真实存在（历史确实全按"从右"排），
     只是方向命名反了。**他描述的是田间观察到的现象，现象是真的，只是术语和代码命名不一致。**
