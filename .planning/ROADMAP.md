# ROADMAP.md

## Phase 1 — 两级面板核心功能
**目标**：左侧试验列表 + 右侧田间记录 + 查看 + 删除

### 步骤
1. 修改 `mod_experiments.R`：两级面板 UI（fluidRow 左右分栏）
2. 实现 `filtered_experiments` 聚合查询（按 experiment_id 分组）
3. 实现右侧 `field_records_for_experiment` 查询
4. 实现行选择逻辑（左侧选试验 → 右侧刷新）
5. 实现查看明细弹窗（显示完整字段）
6. 实现删除（整个试验）
7. 语法验证 + 功能测试

## Phase 2 — 编辑与导出
- 田间记录编辑
- CSV/Excel 导出

## Phase 3 — 试验创建入口
- 从上游 data upload 自动创建试验记录

## Phase 4 — 田间调查任务（命令行版 · 单性状模板）
**目标**：选试验 + 选编号 + 选性状 → 把"要调查的东西"预置进数据库；多轮值全保留；手动+预览回写记录本
**详细方案**：[`phases/02-field-survey-tasks/03-PLAN.md`](phases/02-field-survey-tasks/03-PLAN.md)

### 步骤
1. `shared/survey_tasks.R`：survey_tasks / survey_task_items / survey_task_values 三表 + CRUD
2. `shared/db_persistence.R`：`initDb()` 接入幂等建表
3. `tests/test_survey_tasks.R`：testthat 用例（临时库副本，TDD）
4. `scripts/survey_task.R`：CLI（list-exps / list-plots / new / add-note / list-tasks / show / export / import / preview-writeback / writeback）
5. 本版只做 `TianJianBeiZhu`（田间备注）一个性状，作为通用模板；其余性状后补
6. 端到端验证：`analyze_trial.R` 数字不变（回写只 UPDATE 不 INSERT）

### 后续（暂不排期）
- Shiny UI「田间调查」页
- 扩到第 2 个性状，验证模板可复制

## Phase 5 — 田间调查 UI（电脑端）
**目标**：把 CLI 能力做成 Shiny 页面（填值 + ★ 标记、好材料榜、回写预览）
**详细方案**：[`phases/03-field-survey-ui/03-PLAN.md`](phases/03-field-survey-ui/03-PLAN.md)

### 步骤
1. **Phase A（先修格式）**：写回格式改报告管线认的 `MM-DD｜正文` + `；` 分隔；
   合并删除规则改精确匹配（防误删手写备注）；加 `flag` / `prev_text` 列；迁移已有 3 条
2. Phase B：CLI 同步 `--flag`
3. Phase C：UI 视图 1（任务列表 + 填值 + ★ 一键标记）
4. Phase D：UI 视图 2（好材料榜）+ 视图 3（回写预览）
5. Phase E：联调 + 报告时间线实测
