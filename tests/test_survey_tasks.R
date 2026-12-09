# =============================================================================
# 田间调查任务（survey_tasks）单元测试
#
# 跑法：
#   Rscript -e "testthat::test_dir('tests')"
#   Rscript tests/test_survey_tasks.R
#
# 原则：全程跑在临时库副本上，绝不碰 data/field_book.sqlite
# =============================================================================

library(testthat)
library(DBI)
library(RSQLite)

# ---- 定位项目根（test_dir 会把工作目录切到 tests/）----
find_project_root <- function(start = getwd(), max_up = 5) {
  p <- normalizePath(start, mustWork = FALSE)
  if (file.exists(file.path(p, "app.R"))) return(p)
  for (i in seq_len(max_up)) {
    p <- normalizePath(file.path(p, ".."), mustWork = FALSE)
    if (file.exists(file.path(p, "app.R"))) return(p)
  }
  normalizePath(start, mustWork = FALSE)
}
.project_root <- find_project_root()
setwd(.project_root)

suppressWarnings(suppressMessages({
  source(file.path("shared", "db_persistence.R"))
  source(file.path("shared", "survey_tasks.R"))
}))

# ---- 夹具：临时库 + 一个模拟三亚产比试验（3 个编号）----
make_test_db <- function() {
  tmp <- tempfile(fileext = ".sqlite")
  con <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  DBI::dbExecute(con, "PRAGMA journal_mode = WAL")
  initDb(con)
  ensureSurveyTables(con)

  rows <- list(
    c("YIELD_TEST_001", "测试-三亚-产比", "f001", "g001", "S001", "材料A", "1.0", "1", "海南三亚"),
    c("YIELD_TEST_001", "测试-三亚-产比", "f002", "g002", "S002", "材料B", "2.0", "1", "海南三亚"),
    c("YIELD_TEST_001", "测试-三亚-产比", "f003", "g003", "S003", "材料C", "3.0", "1", "海南三亚")
  )
  for (r in rows) {
    DBI::dbExecute(con, "
      INSERT INTO yield_test_field_records
        (experiment_id, experiment_name, fieldid, id, stageid, name, code, rp, place, created_at)
      VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
      params = list(r[1], r[2], r[3], r[4], r[5], r[6], r[7], r[8], r[9],
                    "2026-12-08 00:00:00"))
  }
  # 另一个试验，验证回写不串号
  DBI::dbExecute(con, "
    INSERT INTO yield_test_field_records
      (experiment_id, experiment_name, fieldid, id, stageid, name, code, rp, place, created_at)
    VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    params = list("YIELD_TEST_002", "别的试验", "f999", "g999", "S999",
                  "别家材料", "1.0", "1", "海南三亚", "2026-12-08 00:00:00"))

  DBI::dbDisconnect(con)
  tmp
}

# ---- 读某个试验的备注列（用于"库没动"这类断言）----
read_note_col <- function(db, experiment_id) {
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbGetQuery(con,
    "SELECT fieldid, COALESCE(TianJianBeiZhu,'') AS v
       FROM yield_test_field_records WHERE experiment_id = ?",
    params = list(experiment_id))
}

read_note_of <- function(db, fieldid) {
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbGetQuery(con, "SELECT COALESCE(TianJianBeiZhu,'') v FROM yield_test_field_records WHERE fieldid = ?",
                  params = list(fieldid))$v[1]
}

test_that("建表幂等：重复调用不报错且表存在", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  expect_silent(ensureSurveyTables(con))
  expect_silent(ensureSurveyTables(con))
  tbls <- DBI::dbListTables(con)
  expect_true(all(c("survey_tasks", "survey_task_items", "survey_task_values") %in% tbls))
  DBI::dbDisconnect(con)
})

test_that("编号归一化：'1.0' -> '1'，空值 -> NA", {
  expect_equal(normalizeSurveyCode(c("1.0", " 2.0 ", "", NA, "12.0")),
               c("1", "2", NA, NA, "12"))
})

test_that("编号表达式解析：区间 + 单个 + 中文逗号", {
  expect_equal(parseCodeSpec("1-3"), c("1", "2", "3"))
  expect_equal(parseCodeSpec("1-2,5"), c("1", "2", "5"))
  expect_equal(parseCodeSpec("1，2；5"), c("1", "2", "5"))
  expect_equal(parseCodeSpec(""), character(0))
})

test_that("试验列表：从田间记录表现场聚合，编号数真实", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  exps <- listSurveyExperiments(db, place_filter = "三亚")
  expect_equal(nrow(exps), 2)
  y1 <- exps[exps$experiment_id == "YIELD_TEST_001", ]
  expect_equal(y1$n_codes, 3)
  expect_equal(y1$experiment_name, "测试-三亚-产比")
  expect_true("海南三亚" %in% y1$place)
  expect_equal(y1$experiment_type, "yield_test")
})

test_that("编号清单：code 归一化、按数值排序", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  plots <- listSurveyPlots("YIELD_TEST_001", db)
  expect_equal(nrow(plots), 3)
  expect_equal(plots$code, c("1", "2", "3"))
  expect_equal(plots$name, c("材料A", "材料B", "材料C"))
})

test_that("建任务：写 tasks 1 行、items N 行，item 与源记录对得上", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  res <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", stage = "花期",
                          codes = "1-2", db_path = db)
  expect_equal(res$n_items, 2)
  expect_true(nzchar(res$task_id))

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_tasks")$n, 1)
  items <- DBI::dbGetQuery(con, "SELECT * FROM survey_task_items WHERE task_id = ?",
                           params = list(res$task_id))
  expect_equal(nrow(items), 2)
  expect_equal(sort(items$fieldid), c("f001", "f002"))
  expect_equal(sort(items$code), c("1", "2"))
  expect_equal(items$experiment_id[1], "YIELD_TEST_001")
  DBI::dbDisconnect(con)
})

test_that("建任务：编号越界要报错并点名", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  expect_error(
    createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1,99", db_path = db),
    "99"
  )
})

test_that("建任务：日期不能为空、性状必须过白名单", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  expect_error(createSurveyTask("YIELD_TEST_001", survey_date = "", codes = "1", db_path = db))
  expect_error(
    createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1",
                     trait_names = "MuChan", db_path = db),
    "MuChan"
  )
})

test_that("写值：原始文本进 value_text，日期进 survey_date", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  task <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  addSurveyNotes(task$task_id, data.frame(code = "1", value_text = "花期整齐"),
                 db_path = db)

  vals <- getSurveyTaskValues(task$task_id, db)
  expect_equal(nrow(vals), 1)
  expect_equal(vals$value_text, "花期整齐")
  expect_equal(vals$survey_date, "2026-12-08")
  expect_equal(vals$trait_name, "TianJianBeiZhu")
})

test_that("多轮调查：同一编号多轮的值全部保留，互不覆盖", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", stage = "花期",
                          codes = "1-2", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = c("1", "2"), value_text = c("花期整齐", "花期正常")),
                 db_path = db)

  t2 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-20", stage = "成熟期",
                          codes = "1-2", db_path = db)
  addSurveyNotes(t2$task_id, data.frame(code = c("1", "2"), value_text = c("灌浆正常", "灌浆偏晚")),
                 db_path = db)

  expect_false(t1$task_id == t2$task_id)

  vals <- getSurveyTaskValues(t2$task_id, db)
  expect_equal(nrow(vals), 2)                                  # 第二轮自己的值
  all_vals <- getSurveyTaskValues(t1$task_id, db)
  expect_equal(nrow(all_vals), 2)

  # 全试验的合并视图：2 个编号，各 2 轮
  merged <- mergeSurveyNotes("YIELD_TEST_001", db)
  expect_equal(nrow(merged), 2)
  expect_equal(merged$n_rounds[1], 2)
})

test_that("合并：按日期升序，每行 [日期] 内容；重复轮次不累加", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = "1", value_text = "花期整齐"), db_path = db)
  t2 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-20", codes = "1", db_path = db)
  addSurveyNotes(t2$task_id, data.frame(code = "1", value_text = "灌浆正常"), db_path = db)

  merged <- mergeSurveyNotes("YIELD_TEST_001", db)
  expect_equal(merged$new_value[1], "12-08｜花期整齐；12-20｜灌浆正常")
  expect_equal(merged$n_rounds[1], 2)
})

test_that("回写预览：只读，不动库", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1-3", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = "1", value_text = "花期整齐"), db_path = db)

  before <- read_note_col(db, "YIELD_TEST_001")
  prev <- previewSurveyWriteBack("YIELD_TEST_001", db)
  after <- read_note_col(db, "YIELD_TEST_001")

  expect_equal(nrow(prev), 3)              # 3 个编号都出现在预览里
  expect_equal(prev$new_value[prev$code == "1"], "12-08｜花期整齐")
  expect_equal(before$v, after$v)          # 库没动
})

test_that("回写执行：只 UPDATE 目标行，行数不变，不串到别的试验", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1-2", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = "1", value_text = "花期整齐"), db_path = db)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  n_before <- DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM yield_test_field_records")$n
  DBI::dbDisconnect(con)

  res <- writeBackSurveyNotes("YIELD_TEST_001", db)
  expect_equal(res$updated, 1)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  n_after <- DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM yield_test_field_records")$n
  v1 <- DBI::dbGetQuery(con, "SELECT TianJianBeiZhu FROM yield_test_field_records WHERE fieldid='f001'")$TianJianBeiZhu
  v_other <- DBI::dbGetQuery(con, "SELECT TianJianBeiZhu FROM yield_test_field_records WHERE fieldid='f999'")$TianJianBeiZhu
  v_f002 <- DBI::dbGetQuery(con, "SELECT TianJianBeiZhu FROM yield_test_field_records WHERE fieldid='f002'")$TianJianBeiZhu
  DBI::dbDisconnect(con)

  expect_equal(n_after, n_before)                 # 没插行 → 不会双计数
  expect_equal(v1, "12-08｜花期整齐")
  expect_true(is.na(v_other) || !nzchar(v_other)) # 别的试验没被写
  expect_true(is.na(v_f002) || !nzchar(v_f002))   # 没填值的编号不写
})

test_that("回写幂等：写两次不重复累加", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = "1", value_text = "花期整齐"), db_path = db)

  writeBackSurveyNotes("YIELD_TEST_001", db)
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  first_val <- DBI::dbGetQuery(con, "SELECT TianJianBeiZhu FROM yield_test_field_records WHERE fieldid='f001'")$TianJianBeiZhu
  DBI::dbDisconnect(con)

  writeBackSurveyNotes("YIELD_TEST_001", db)
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  second_val <- DBI::dbGetQuery(con, "SELECT TianJianBeiZhu FROM yield_test_field_records WHERE fieldid='f001'")$TianJianBeiZhu
  DBI::dbDisconnect(con)

  expect_equal(first_val, "12-08｜花期整齐")
  expect_equal(second_val, first_val)
})

test_that("回写保留原有手写备注", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbExecute(con, "UPDATE yield_test_field_records SET TianJianBeiZhu = '长势良好' WHERE fieldid = 'f001'")
  DBI::dbDisconnect(con)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = "1", value_text = "花期整齐"), db_path = db)
  writeBackSurveyNotes("YIELD_TEST_001", db)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  v <- DBI::dbGetQuery(con, "SELECT TianJianBeiZhu FROM yield_test_field_records WHERE fieldid='f001'")$TianJianBeiZhu
  DBI::dbDisconnect(con)

  expect_true(grepl("长势良好", v))
  expect_true(grepl("12-08｜花期整齐", v, fixed = TRUE))
})

test_that("删除任务：连带删掉条目和值", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = "1", value_text = "花期整齐"), db_path = db)

  deleteSurveyTask(t1$task_id, db)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_tasks")$n, 0)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_task_items")$n, 0)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_task_values")$n, 0)
  DBI::dbDisconnect(con)
})

test_that("显示格式：备注后面带调查日期", {
  expect_equal(fmtSurveyNote("花期整齐", "2026-12-08"), "花期整齐（2026-12-08）")
  expect_equal(surveyNoteLine("2026-12-08", "花期整齐"), "12-08｜花期整齐")
})

# ---- 任务状态：开 / 关 ----
test_that("建出来的任务是 open；收工后变 closed，重新打开变回 open", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1-2", db_path = db)
  tasks <- listSurveyTasks(db)
  expect_equal(tasks$status[tasks$task_id == t1$task_id], "open")
  expect_false(isSurveyTaskClosed(t1$task_id, db))

  res <- setSurveyTaskStatus(t1$task_id, "closed", db_path = db)
  expect_equal(res$status, "closed")
  expect_true(isSurveyTaskClosed(t1$task_id, db))

  setSurveyTaskStatus(t1$task_id, "open", db_path = db)
  expect_false(isSurveyTaskClosed(t1$task_id, db))
})

test_that("收工时未填的编号标记为 skipped；重新打开又回到 pending", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1-3", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = "1", value_text = "花期整齐"), db_path = db)

  setSurveyTaskStatus(t1$task_id, "closed", db_path = db)
  items <- listSurveyTaskItems(t1$task_id, db)
  expect_equal(items$status[items$code == "1"], "filled")
  expect_equal(items$status[items$code == "2"], "skipped")
  expect_equal(items$status[items$code == "3"], "skipped")

  setSurveyTaskStatus(t1$task_id, "open", db_path = db)
  items <- listSurveyTaskItems(t1$task_id, db)
  expect_equal(items$status[items$code == "1"], "filled")
  expect_equal(items$status[items$code == "2"], "pending")
})

test_that("收工不改变进度（2/3 仍是 2/3）", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1-3", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = c("1", "3"), value_text = c("好", "好")), db_path = db)
  before <- listSurveyTasks(db)
  setSurveyTaskStatus(t1$task_id, "closed", db_path = db)
  after <- listSurveyTasks(db)
  row_before <- before[before$task_id == t1$task_id, ]
  row_after <- after[after$task_id == t1$task_id, ]
  expect_equal(row_after$n_filled, row_before$n_filled)
  expect_equal(row_after$n_items, row_before$n_items)
})

test_that("已收工的任务不能再写值，除非 force", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1-2", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = "1", value_text = "花期整齐"), db_path = db)
  setSurveyTaskStatus(t1$task_id, "closed", db_path = db)

  expect_error(
    addSurveyNotes(t1$task_id, data.frame(code = "2", value_text = "补记"), db_path = db),
    "收工|force"
  )

  res <- addSurveyNotes(t1$task_id, data.frame(code = "2", value_text = "补记"),
                        db_path = db, force = TRUE)
  expect_equal(res$written, 1)
  vals <- getSurveyTaskValues(t1$task_id, db)
  expect_equal(nrow(vals), 2)
})

test_that("删除任务：连带删掉条目、值和维度", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1-2", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = "1", value_text = "表现好"), db_path = db)
  setSurveyItemFlag(t1$task_id, "f001", TRUE, db_path = db)
  setSurveyItemTags(t1$task_id, "f001",
                    data.frame(dim = "熟期", dim_value = "早", stringsAsFactors = FALSE),
                    db_path = db)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_task_tags")$n, 2)
  DBI::dbDisconnect(con)

  deleteSurveyTask(t1$task_id, db)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_tasks")$n, 0)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_task_items")$n, 0)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_task_values")$n, 0)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_task_tags")$n, 0)
  DBI::dbDisconnect(con)
})

test_that("已收工的任务删除时需要 force", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  setSurveyTaskStatus(t1$task_id, "closed", db_path = db)

  expect_error(deleteSurveyTask(t1$task_id, db), "收工|force")
  expect_silent(deleteSurveyTask(t1$task_id, db, force = TRUE))

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_tasks")$n, 0)
  DBI::dbDisconnect(con)
})

test_that("撤销任务：只摘本轮写过的行，手写备注保留，预览不写库", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbExecute(con, "UPDATE yield_test_field_records SET TianJianBeiZhu = '9-10｜手写老备注' WHERE fieldid = 'f001'")
  DBI::dbDisconnect(con)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1-2", db_path = db)
  addSurveyNotes(t1$task_id,
                 data.frame(code = c("1", "2"), value_text = c("花期整齐", "花期整齐")),
                 db_path = db)
  writeBackSurveyNotes("YIELD_TEST_001", db)
  expect_equal(read_note_of(db, "f001"), "9-10｜手写老备注；12-08｜花期整齐")
  expect_equal(read_note_of(db, "f002"), "12-08｜花期整齐")

  # 预览：算出要摘 2 行，但库不动、任务还在
  p <- undoSurveyTask(t1$task_id, db, preview = TRUE)
  expect_true(p$preview)
  expect_equal(p$n_removed, 2)
  expect_equal(p$changes$new_value[p$changes$fieldid == "f001"], "9-10｜手写老备注")
  expect_equal(read_note_of(db, "f001"), "9-10｜手写老备注；12-08｜花期整齐")
  expect_equal(nrow(listSurveyTasks(db)), 1)

  # 执行：账本只摘我们的行，任务/条目/值全删
  r <- undoSurveyTask(t1$task_id, db)
  expect_false(r$preview)
  expect_equal(r$n_removed, 2)
  expect_equal(read_note_of(db, "f001"), "9-10｜手写老备注")
  expect_equal(read_note_of(db, "f002"), "")

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_tasks")$n, 0)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_task_items")$n, 0)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_task_values")$n, 0)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_task_tags")$n, 0)
  DBI::dbDisconnect(con)
})

test_that("撤销任务：账本行被手改过就对不上，不误删", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = "1", value_text = "花期整齐"), db_path = db)
  writeBackSurveyNotes("YIELD_TEST_001", db)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbExecute(con, "UPDATE yield_test_field_records SET TianJianBeiZhu = '12-08｜花期整齐（手改）' WHERE fieldid = 'f001'")
  DBI::dbDisconnect(con)

  r <- undoSurveyTask(t1$task_id, db)
  expect_equal(r$n_removed, 0)
  expect_equal(read_note_of(db, "f001"), "12-08｜花期整齐（手改）")
  expect_equal(nrow(listSurveyTasks(db)), 0)
})

test_that("撤销已收工的任务需要 force", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  setSurveyTaskStatus(t1$task_id, "closed", db_path = db)

  expect_error(undoSurveyTask(t1$task_id, db), "收工|force")
  expect_silent(undoSurveyTask(t1$task_id, db, force = TRUE, preview = TRUE))
  expect_silent(undoSurveyTask(t1$task_id, db, force = TRUE))
})

test_that("按状态筛任务", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  t2 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-20", codes = "2", db_path = db)
  setSurveyTaskStatus(t2$task_id, "closed", db_path = db)

  open_tasks <- listSurveyTasks(db, status_filter = "open")
  expect_equal(nrow(open_tasks), 1)
  expect_equal(open_tasks$task_id, t1$task_id)

  closed_tasks <- listSurveyTasks(db, status_filter = "closed")
  expect_equal(nrow(closed_tasks), 1)
  expect_equal(closed_tasks$task_id, t2$task_id)

  expect_equal(nrow(listSurveyTasks(db)), 2)
})

# ---- 多点试验：同一编号在多个地点各一条 ----
make_multisite_db <- function() {
  db <- make_test_db()
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  for (r in list(c("f001", "1.0", "材料A"), c("f002", "2.0", "材料B"))) {
    DBI::dbExecute(con, "
      INSERT INTO yield_test_field_records
        (experiment_id, experiment_name, fieldid, id, stageid, name, code, rp, place, created_at)
      VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
      params = list("YIELD_TEST_001", "测试-三亚-产比", paste0("x_", r[1]), paste0("y_", r[1]),
                    "S1", r[3], r[2], "1", "海南陵水", "2026-12-08 00:00:00"))
  }
  DBI::dbDisconnect(con)
  db
}

test_that("多点试验：不指定地点时编号不唯一，要报错并列候选", {
  db <- make_multisite_db()
  on.exit(unlink(db), add = TRUE)

  expect_error(
    createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db),
    "不唯一"
  )
})

test_that("多点试验：按地点过滤后编号唯一，能正常建任务和回写", {
  db <- make_multisite_db()
  on.exit(unlink(db), add = TRUE)

  plots <- listSurveyPlots("YIELD_TEST_001", db, place_filter = "陵水")
  expect_equal(nrow(plots), 2)
  expect_true(all(plots$place == "海南陵水"))

  task <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1",
                           place_filter = "陵水", db_path = db)
  expect_equal(task$n_items, 1)

  addSurveyNotes(task$task_id, data.frame(code = "1", value_text = "花期整齐"), db_path = db)
  res <- writeBackSurveyNotes("YIELD_TEST_001", db)
  expect_equal(res$updated, 1)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  v_x <- DBI::dbGetQuery(con, "SELECT TianJianBeiZhu FROM yield_test_field_records WHERE fieldid='x_f001'")$TianJianBeiZhu
  v_sanya <- DBI::dbGetQuery(con, "SELECT TianJianBeiZhu FROM yield_test_field_records WHERE fieldid='f001'")$TianJianBeiZhu
  DBI::dbDisconnect(con)

  expect_equal(v_x, "12-08｜花期整齐")
  expect_true(is.na(v_sanya) || !nzchar(v_sanya))  # 三亚那一行没被写
})

# ---- 结构化评价维度（survey_task_tags）----
test_that("打星：记录本里带 ⭐；取消打星后旧行被替换，不留残影", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = "1", value_text = "表现好"), db_path = db)
  setSurveyItemFlag(t1$task_id, "f001", TRUE, db_path = db)
  writeBackSurveyNotes("YIELD_TEST_001", db)
  expect_equal(read_note_of(db, "f001"), "12-08｜表现好 ⭐")

  setSurveyItemFlag(t1$task_id, "f001", FALSE, db_path = db)
  writeBackSurveyNotes("YIELD_TEST_001", db)
  v <- read_note_of(db, "f001")
  expect_equal(v, "12-08｜表现好")     # 旧的 ⭐ 行没残留
})

test_that("只打星没写正文时，用默认正文兜底（记录本里看得见）", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  setSurveyItemFlag(t1$task_id, "f001", TRUE, db_path = db)
  writeBackSurveyNotes("YIELD_TEST_001", db)
  expect_equal(read_note_of(db, "f001"), "12-08｜表现好 ⭐")
})

test_that("安全线：同日期的手写备注不会被我们抹掉", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbExecute(con, "UPDATE yield_test_field_records SET TianJianBeiZhu = '12-08｜长青' WHERE fieldid = 'f001'")
  DBI::dbDisconnect(con)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = "1", value_text = "表现好"), db_path = db)
  writeBackSurveyNotes("YIELD_TEST_001", db)

  v <- read_note_of(db, "f001")
  expect_true(grepl("12-08｜长青", v, fixed = TRUE))      # 手写的还在
  expect_true(grepl("12-08｜表现好", v, fixed = TRUE))     # 我们的也写进去了
})

test_that("一句话多件事 → 拆成多行维度，原话完整保留", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  addSurveyNotes(t1$task_id,
                 data.frame(code = "1", value_text = "熟得比较早、粒比较大、抗病性比较好"),
                 db_path = db)
  setSurveyItemTags(t1$task_id, "f001",
                    data.frame(dim = c("熟期", "粒大小", "抗性"),
                               dim_value = c("早", "大粒", "抗病好"),
                               stringsAsFactors = FALSE),
                    db_path = db)

  tags <- getSurveyItemTags(t1$task_id, "f001", db)
  expect_equal(nrow(tags), 3)
  expect_true("熟期" %in% tags$dim)
  expect_equal(tags$dim_value[tags$dim == "抗性"], "抗病好")

  vals <- getSurveyTaskValues(t1$task_id, db)
  expect_equal(vals$value_text[1], "熟得比较早、粒比较大、抗病性比较好")

  writeBackSurveyNotes("YIELD_TEST_001", db)
  expect_equal(read_note_of(db, "f001"), "12-08｜熟得比较早、粒比较大、抗病性比较好")
})

test_that("好材料榜：列出所有判为「整体评价=好」的材料", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1-2", db_path = db)
  t2 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-20", codes = "3", db_path = db)
  setSurveyItemFlag(t1$task_id, "f001", TRUE, db_path = db)
  setSurveyItemFlag(t2$task_id, "f003", TRUE, db_path = db)

  good <- listSurveyGoodMaterials(db_path = db)
  expect_equal(nrow(good), 2)
  expect_equal(sort(good$code), c("1", "3"))
  expect_true(all(good$experiment_id == "YIELD_TEST_001"))
})

test_that("维度字典可查，且能自定义新维度", {
  dims <- listSurveyDimensions()
  expect_true("熟期" %in% names(dims))
  expect_true("抗性" %in% names(dims))

  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)
  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  setSurveyItemTags(t1$task_id, "f001",
                    data.frame(dim = "结荚习性", dim_value = "有限", stringsAsFactors = FALSE),
                    db_path = db)
  tags <- getSurveyItemTags(t1$task_id, "f001", db)
  expect_equal(tags$dim, "结荚习性")
})

test_that("填值表：最新一轮原话 + 轮次数 + ★ 状态一次取全", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1-2", db_path = db)
  addSurveyNotes(t1$task_id, data.frame(code = "1", value_text = "第一轮"), db_path = db)
  setSurveyItemFlag(t1$task_id, "f001", TRUE, db_path = db)

  rows <- listSurveyTaskRows(t1$task_id, db)
  expect_equal(nrow(rows), 2)
  expect_equal(rows$code, c("1", "2"))
  expect_equal(rows$note[rows$code == "1"], "第一轮")
  expect_equal(rows$n_rounds[rows$code == "1"], 1)
  expect_equal(rows$status[rows$code == "1"], "filled")
  expect_true(as.logical(rows$is_good[rows$code == "1"]))
  expect_false(as.logical(rows$is_good[rows$code == "2"]))
  expect_true(is.na(rows$note[rows$code == "2"]))
})

test_that("覆盖式改维度：没勾的维度被删掉，★ 不受影响", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  setSurveyItemFlag(t1$task_id, "f001", TRUE, db_path = db)
  replaceSurveyItemTags(t1$task_id, "f001",
                        data.frame(dim = c("熟期", "粒大小"),
                                   dim_value = c("早", "大粒"),
                                   stringsAsFactors = FALSE),
                        db_path = db)
  expect_equal(nrow(getSurveyItemTags(t1$task_id, "f001", db)), 3)  # 含 ★

  replaceSurveyItemTags(t1$task_id, "f001",
                        data.frame(dim = "熟期", dim_value = "晚", stringsAsFactors = FALSE),
                        db_path = db)
  tags <- getSurveyItemTags(t1$task_id, "f001", db)
  expect_equal(sort(tags$dim), sort(c("整体评价", "熟期")))
  expect_equal(tags$dim_value[tags$dim == "熟期"], "晚")
  expect_equal(tags$dim_value[tags$dim == "整体评价"], "好")
})

test_that("已收工的任务不能再打星（界面与 CLI 共用这条防线）", {
  db <- make_test_db()
  on.exit(unlink(db), add = TRUE)

  t1 <- createSurveyTask("YIELD_TEST_001", survey_date = "2026-12-08", codes = "1", db_path = db)
  setSurveyTaskStatus(t1$task_id, "closed", db_path = db)
  expect_error(setSurveyItemFlag(t1$task_id, "f001", TRUE, db_path = db), "已收工")
})
