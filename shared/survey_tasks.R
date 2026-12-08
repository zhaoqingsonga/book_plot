# =============================================================================
# 田间调查任务持久层（Survey Tasks）
# -----------------------------------------------------------------------------
# 用途：把"要调查的东西"（哪个试验 / 哪些编号 / 哪些性状）先写进数据库，
#       田里填完后手动回写记录本表的性状列。
#
# 设计约束（都是踩过的坑，改代码前先读）：
#   1. 绝不往 *_field_records 插行。分析管线 analysis_load_trial() 读该试验的
#      全部行且不去重，插一行同一编号就会亩产双计数。回写只 UPDATE，不 INSERT。
#   2. 任务值单独存 survey_task_values。一轮调查 = 一个 survey_tasks 记录，
#      同一编号多轮的值全部保留，互不覆盖。
#   3. 试验与编号一律从三张 *_field_records 现场聚合：
#      头表（*_records）会漏试验，total_rows 也不可信。
#   4. 表结构一次做对：trait_name 存字段名，加新性状只需在白名单加一行。
# =============================================================================

# ---- 性状白名单：加新性状只改这里 ----
SURVEY_TRAIT_WHITELIST <- list(
  TianJianBeiZhu = list(display = "田间备注", type = "text", unit = "")
)

SURVEY_TRAIT_COLS <- names(SURVEY_TRAIT_WHITELIST)

# ---- 试验类型 → 田间记录表 ----
SURVEY_FIELD_TABLE_MAP <- c(
  population     = "population_field_records",
  line_selection = "line_selection_field_records",
  yield_test     = "yield_test_field_records",
  plant          = "plant_field_records"
)

SURVEY_EXP_TYPE_BY_TABLE <- c(
  population_field_records     = "population",
  line_selection_field_records = "line_selection",
  yield_test_field_records     = "yield_test",
  plant_field_records          = "plant"
)

SURVEY_DEFAULT_TRAIT <- "TianJianBeiZhu"


# =============================================================================
# 建表
# =============================================================================

#' 补列：老库缺列时补上（幂等）
ensureSurveyColumns <- function(con, table, cols) {
  if (!table %in% DBI::dbListTables(con)) return(invisible(FALSE))
  existing <- DBI::dbGetQuery(con, sprintf("PRAGMA table_info(%s)", table))$name
  for (nm in names(cols)) {
    if (!(nm %in% existing)) {
      DBI::dbExecute(con, sprintf("ALTER TABLE %s ADD COLUMN %s %s", table, nm, cols[[nm]]))
    }
  }
  invisible(TRUE)
}

#' 幂等建表：survey_tasks / survey_task_items / survey_task_values
ensureSurveyTables <- function(con) {
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS survey_tasks (
      task_id         TEXT PRIMARY KEY,
      experiment_id   TEXT NOT NULL,
      experiment_name TEXT,
      experiment_type TEXT NOT NULL,
      place           TEXT,
      stage           TEXT,
      survey_date     TEXT NOT NULL,
      trait_names     TEXT NOT NULL,
      status          TEXT DEFAULT 'open',
      note            TEXT,
      created_by      TEXT,
      created_at      TEXT NOT NULL,
      updated_at      TEXT NOT NULL
    )")

  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS survey_task_items (
      item_id       INTEGER PRIMARY KEY AUTOINCREMENT,
      task_id       TEXT NOT NULL,
      experiment_id TEXT,
      fieldid       TEXT NOT NULL,
      code          TEXT,
      name          TEXT,
      stageid       TEXT,
      rp            TEXT,
      place         TEXT,
      status        TEXT DEFAULT 'pending',
      created_at    TEXT NOT NULL,
      updated_at    TEXT NOT NULL,
      UNIQUE(task_id, fieldid)
    )")

  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS survey_task_values (
      value_id   INTEGER PRIMARY KEY AUTOINCREMENT,
      task_id    TEXT NOT NULL,
      fieldid    TEXT NOT NULL,
      trait_name TEXT NOT NULL,
      value_text TEXT,
      survey_date TEXT NOT NULL,
      created_at TEXT NOT NULL,
      updated_at TEXT NOT NULL,
      UNIQUE(task_id, fieldid, trait_name)
    )")

  # 存量库补列（老版本建的表没有 experiment_id）
  ensureSurveyColumns(con, "survey_tasks", c(experiment_name = "TEXT", place = "TEXT",
                                             stage = "TEXT", note = "TEXT", created_by = "TEXT"))
  ensureSurveyColumns(con, "survey_task_items", c(experiment_id = "TEXT"))
  ensureSurveyColumns(con, "survey_task_values", c(survey_date = "TEXT"))

  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_survey_tasks_exp ON survey_tasks(experiment_id)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_survey_items_task ON survey_task_items(task_id)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_survey_values_task ON survey_task_values(task_id)")

  invisible(TRUE)
}

#' 打开调查任务专用连接（建表 + 幂等）
openSurveyDb <- function(db_path = defaultDbPath()) {
  con <- connectDb(db_path)
  initDb(con)
  ensureSurveyTables(con)
  con
}

#' 查询助手：没有占位符时不要传空 params（RSQLite 会报 "Query does not require parameters"）
survey_query <- function(con, sql, params = NULL) {
  if (is.null(params) || length(params) == 0) return(DBI::dbGetQuery(con, sql))
  DBI::dbGetQuery(con, sql, params = params)
}


# =============================================================================
# 小工具
# =============================================================================

#' 编号归一化：库里存的是 "1.0" 这种文本，统一成 "1"
normalizeSurveyCode <- function(code) {
  code <- trimws(as.character(code))
  code[is.na(code) | code == ""] <- NA_character_
  num <- suppressWarnings(as.numeric(code))
  is_int <- !is.na(num) & is.finite(num) & num == floor(num)
  code[is_int] <- as.character(as.integer(num[is_int]))
  code
}

#' 解析编号表达式："1-16,20" → c("1","2",...,"16","20")
parseCodeSpec <- function(spec) {
  if (is.null(spec)) return(character(0))
  parts <- unlist(strsplit(as.character(spec), "[,，;；[:space:]]+"))
  parts <- parts[nzchar(trimws(parts))]
  if (length(parts) == 0) return(character(0))

  codes <- character(0)
  for (p in parts) {
    p <- trimws(p)
    if (grepl("^[0-9]+[-~][0-9]+$", p)) {
      rng <- as.integer(strsplit(p, "[-~]")[[1]])
      if (rng[1] > rng[2]) stop(sprintf("编号区间方向反了：%s", p))
      codes <- c(codes, as.character(seq(rng[1], rng[2])))
    } else {
      codes <- c(codes, normalizeSurveyCode(p))
    }
  }
  unique(codes[nzchar(codes)])
}

#' 显示用：备注后面跟调查日期
fmtSurveyNote <- function(text, date) {
  if (is.null(text) || is.na(text) || !nzchar(trimws(text))) return("")
  paste0(trimws(text), "（", date, "）")
}

#' 落库用：每轮一行 "[日期] 内容"
surveyNoteLine <- function(date, text) {
  paste0("[", date, "] ", trimws(text))
}

#' 从 "[2026-12-08] xxx" 里取日期，不是这个格式返回 NA
surveyNoteLineDate <- function(line) {
  m <- regmatches(line, regexec("^\\[([0-9]{4}-[0-9]{2}-[0-9]{2})\\]", line))[[1]]
  if (length(m) < 2) return(NA_character_)
  m[2]
}

#' 把新一轮的备注并进旧文本：旧文本里属于本工具的轮次行替换掉，手写内容保留
mergeSurveyNoteText <- function(old_value, lines) {
  old_lines <- character(0)
  if (!is.null(old_value) && !is.na(old_value) && nzchar(trimws(old_value))) {
    old_lines <- trimws(strsplit(old_value, "\n", fixed = TRUE)[[1]])
    old_lines <- old_lines[nzchar(old_lines)]
  }
  lines <- lines[!is.na(lines) & nzchar(trimws(lines))]

  our_dates <- vapply(lines, surveyNoteLineDate, character(1), USE.NAMES = FALSE)
  is_ours <- vapply(old_lines, function(l) {
    d <- surveyNoteLineDate(l)
    !is.na(d) && d %in% our_dates
  }, logical(1), USE.NAMES = FALSE)

  out <- c(old_lines[!is_ours], lines)
  if (length(out) == 0) return("")
  paste(out, collapse = "\n")
}

#' 生成唯一 task_id：SFT_20261208093000_a1b2
generateSurveyTaskId <- function(con = NULL) {
  for (i in seq_len(20)) {
    suffix <- paste(sample(c(0:9, letters[1:6]), 4, replace = TRUE), collapse = "")
    id <- sprintf("SFT_%s_%s", format(Sys.time(), "%Y%m%d%H%M%S"), suffix)
    if (is.null(con)) return(id)
    hit <- DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM survey_tasks WHERE task_id = ?",
                           params = list(id))$n[1]
    if (hit == 0) return(id)
  }
  stop("无法生成唯一 task_id，请重试")
}


# =============================================================================
# 试验与编号
# =============================================================================

#' 找到某个试验落在哪张田间记录表
resolveSurveyTable <- function(con, experiment_id) {
  hits <- character(0)
  for (tbl in unname(SURVEY_FIELD_TABLE_MAP)) {
    if (!tbl %in% DBI::dbListTables(con)) next
    n <- DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) n FROM %s WHERE experiment_id = ?", tbl),
                         params = list(experiment_id))$n[1]
    if (n > 0) hits <- c(hits, tbl)
  }
  if (length(hits) == 0) {
    stop(sprintf("试验 %s 在任何田间记录表里都找不到记录", experiment_id))
  }
  if (length(hits) > 1) {
    stop(sprintf("试验 %s 同时存在于多张表：%s", experiment_id, paste(hits, collapse = ", ")))
  }
  tbl <- hits[1]
  list(table = tbl, experiment_type = unname(SURVEY_EXP_TYPE_BY_TABLE[[tbl]]))
}

#' 某试验的编号清单（已归一化 code，按编号数值排序）
#' @param place_filter 多点试验里同一个编号在多个地点各有一条，用地点把范围收窄
listSurveyPlotsCon <- function(con, tbl, experiment_id, place_filter = NULL) {
  where <- "experiment_id = ?"
  params <- list(experiment_id)
  if (!is.null(place_filter) && nzchar(place_filter)) {
    where <- paste(where, "AND TRIM(place) LIKE ?")
    params <- c(params, list(paste0("%", place_filter, "%")))
  }
  df <- DBI::dbGetQuery(con, sprintf(
    "SELECT fieldid, code, name, stageid, rp, place, experiment_name
       FROM %s
      WHERE %s
      ORDER BY CAST(code AS REAL), fieldid", tbl, where),
    params = params)
  if (nrow(df) == 0) return(df)
  df$code <- normalizeSurveyCode(df$code)
  df
}

#' 某试验的编号清单
listSurveyPlots <- function(experiment_id, db_path = defaultDbPath(), place_filter = NULL) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  info <- resolveSurveyTable(con, experiment_id)
  listSurveyPlotsCon(con, info$table, experiment_id, place_filter = place_filter)
}

#' 列出所有有田间记录的试验（现场 COUNT，编号数不用 total_rows）
listSurveyExperiments <- function(db_path = defaultDbPath(), place_filter = NULL,
                                  type_filter = NULL) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  types <- names(SURVEY_FIELD_TABLE_MAP)
  if (!is.null(type_filter) && nzchar(type_filter)) {
    types <- types[types %in% type_filter]
  }

  parts <- list()
  for (tp in types) {
    tbl <- SURVEY_FIELD_TABLE_MAP[[tp]]
    if (!tbl %in% DBI::dbListTables(con)) next

    where <- "WHERE experiment_id IS NOT NULL AND experiment_id != ''"
    params <- list()
    if (!is.null(place_filter) && nzchar(place_filter)) {
      where <- paste(where, "AND TRIM(place) LIKE ?")
      params <- list(paste0("%", place_filter, "%"))
    }

    q <- sprintf(
      "SELECT experiment_id,
              MAX(experiment_name) AS experiment_name,
              GROUP_CONCAT(DISTINCT TRIM(place)) AS place,
              COUNT(*) AS n_codes,
              MIN(CAST(code AS REAL)) AS min_code,
              MAX(CAST(code AS REAL)) AS max_code,
              '%s' AS experiment_type
         FROM %s
         %s
        GROUP BY experiment_id", tp, tbl, where)

    df <- survey_query(con, q, params = params)
    if (nrow(df) > 0) parts[[length(parts) + 1]] <- df
  }

  if (length(parts) == 0) {
    return(data.frame(experiment_id = character(), experiment_name = character(),
                      place = character(), n_codes = numeric(), min_code = numeric(),
                      max_code = numeric(), experiment_type = character(),
                      stringsAsFactors = FALSE))
  }
  out <- do.call(rbind, parts)
  out <- out[order(out$experiment_name, out$experiment_id), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' 按编号在清单里定位行；越界或歧义都报错，不猜
resolveCodesInPlots <- function(plots, want) {
  hit <- plots[plots$code %in% want, , drop = FALSE]
  missing <- setdiff(want, unique(hit$code))
  if (length(missing) > 0) {
    stop(sprintf("编号不在该试验里：%s", paste(missing, collapse = ", ")))
  }
  dup_codes <- unique(hit$code[duplicated(hit$code)])
  if (length(dup_codes) > 0) {
    cand <- hit[hit$code %in% dup_codes, c("code", "fieldid", "name", "rp", "place")]
    stop(sprintf("编号在试验内不唯一（多重复），请改用唯一编号指定：\n%s",
                 paste(utils::capture.output(print(cand, row.names = FALSE)), collapse = "\n")))
  }
  hit[order(suppressWarnings(as.numeric(hit$code)), hit$code, na.last = TRUE), , drop = FALSE]
}


# =============================================================================
# 任务
# =============================================================================

#' 建一轮调查任务：把"要查哪些编号"写进库
createSurveyTask <- function(experiment_id, survey_date, stage = NULL, codes = NULL,
                             all = FALSE, place_filter = NULL, trait_names = SURVEY_TRAIT_COLS,
                             note = NULL, created_by = NULL, db_path = defaultDbPath()) {
  if (is.null(survey_date) || !nzchar(trimws(as.character(survey_date)))) {
    stop("调查日期不能为空（格式 YYYY-MM-DD）")
  }
  trait_names <- unique(trimws(as.character(trait_names)))
  bad <- setdiff(trait_names, SURVEY_TRAIT_COLS)
  if (length(bad) > 0) {
    stop(sprintf("性状不在白名单里：%s（当前支持：%s）",
                 paste(bad, collapse = ", "), paste(SURVEY_TRAIT_COLS, collapse = ", ")))
  }

  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  info <- resolveSurveyTable(con, experiment_id)
  plots <- listSurveyPlotsCon(con, info$table, experiment_id, place_filter = place_filter)
  if (nrow(plots) == 0) stop(sprintf("试验 %s 没有编号记录", experiment_id))

  sel <- if (isTRUE(all)) {
    plots
  } else {
    want <- parseCodeSpec(codes)
    if (length(want) == 0) stop("请给编号（--codes）或用 --all 全选")
    resolveCodesInPlots(plots, want)
  }

  task_id <- generateSurveyTaskId(con)
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  exp_name <- unique(na.omit(plots$experiment_name))
  exp_name <- if (length(exp_name) > 0) exp_name[1] else ""
  place_vals <- unique(na.omit(plots$place))
  place_txt <- if (length(place_vals) > 0) paste(place_vals, collapse = ",") else ""
  stage_txt <- if (is.null(stage)) NA_character_ else as.character(stage)
  note_txt <- if (is.null(note)) NA_character_ else as.character(note)
  created_by_txt <- if (is.null(created_by)) NA_character_ else as.character(created_by)

  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "
      INSERT INTO survey_tasks
        (task_id, experiment_id, experiment_name, experiment_type, place, stage,
         survey_date, trait_names, status, note, created_by, created_at, updated_at)
      VALUES (?, ?, ?, ?, ?, ?, ?, ?, 'open', ?, ?, ?, ?)",
      params = list(task_id, experiment_id, exp_name, info$experiment_type, place_txt,
                    stage_txt, as.character(survey_date), paste(trait_names, collapse = ","),
                    note_txt, created_by_txt, now, now))

    for (i in seq_len(nrow(sel))) {
      DBI::dbExecute(con, "
        INSERT OR IGNORE INTO survey_task_items
          (task_id, experiment_id, fieldid, code, name, stageid, rp, place, status, created_at, updated_at)
        VALUES (?, ?, ?, ?, ?, ?, ?, ?, 'pending', ?, ?)",
        params = list(task_id, experiment_id, sel$fieldid[i], sel$code[i], sel$name[i],
                      sel$stageid[i], sel$rp[i], sel$place[i], now, now))
    }
  })

  list(task_id = task_id, experiment_id = experiment_id, experiment_name = exp_name,
       experiment_type = info$experiment_type, place = place_txt,
       survey_date = as.character(survey_date), stage = stage,
       trait_names = paste(trait_names, collapse = ","), n_items = nrow(sel))
}

#' 任务列表（含进度）
#' @param status_filter NULL=全部，"open"=进行中，"closed"=已收工
listSurveyTasks <- function(db_path = defaultDbPath(), experiment_id = NULL,
                             status_filter = NULL) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  where <- c()
  params <- list()
  if (!is.null(experiment_id) && nzchar(experiment_id)) {
    where <- c(where, "t.experiment_id = ?")
    params <- c(params, list(experiment_id))
  }
  if (!is.null(status_filter) && nzchar(status_filter) && status_filter != "all") {
    where <- c(where, "t.status = ?")
    params <- c(params, list(status_filter))
  }
  where_sql <- if (length(where) > 0) paste("WHERE", paste(where, collapse = " AND ")) else ""

  survey_query(con, sprintf("
    SELECT t.*,
           (SELECT COUNT(*) FROM survey_task_items i WHERE i.task_id = t.task_id) AS n_items,
           (SELECT COUNT(DISTINCT v.fieldid) FROM survey_task_values v WHERE v.task_id = t.task_id) AS n_filled
      FROM survey_tasks t
      %s
     ORDER BY t.created_at DESC", where_sql), params = params)
}

#' 任务是否已收工
isSurveyTaskClosed <- function(task_id, db_path = defaultDbPath()) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  st <- DBI::dbGetQuery(con, "SELECT status FROM survey_tasks WHERE task_id = ?",
                         params = list(task_id))$status[1]
  if (is.na(st)) stop(sprintf("任务 %s 不存在", task_id))
  identical(st, "closed")
}

#' 收工 / 重新打开
#'
#' 收工（closed）= 这一轮观察定稿了：
#'   - 任务状态置 closed
#'   - 还没填的编号标成 skipped（= 有意不记，不是漏了）
#'   - 之后往这个任务写值会被拦下，除非 force
#' 重新打开（open）= 反向操作，skipped 的编号退回 pending，已填的不动。
setSurveyTaskStatus <- function(task_id, status = c("open", "closed"),
                                 db_path = defaultDbPath()) {
  status <- match.arg(status)
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  task <- DBI::dbGetQuery(con, "SELECT * FROM survey_tasks WHERE task_id = ?", params = list(task_id))
  if (nrow(task) == 0) stop(sprintf("任务 %s 不存在", task_id))

  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "UPDATE survey_tasks SET status = ?, updated_at = ? WHERE task_id = ?",
                    params = list(status, now, task_id))
    if (status == "closed") {
      DBI::dbExecute(con, "
        UPDATE survey_task_items SET status = 'skipped', updated_at = ?
         WHERE task_id = ? AND status = 'pending'", params = list(now, task_id))
    } else {
      DBI::dbExecute(con, "
        UPDATE survey_task_items SET status = 'pending', updated_at = ?
         WHERE task_id = ? AND status = 'skipped'", params = list(now, task_id))
    }
  })

  items <- DBI::dbGetQuery(con, "
    SELECT status FROM survey_task_items WHERE task_id = ?", params = list(task_id))
  list(task_id = task_id, status = status, experiment_id = task$experiment_id[1],
       experiment_name = task$experiment_name[1], stage = task$stage[1],
       survey_date = task$survey_date[1],
       n_items = nrow(items),
       n_filled = sum(items$status == "filled"),
       n_skipped = sum(items$status == "skipped"),
       updated_at = now)
}

#' 任务下的编号清单
listSurveyTaskItems <- function(task_id, db_path = defaultDbPath()) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  DBI::dbGetQuery(con, "
    SELECT i.*, (SELECT COUNT(*) FROM survey_task_values v
                  WHERE v.task_id = i.task_id AND v.fieldid = i.fieldid) AS n_values
      FROM survey_task_items i
     WHERE i.task_id = ?
     ORDER BY CAST(i.code AS REAL), i.fieldid", params = list(task_id))
}

#' 任务下已填的值（长表）
getSurveyTaskValues <- function(task_id, db_path = defaultDbPath()) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  DBI::dbGetQuery(con, "
    SELECT v.task_id, v.fieldid, i.code, i.name, v.trait_name, v.value_text, v.survey_date,
           t.stage, t.experiment_id, t.experiment_name
      FROM survey_task_values v
      JOIN survey_task_items i ON i.task_id = v.task_id AND i.fieldid = v.fieldid
      JOIN survey_tasks t ON t.task_id = v.task_id
     WHERE v.task_id = ?
     ORDER BY CAST(i.code AS REAL), v.survey_date", params = list(task_id))
}

#' 写值：notes 需要 value_text 列，加 code 或 fieldid 列定位编号
#' @param force 任务已收工时是否仍然写入（默认拦下）
addSurveyNotes <- function(task_id, notes, db_path = defaultDbPath(),
                           trait_name = SURVEY_DEFAULT_TRAIT, force = FALSE) {
  if (!"value_text" %in% names(notes)) stop("notes 需要 value_text 列")
  if (!trait_name %in% SURVEY_TRAIT_COLS) {
    stop(sprintf("性状不在白名单里：%s", trait_name))
  }

  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  task <- DBI::dbGetQuery(con, "SELECT * FROM survey_tasks WHERE task_id = ?", params = list(task_id))
  if (nrow(task) == 0) stop(sprintf("任务 %s 不存在", task_id))
  if (identical(task$status[1], "closed") && !isTRUE(force)) {
    stop(sprintf("任务 %s 已于 %s 收工，不能再改；确实要改请加 --force（或先 --reopen-task）",
                 task_id, task$updated_at[1]))
  }
  items <- DBI::dbGetQuery(con, "SELECT * FROM survey_task_items WHERE task_id = ?", params = list(task_id))
  if (nrow(items) == 0) stop(sprintf("任务 %s 没有编号", task_id))

  if (!"fieldid" %in% names(notes)) {
    if (!"code" %in% names(notes)) stop("notes 需要 code 或 fieldid 列")
    codes <- normalizeSurveyCode(notes$code)
    if (any(duplicated(items$code))) {
      stop("本任务内编号不唯一，请改用 fieldid 列定位")
    }
    idx <- match(codes, items$code)
    if (any(is.na(idx))) {
      stop(sprintf("编号不在本任务里：%s", paste(unique(codes[is.na(idx)]), collapse = ", ")))
    }
    notes$fieldid <- items$fieldid[idx]
  }

  survey_date <- task$survey_date[1]
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  DBI::dbWithTransaction(con, {
    for (i in seq_len(nrow(notes))) {
      fid <- as.character(notes$fieldid[i])
      if (is.na(fid) || !nzchar(fid)) next
      val <- notes$value_text[i]
      if (is.na(val) || !nzchar(trimws(val))) {
        # 空值 = 清掉本轮这个编号的记录
        DBI::dbExecute(con, "
          DELETE FROM survey_task_values
           WHERE task_id = ? AND fieldid = ? AND trait_name = ?",
          params = list(task_id, fid, trait_name))
        next
      }
      DBI::dbExecute(con, "
        INSERT OR REPLACE INTO survey_task_values
          (task_id, fieldid, trait_name, value_text, survey_date, created_at, updated_at)
        VALUES (?, ?, ?, ?, ?, ?, ?)",
        params = list(task_id, fid, trait_name, trimws(val), survey_date, now, now))
      DBI::dbExecute(con, "
        UPDATE survey_task_items SET status = 'filled', updated_at = ?
         WHERE task_id = ? AND fieldid = ?", params = list(now, task_id, fid))
    }
  })

  list(task_id = task_id, written = nrow(notes))
}


# =============================================================================
# 合并与回写
# =============================================================================

#' 把一个试验下（可选限定某个 task）的各轮备注合并成最终文本
#' 范围 = 该试验的任务条目（不是整张记录本表），所以只会看到"被调查过的编号"
#' @return data.frame(fieldid, code, name, old_value, new_value, n_rounds)
mergeSurveyNotes <- function(experiment_id, db_path = defaultDbPath(), task_id = NULL) {
  empty <- function() data.frame(fieldid = character(), code = character(), name = character(),
                                 old_value = character(), new_value = character(),
                                 n_rounds = numeric(), stringsAsFactors = FALSE)

  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  info <- resolveSurveyTable(con, experiment_id)

  # 范围：任务条目
  q_items <- "SELECT DISTINCT i.fieldid, i.code, i.name
                FROM survey_task_items i
                JOIN survey_tasks t ON t.task_id = i.task_id
               WHERE t.experiment_id = ?"
  params_items <- list(experiment_id)
  if (!is.null(task_id) && nzchar(task_id)) {
    q_items <- paste(q_items, "AND i.task_id = ?")
    params_items <- c(params_items, list(task_id))
  }
  items <- survey_query(con, q_items, params = params_items)
  if (nrow(items) == 0) return(empty())
  items$code <- normalizeSurveyCode(items$code)

  # 旧值：记录本表里现存的备注
  src <- DBI::dbGetQuery(con, sprintf(
    "SELECT fieldid, COALESCE(%s, '') AS old_value FROM %s WHERE experiment_id = ?",
    SURVEY_DEFAULT_TRAIT, info$table), params = list(experiment_id))
  old_map <- setNames(src$old_value, src$fieldid)

  # 各轮的值
  q_vals <- "SELECT v.value_id, v.fieldid, v.trait_name, v.value_text, v.survey_date
               FROM survey_task_values v
               JOIN survey_tasks t ON t.task_id = v.task_id
              WHERE t.experiment_id = ?"
  params_vals <- list(experiment_id)
  if (!is.null(task_id) && nzchar(task_id)) {
    q_vals <- paste(q_vals, "AND v.task_id = ?")
    params_vals <- c(params_vals, list(task_id))
  }
  vals <- survey_query(con, q_vals, params = params_vals)
  if (nrow(vals) > 0) {
    # 同一天多轮时用 value_id 做 tiebreaker，保证回写顺序稳定（按写入先后）
    vals <- vals[order(vals$fieldid, vals$survey_date, vals$value_id), , drop = FALSE]
  }

  rows <- lapply(seq_len(nrow(items)), function(i) {
    fid <- items$fieldid[i]
    mine <- vals[vals$fieldid == fid, , drop = FALSE]
    lines <- character(0)
    if (nrow(mine) > 0) {
      lines <- vapply(seq_len(nrow(mine)), function(k) {
        surveyNoteLine(mine$survey_date[k], mine$value_text[k])
      }, character(1))
    }
    old <- if (fid %in% names(old_map)) unname(old_map[fid]) else ""
    list(fieldid = fid, code = items$code[i], name = items$name[i],
         old_value = old,
         new_value = mergeSurveyNoteText(old, lines),
         n_rounds = nrow(mine))
  })

  out <- data.frame(
    fieldid   = vapply(rows, function(r) r$fieldid, character(1)),
    code      = vapply(rows, function(r) r$code, character(1)),
    name      = vapply(rows, function(r) r$name, character(1)),
    old_value = vapply(rows, function(r) r$old_value, character(1)),
    new_value = vapply(rows, function(r) r$new_value, character(1)),
    n_rounds  = vapply(rows, function(r) r$n_rounds, numeric(1)),
    stringsAsFactors = FALSE
  )
  out <- out[order(suppressWarnings(as.numeric(out$code)), out$code, na.last = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' 回写预览（只读）
previewSurveyWriteBack <- function(experiment_id, db_path = defaultDbPath(), task_id = NULL) {
  mergeSurveyNotes(experiment_id, db_path = db_path, task_id = task_id)
}

#' 回写记录本：只 UPDATE，不 INSERT
writeBackSurveyNotes <- function(experiment_id, db_path = defaultDbPath(), task_id = NULL) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  info <- resolveSurveyTable(con, experiment_id)
  merged <- mergeSurveyNotes(experiment_id, db_path = db_path, task_id = task_id)

  changed <- merged[!nzchar(merged$old_value) & nzchar(merged$new_value), , drop = FALSE]
  changed <- rbind(changed, merged[nzchar(merged$old_value) & merged$old_value != merged$new_value, , drop = FALSE])
  changed <- changed[nzchar(changed$new_value), , drop = FALSE]

  updated <- 0
  if (nrow(changed) > 0) {
    DBI::dbWithTransaction(con, {
      for (i in seq_len(nrow(changed))) {
        DBI::dbExecute(con, sprintf(
          "UPDATE %s SET %s = ? WHERE fieldid = ? AND experiment_id = ?",
          info$table, SURVEY_DEFAULT_TRAIT),
          params = list(changed$new_value[i], changed$fieldid[i], experiment_id))
      }
    })
    # UPDATE 定位键是 fieldid + experiment_id（两者都唯一），每行正好命中 1 条
    updated <- nrow(changed)
  }

  list(experiment_id = experiment_id, table = info$table, updated = updated,
       unchanged = nrow(merged) - nrow(changed), total = nrow(merged))
}

#' 删除任务（连带删条目和值）
#' @param force 任务已收工时是否仍然删除（默认拦下）
deleteSurveyTask <- function(task_id, db_path = defaultDbPath(), force = FALSE) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  task <- DBI::dbGetQuery(con, "SELECT status FROM survey_tasks WHERE task_id = ?", params = list(task_id))
  if (nrow(task) == 0) stop(sprintf("任务 %s 不存在", task_id))
  if (identical(task$status[1], "closed") && !isTRUE(force)) {
    stop(sprintf("任务 %s 已收工，删除要显式加 --force", task_id))
  }

  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "DELETE FROM survey_task_values WHERE task_id = ?", params = list(task_id))
    DBI::dbExecute(con, "DELETE FROM survey_task_items WHERE task_id = ?", params = list(task_id))
    DBI::dbExecute(con, "DELETE FROM survey_tasks WHERE task_id = ?", params = list(task_id))
  })
  invisible(TRUE)
}
