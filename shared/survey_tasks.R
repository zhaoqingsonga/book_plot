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

# ---- 结构化评价维度 ----
# 一句话常常同时说好几件事（"熟得早、粒大、抗性好"），拆成"维度 + 取值"多行，
# 原话仍然完整保留在 survey_task_values.value_text 里。
# 维度清单不是封闭的：界面可以自定义新维度，不用改表。
SURVEY_DIM_DICT <- list(
  "整体评价" = c("好", "优异材料", "一般", "重点关注"),
  "熟期"     = c("早", "中", "晚"),
  "粒大小"   = c("大粒", "小粒"),
  "抗性"     = c("抗病好", "不抗", "感病", "感虫"),
  "叶大小"   = c("大叶", "小叶"),
  "株高"     = c("高", "矮"),
  "底荚高"   = c("高", "低"),
  "株型"     = c("收敛", "松散"),
  "倒伏"     = c("无", "轻", "重")
)

SURVEY_FLAG_DIM <- "整体评价"      # ★ 对应的维度
SURVEY_FLAG_VALUE <- "好"           # ★ 对应的取值
SURVEY_STAR_SYMBOL <- " ⭐"         # 写进记录本的符号（与生产库手写备注风格统一）
SURVEY_DEFAULT_GOOD_TEXT <- "表现好" # 只打星没写正文时的默认正文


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

  # 结构化评价维度：一次说多件事 → 拆成"维度 + 取值"多行；原话仍在 values 里
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS survey_task_tags (
      tag_id     INTEGER PRIMARY KEY AUTOINCREMENT,
      task_id    TEXT NOT NULL,
      fieldid    TEXT NOT NULL,
      dim        TEXT NOT NULL,
      dim_value  TEXT,
      created_at TEXT NOT NULL,
      updated_at TEXT NOT NULL,
      UNIQUE(task_id, fieldid, dim)
    )")

  # 存量库补列（老版本建的表没有 experiment_id / prev_text）
  ensureSurveyColumns(con, "survey_tasks", c(experiment_name = "TEXT", place = "TEXT",
                                             stage = "TEXT", note = "TEXT", created_by = "TEXT"))
  ensureSurveyColumns(con, "survey_task_items", c(experiment_id = "TEXT", prev_text = "TEXT"))
  ensureSurveyColumns(con, "survey_task_values", c(survey_date = "TEXT", prev_text = "TEXT"))

  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_survey_tasks_exp ON survey_tasks(experiment_id)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_survey_items_task ON survey_task_items(task_id)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_survey_values_task ON survey_task_values(task_id)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_survey_tags_task ON survey_task_tags(task_id)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_survey_tags_dim ON survey_task_tags(dim, dim_value)")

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

#' 显示用：备注后面跟调查日期（界面展示用，不写进记录本）
fmtSurveyNote <- function(text, date) {
  if (is.null(text) || is.na(text) || !nzchar(trimws(text))) return("")
  paste0(trimws(text), "（", date, "）")
}

#' 日期标签：YYYY-MM-DD → MM-DD（试验报告「田间评价时间线」的约定）
#' 写进记录本的轮次标签用 MM-DD，结构化表 survey_date 仍存完整日期
surveyDateTag <- function(date) {
  d <- trimws(as.character(date))
  m <- regmatches(d, regexec("^([0-9]{4})-([0-9]{2})-([0-9]{2})", d))[[1]]
  if (length(m) >= 4) return(paste0(m[3], "-", m[4]))
  if (grepl("^[0-9]{2}-[0-9]{2}$", d)) return(d)
  d
}

#' 落库用：每轮一行 "MM-DD｜正文"（与报告管线和生产库既有手写备注同格式）
surveyNoteLine <- function(date, text) {
  paste0(surveyDateTag(date), "｜", trimws(text))
}

#' 从 "MM-DD｜xxx" 里取日期标签，不是这个格式返回 NA
surveyNoteLineDate <- function(line) {
  m <- regmatches(line, regexec("^([0-9]{2}-[0-9]{2})｜", line))[[1]]
  if (length(m) < 2) return(NA_character_)
  m[2]
}

#' 剥掉 "MM-DD｜" 前缀，只留正文
surveyNoteLineText <- function(line) {
  sub("^[0-9]{2}-[0-9]{2}｜\\s*", "", line)
}

#' 渲染正文：判为"好"的追加 ⭐（与生产库既有手写备注风格统一）
surveyRenderText <- function(value_text, is_good = FALSE) {
  txt <- trimws(as.character(value_text))
  if (is.na(txt) || !nzchar(txt)) return("")
  if (isTRUE(is_good)) paste0(txt, SURVEY_STAR_SYMBOL) else txt
}

#' 把新一轮的备注并进旧文本。
#'
#' 旧行被替换的条件是**精确匹配**：日期标签 ∈ 我们记录过的日期 **且** 正文 ∈
#' 我们写过的正文集合（当前渲染文本 ∪ 上一版渲染文本 prev_text）。
#' 只按日期删会误伤用户手写的行——生产库里的手写备注同样是 "MM-DD｜正文" 格式。
#'
#' @param our_texts 我们写过的正文集合（含上一版），不传则从 lines 里剥
mergeSurveyNoteText <- function(old_value, lines, our_texts = NULL) {
  old_lines <- character(0)
  if (!is.null(old_value) && !is.na(old_value) && nzchar(trimws(old_value))) {
    # 轮次分隔：；(报告约定) 和换行(早期版本) 都算
    old_lines <- trimws(unlist(strsplit(old_value, "[；\n]")))
    old_lines <- old_lines[nzchar(old_lines)]
  }
  lines <- lines[!is.na(lines) & nzchar(trimws(lines))]

  if (is.null(our_texts)) {
    our_texts <- vapply(lines, surveyNoteLineText, character(1), USE.NAMES = FALSE)
  }
  our_dates <- vapply(lines, surveyNoteLineDate, character(1), USE.NAMES = FALSE)

  is_ours <- vapply(old_lines, function(l) {
    d <- surveyNoteLineDate(l)
    if (is.na(d) || !(d %in% our_dates)) return(FALSE)
    surveyNoteLineText(l) %in% our_texts
  }, logical(1), USE.NAMES = FALSE)

  out <- c(old_lines[!is_ours], lines)
  if (length(out) == 0) return("")
  paste(out, collapse = "；")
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
# 结构化评价维度（survey_task_tags）
# =============================================================================

#' 读某个编号的维度行
getSurveyItemTags <- function(task_id, fieldid, db_path = defaultDbPath()) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  DBI::dbGetQuery(con, "
    SELECT dim, dim_value FROM survey_task_tags
     WHERE task_id = ? AND fieldid = ? ORDER BY dim",
    params = list(task_id, fieldid))
}

#' 该编号是否判为"整体评价=好"（即 ★）
surveyItemIsGood <- function(con, task_id, fieldid) {
  n <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) n FROM survey_task_tags
     WHERE task_id = ? AND fieldid = ? AND dim = ? AND dim_value = ?",
    params = list(task_id, fieldid, SURVEY_FLAG_DIM, SURVEY_FLAG_VALUE))$n[1]
  n > 0
}

#' 该编号当前渲染出来的正文（原话 + ⭐）
surveyItemRenderedText <- function(con, task_id, fieldid,
                                   trait_name = SURVEY_DEFAULT_TRAIT) {
  v <- DBI::dbGetQuery(con, "
    SELECT value_text FROM survey_task_values
     WHERE task_id = ? AND fieldid = ? AND trait_name = ?",
    params = list(task_id, fieldid, trait_name))
  if (nrow(v) == 0) return(NA_character_)
  surveyRenderText(v$value_text[1], surveyItemIsGood(con, task_id, fieldid))
}

#' 取"当前渲染文本"（只读，不改库）
#' 改动之前先拿到它，回写时靠它精确匹配掉旧行
#'（否则改内容 / 取消星标会在记录本里留下残影）
currentSurveyRenderedText <- function(con, task_id, fieldid,
                                       trait_name = SURVEY_DEFAULT_TRAIT) {
  surveyItemRenderedText(con, task_id, fieldid, trait_name)
}

#' 把"上一版渲染文本"记到 values.prev_text（值行本身不被替换时用）
recordSurveyPrevText <- function(con, task_id, fieldid,
                                 trait_name = SURVEY_DEFAULT_TRAIT) {
  rendered <- currentSurveyRenderedText(con, task_id, fieldid, trait_name)
  if (is.na(rendered) || !nzchar(rendered)) return(invisible(NULL))
  DBI::dbExecute(con, "
    UPDATE survey_task_values SET prev_text = ?
     WHERE task_id = ? AND fieldid = ? AND trait_name = ?",
    params = list(rendered, task_id, fieldid, trait_name))
  invisible(rendered)
}

#' 写维度（覆盖式：同一任务同一编号的同一维度只有一个取值）
#' @param tags data.frame(dim=, dim_value=) 或 named list
setSurveyItemTags <- function(task_id, fieldid, tags = NULL, db_path = defaultDbPath()) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  item <- DBI::dbGetQuery(con, "SELECT item_id FROM survey_task_items WHERE task_id = ? AND fieldid = ?",
                          params = list(task_id, fieldid))
  if (nrow(item) == 0) stop(sprintf("任务 %s 里没有编号 %s", task_id, fieldid))

  if (is.null(tags) || length(tags) == 0) return(invisible(NULL))
  if (!is.data.frame(tags)) {
    tags <- data.frame(dim = names(tags), dim_value = unlist(tags, use.names = FALSE),
                       stringsAsFactors = FALSE)
  }
  if (!all(c("dim", "dim_value") %in% names(tags))) {
    stop("tags 需要 dim 与 dim_value 两列")
  }
  tags$dim <- trimws(as.character(tags$dim))
  tags$dim_value <- trimws(as.character(tags$dim_value))

  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  recordSurveyPrevText(con, task_id, fieldid)

  DBI::dbWithTransaction(con, {
    for (i in seq_len(nrow(tags))) {
      if (!nzchar(tags$dim[i])) next
      DBI::dbExecute(con, "
        INSERT OR REPLACE INTO survey_task_tags
          (task_id, fieldid, dim, dim_value, created_at, updated_at)
        VALUES (?, ?, ?, ?, ?, ?)",
        params = list(task_id, fieldid, tags$dim[i],
                      if (is.na(tags$dim_value[i])) NA_character_ else tags$dim_value[i],
                      now, now))
    }
  })
  invisible(getSurveyItemTags(task_id, fieldid, db_path))
}

#' 打星 / 取消打星（= 写/删「整体评价」维度）
#' 只打星没写正文时，用默认正文兜底，保证记录本里看得见
setSurveyItemFlag <- function(task_id, fieldid, good = TRUE, db_path = defaultDbPath()) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  item <- DBI::dbGetQuery(con, "SELECT item_id FROM survey_task_items WHERE task_id = ? AND fieldid = ?",
                          params = list(task_id, fieldid))
  if (nrow(item) == 0) stop(sprintf("任务 %s 里没有编号 %s", task_id, fieldid))

  st <- DBI::dbGetQuery(con, "SELECT status FROM survey_tasks WHERE task_id = ?",
                        params = list(task_id))$status[1]
  if (identical(st, "closed")) {
    stop(sprintf("任务 %s 已收工，不能再改；请先重新打开", task_id))
  }

  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  if (isTRUE(good)) {
    v <- DBI::dbGetQuery(con, "
      SELECT value_id, value_text FROM survey_task_values
       WHERE task_id = ? AND fieldid = ? AND trait_name = ?",
      params = list(task_id, fieldid, SURVEY_DEFAULT_TRAIT))
    if (nrow(v) == 0) {
      DBI::dbExecute(con, "
        INSERT INTO survey_task_values
          (task_id, fieldid, trait_name, value_text, survey_date, created_at, updated_at)
        VALUES (?, ?, ?, ?, ?, ?, ?)",
        params = list(task_id, fieldid, SURVEY_DEFAULT_TRAIT, SURVEY_DEFAULT_GOOD_TEXT,
                      task_date_of(con, task_id), now, now))
    }
    # 只打星也会落一条值（默认正文），条目状态要同步成 filled，
    # 否则界面进度显示 1/1、行状态却还是「未填」
    DBI::dbExecute(con, "
      UPDATE survey_task_items SET status = 'filled', updated_at = ?
       WHERE task_id = ? AND fieldid = ? AND status != 'filled'",
      params = list(now, task_id, fieldid))
    setSurveyItemTags(task_id, fieldid,
                      data.frame(dim = SURVEY_FLAG_DIM, dim_value = SURVEY_FLAG_VALUE,
                                 stringsAsFactors = FALSE),
                      db_path = db_path)
  } else {
    recordSurveyPrevText(con, task_id, fieldid)
    DBI::dbExecute(con, "DELETE FROM survey_task_tags WHERE task_id = ? AND fieldid = ? AND dim = ?",
                    params = list(task_id, fieldid, SURVEY_FLAG_DIM))
  }
  invisible(TRUE)
}

#' 任务的调查日期（打星时兜底建值要用）
task_date_of <- function(con, task_id) {
  d <- DBI::dbGetQuery(con, "SELECT survey_date FROM survey_tasks WHERE task_id = ?",
                       params = list(task_id))$survey_date[1]
  if (is.na(d)) format(Sys.Date(), "%Y-%m-%d") else d
}

#' 维度字典（界面下拉用）
listSurveyDimensions <- function() {
  SURVEY_DIM_DICT
}

#' 给一批编号打维度 / 打星（按编号定位，任务内）
#' @param codes 编号（字符串向量）
#' @param tags data.frame(dim=, dim_value=) 或 named list
#' @param flag "good" 打星 / NULL 不动
applySurveyTags <- function(task_id, codes = NULL, fieldids = NULL, tags = NULL,
                            flag = NULL, db_path = defaultDbPath()) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  items <- DBI::dbGetQuery(con, "SELECT fieldid, code FROM survey_task_items WHERE task_id = ?",
                          params = list(task_id))
  if (nrow(items) == 0) stop(sprintf("任务 %s 没有编号", task_id))

  if (is.null(fieldids)) {
    if (is.null(codes)) stop("codes 与 fieldids 至少给一个")
    codes <- normalizeSurveyCode(codes)
    if (any(duplicated(items$code))) stop("本任务内编号不唯一，请改用 fieldid")
    idx <- match(codes, items$code)
    if (any(is.na(idx))) {
      stop(sprintf("编号不在本任务里：%s", paste(unique(codes[is.na(idx)]), collapse = ", ")))
    }
    fieldids <- items$fieldid[idx]
  }

  if (!is.null(flag) && identical(flag, "good")) {
    for (fid in fieldids) setSurveyItemFlag(task_id, fid, TRUE, db_path = db_path)
  }
  if (!is.null(tags) && nrow(tags) > 0) {
    for (fid in fieldids) setSurveyItemTags(task_id, fid, tags, db_path = db_path)
  }
  invisible(fieldids)
}

#' 任务填值表（界面用）：每个编号一行，带最新一轮原话、轮次数、★ 状态
#' @return data.frame(fieldid, code, name, stageid, status, note, survey_date,
#'                    n_rounds, is_good)
listSurveyTaskRows <- function(task_id, db_path = defaultDbPath()) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  DBI::dbGetQuery(con, "
    SELECT i.fieldid, i.code, i.name, i.stageid,
           CASE WHEN EXISTS(SELECT 1 FROM survey_task_values v
                             WHERE v.task_id = i.task_id AND v.fieldid = i.fieldid)
                THEN 'filled' ELSE i.status END AS status,
           (SELECT COUNT(*) FROM survey_task_values v
             WHERE v.task_id = i.task_id AND v.fieldid = i.fieldid) AS n_rounds,
           (SELECT v.value_text FROM survey_task_values v
             WHERE v.task_id = i.task_id AND v.fieldid = i.fieldid
             ORDER BY v.survey_date DESC, v.value_id DESC LIMIT 1) AS note,
           (SELECT v.survey_date FROM survey_task_values v
             WHERE v.task_id = i.task_id AND v.fieldid = i.fieldid
             ORDER BY v.survey_date DESC, v.value_id DESC LIMIT 1) AS survey_date,
           EXISTS(SELECT 1 FROM survey_task_tags tg
                   WHERE tg.task_id = i.task_id AND tg.fieldid = i.fieldid
                     AND tg.dim = ? AND tg.dim_value = ?) AS is_good
      FROM survey_task_items i
     WHERE i.task_id = ?
     ORDER BY CAST(i.code AS REAL), i.fieldid",
    params = list(SURVEY_FLAG_DIM, SURVEY_FLAG_VALUE, task_id))
}

#' 一个任务的全部维度行（界面一次取完，避免逐编号查库）
listSurveyTaskTags <- function(task_id, db_path = defaultDbPath()) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  DBI::dbGetQuery(con, "
    SELECT fieldid, dim, dim_value FROM survey_task_tags
     WHERE task_id = ? ORDER BY fieldid, dim", params = list(task_id))
}

#' 覆盖式写维度：先删掉除 ★（整体评价）以外的维度，再写入本次勾选的维度
#' ★ 单独由 setSurveyItemFlag 管，改原话 / 改维度都不动它
replaceSurveyItemTags <- function(task_id, fieldid, tags = NULL,
                                  db_path = defaultDbPath()) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  item <- DBI::dbGetQuery(con,
    "SELECT item_id FROM survey_task_items WHERE task_id = ? AND fieldid = ?",
    params = list(task_id, fieldid))
  if (nrow(item) == 0) stop(sprintf("任务 %s 里没有编号 %s", task_id, fieldid))

  if (!is.null(tags) && !is.data.frame(tags)) {
    tags <- data.frame(dim = names(tags), dim_value = unlist(tags, use.names = FALSE),
                       stringsAsFactors = FALSE)
  }
  if (!is.null(tags) && nrow(tags) > 0) {
    tags <- tags[!is.na(tags$dim) & nzchar(trimws(tags$dim)), , drop = FALSE]
    tags$dim <- trimws(tags$dim)
    tags$dim_value <- trimws(as.character(tags$dim_value))
    tags <- tags[nzchar(tags$dim_value), , drop = FALSE]
  }

  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  recordSurveyPrevText(con, task_id, fieldid)

  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "
      DELETE FROM survey_task_tags
       WHERE task_id = ? AND fieldid = ? AND dim != ?",
      params = list(task_id, fieldid, SURVEY_FLAG_DIM))
    if (!is.null(tags) && nrow(tags) > 0) {
      for (i in seq_len(nrow(tags))) {
        DBI::dbExecute(con, "
          INSERT OR REPLACE INTO survey_task_tags
            (task_id, fieldid, dim, dim_value, created_at, updated_at)
          VALUES (?, ?, ?, ?, ?, ?)",
          params = list(task_id, fieldid, tags$dim[i], tags$dim_value[i], now, now))
      }
    }
  })
  invisible(getSurveyItemTags(task_id, fieldid, db_path))
}

#' 好材料榜：所有判为「整体评价=好」的材料（可跨任务、跨试验聚合）
listSurveyGoodMaterials <- function(experiment_id = NULL, db_path = defaultDbPath()) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  where <- "tg.dim = ? AND tg.dim_value = ?"
  params <- list(SURVEY_FLAG_DIM, SURVEY_FLAG_VALUE)
  if (!is.null(experiment_id) && nzchar(experiment_id)) {
    where <- paste(where, "AND t.experiment_id = ?")
    params <- c(params, list(experiment_id))
  }

  DBI::dbGetQuery(con, sprintf("
    SELECT t.experiment_id, t.experiment_name, t.stage, t.survey_date,
           tg.task_id, i.fieldid, i.code, i.name,
           v.value_text AS note
      FROM survey_task_tags tg
      JOIN survey_tasks t ON t.task_id = tg.task_id
      JOIN survey_task_items i ON i.task_id = tg.task_id AND i.fieldid = tg.fieldid
      LEFT JOIN survey_task_values v
             ON v.task_id = tg.task_id AND v.fieldid = tg.fieldid
            AND v.trait_name = '%s'
     WHERE %s
     ORDER BY t.survey_date DESC, CAST(i.code AS REAL)", SURVEY_DEFAULT_TRAIT, where),
    params = params)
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
        recordSurveyPrevText(con, task_id, fid, trait_name)
        DBI::dbExecute(con, "
          DELETE FROM survey_task_values
           WHERE task_id = ? AND fieldid = ? AND trait_name = ?",
          params = list(task_id, fid, trait_name))
        next
      }
      # 改值前先取"上一版渲染文本"，随新行一起写进去
      #（INSERT OR REPLACE 会整行替换，prev_text 必须显式带上，否则会被冲掉）
      prev <- currentSurveyRenderedText(con, task_id, fid, trait_name)
      if (is.na(prev)) prev <- NA_character_   # DBI 参数不能是 NULL
      DBI::dbExecute(con, "
        INSERT OR REPLACE INTO survey_task_values
          (task_id, fieldid, trait_name, value_text, survey_date, prev_text, created_at, updated_at)
        VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
        params = list(task_id, fid, trait_name, trimws(val), survey_date, prev, now, now))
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
  q_vals <- "SELECT v.value_id, v.task_id, v.fieldid, v.trait_name, v.value_text,
                    v.survey_date, v.prev_text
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

  # 维度行：判断哪些轮次判为"好"（要带 ⭐）
  q_tags <- "SELECT tg.task_id, tg.fieldid, tg.dim, tg.dim_value
               FROM survey_task_tags tg
               JOIN survey_tasks t ON t.task_id = tg.task_id
              WHERE t.experiment_id = ?"
  params_tags <- list(experiment_id)
  if (!is.null(task_id) && nzchar(task_id)) {
    q_tags <- paste(q_tags, "AND tg.task_id = ?")
    params_tags <- c(params_tags, list(task_id))
  }
  tags <- survey_query(con, q_tags, params = params_tags)
  good_keys <- character(0)
  if (nrow(tags) > 0) {
    is_good_row <- tags$dim == SURVEY_FLAG_DIM & tags$dim_value == SURVEY_FLAG_VALUE
    good_keys <- paste(tags$task_id[is_good_row], tags$fieldid[is_good_row], sep = "\r")
  }
  if (nrow(vals) > 0) {
    vals$is_good <- paste(vals$task_id, vals$fieldid, sep = "\r") %in% good_keys
  }

  rows <- lapply(seq_len(nrow(items)), function(i) {
    fid <- items$fieldid[i]
    mine <- vals[vals$fieldid == fid, , drop = FALSE]
    lines <- character(0)
    our_texts <- character(0)
    if (nrow(mine) > 0) {
      rendered <- vapply(seq_len(nrow(mine)), function(k) {
        surveyRenderText(mine$value_text[k], mine$is_good[k])
      }, character(1))
      lines <- vapply(seq_len(nrow(mine)), function(k) {
        surveyNoteLine(mine$survey_date[k], rendered[k])
      }, character(1))
      # 我们写过的正文：当前渲染文本 ∪ 上一版渲染文本（prev_text）
      prev_texts <- mine$prev_text[!is.na(mine$prev_text) & nzchar(mine$prev_text)]
      our_texts <- unique(c(rendered, prev_texts))
    }
    old <- if (fid %in% names(old_map)) unname(old_map[fid]) else ""
    list(fieldid = fid, code = items$code[i], name = items$name[i],
         old_value = old,
         new_value = mergeSurveyNoteText(old, lines, our_texts = our_texts),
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
    DBI::dbExecute(con, "DELETE FROM survey_task_tags WHERE task_id = ?", params = list(task_id))
    DBI::dbExecute(con, "DELETE FROM survey_task_values WHERE task_id = ?", params = list(task_id))
    DBI::dbExecute(con, "DELETE FROM survey_task_items WHERE task_id = ?", params = list(task_id))
    DBI::dbExecute(con, "DELETE FROM survey_tasks WHERE task_id = ?", params = list(task_id))
  })
  invisible(TRUE)
}

#' 撤销一轮调查：先从账本里精确摘掉本轮写过的行，再删除任务
#'
#' 只摘「日期 + 正文」都精确匹配的行：
#'   - 日期 = 本轮 survey_date 的 MM-DD
#'   - 正文 = 本轮渲染文本（含 ⭐）或上一版 prev_text
#' 手写的、或回写后被手改过的行对不上，一律原样保留。
#'
#' @param preview TRUE 只返回会怎么改，不写库、不删任务
#' @return list(task_id, experiment_id, table, changes, n_changed, n_removed, preview)
undoSurveyTask <- function(task_id, db_path = defaultDbPath(), force = FALSE, preview = FALSE) {
  con <- openSurveyDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  task <- DBI::dbGetQuery(con, "SELECT * FROM survey_tasks WHERE task_id = ?", params = list(task_id))
  if (nrow(task) == 0) stop(sprintf("任务 %s 不存在", task_id))
  if (identical(task$status[1], "closed") && !isTRUE(force)) {
    stop(sprintf("任务 %s 已收工，撤销要显式加 --force（或先 --reopen-task）", task_id))
  }

  experiment_id <- task$experiment_id[1]
  info <- resolveSurveyTable(con, experiment_id)

  items <- DBI::dbGetQuery(con,
    "SELECT fieldid, code, name FROM survey_task_items WHERE task_id = ?
      ORDER BY CAST(code AS REAL), fieldid",
    params = list(task_id))
  vals <- DBI::dbGetQuery(con,
    "SELECT fieldid, trait_name, value_text, survey_date, prev_text
       FROM survey_task_values WHERE task_id = ?", params = list(task_id))
  vals <- vals[vals$trait_name == SURVEY_DEFAULT_TRAIT, , drop = FALSE]
  tags <- DBI::dbGetQuery(con,
    "SELECT fieldid, dim, dim_value FROM survey_task_tags WHERE task_id = ?", params = list(task_id))
  good_fids <- unique(tags$fieldid[tags$dim == SURVEY_FLAG_DIM & tags$dim_value == SURVEY_FLAG_VALUE])

  # 账本现值
  src <- DBI::dbGetQuery(con, sprintf(
    "SELECT fieldid, COALESCE(%s, '') AS old_value FROM %s WHERE experiment_id = ?",
    SURVEY_DEFAULT_TRAIT, info$table), params = list(experiment_id))
  old_map <- setNames(src$old_value, src$fieldid)

  rows <- lapply(seq_len(nrow(items)), function(i) {
    fid <- items$fieldid[i]
    mine <- vals[vals$fieldid == fid, , drop = FALSE]

    rendered <- character(0)
    our_dates <- character(0)
    if (nrow(mine) > 0) {
      is_good <- fid %in% good_fids
      rendered <- vapply(seq_len(nrow(mine)), function(k) {
        surveyRenderText(mine$value_text[k], is_good)
      }, character(1))
      our_dates <- unique(vapply(mine$survey_date, surveyDateTag, character(1)))
    }
    prev <- mine$prev_text[!is.na(mine$prev_text) & nzchar(mine$prev_text)]
    our_texts <- unique(c(rendered, prev))
    our_texts <- our_texts[nzchar(our_texts)]

    old <- if (fid %in% names(old_map)) unname(old_map[[fid]]) else ""
    old_lines <- character(0)
    if (nzchar(trimws(old))) {
      old_lines <- trimws(unlist(strsplit(old, "[；\n]")))
      old_lines <- old_lines[nzchar(old_lines)]
    }

    is_ours <- vapply(old_lines, function(l) {
      d <- surveyNoteLineDate(l)
      !is.na(d) && d %in% our_dates && surveyNoteLineText(l) %in% our_texts
    }, logical(1))
    kept <- old_lines[!is_ours]
    removed <- old_lines[is_ours]
    # 一条都没对上时保留原文（不做格式重排），避免误伤
    new_value <- if (length(removed) > 0) paste(kept, collapse = "；") else old

    list(fieldid = fid, code = items$code[i], name = items$name[i],
         old_value = old, new_value = new_value,
         removed = paste(removed, collapse = "；"),
         n_removed = length(removed))
  })

  changes <- data.frame(
    fieldid   = vapply(rows, function(r) as.character(r$fieldid), character(1)),
    code      = vapply(rows, function(r) as.character(r$code), character(1)),
    name      = vapply(rows, function(r) as.character(r$name), character(1)),
    old_value = vapply(rows, function(r) r$old_value, character(1)),
    new_value = vapply(rows, function(r) r$new_value, character(1)),
    removed   = vapply(rows, function(r) r$removed, character(1)),
    n_removed = vapply(rows, function(r) as.numeric(r$n_removed), numeric(1)),
    stringsAsFactors = FALSE
  )

  to_update <- changes$old_value != changes$new_value
  n_removed <- sum(changes$n_removed)
  n_changed <- sum(to_update)

  if (!isTRUE(preview)) {
    DBI::dbWithTransaction(con, {
      # 只 UPDATE 账本，不 INSERT；定位键 fieldid + experiment_id
      for (i in which(to_update)) {
        DBI::dbExecute(con, sprintf(
          "UPDATE %s SET %s = ? WHERE fieldid = ? AND experiment_id = ?",
          info$table, SURVEY_DEFAULT_TRAIT),
          params = list(changes$new_value[i], changes$fieldid[i], experiment_id))
      }
      DBI::dbExecute(con, "DELETE FROM survey_task_tags WHERE task_id = ?", params = list(task_id))
      DBI::dbExecute(con, "DELETE FROM survey_task_values WHERE task_id = ?", params = list(task_id))
      DBI::dbExecute(con, "DELETE FROM survey_task_items WHERE task_id = ?", params = list(task_id))
      DBI::dbExecute(con, "DELETE FROM survey_tasks WHERE task_id = ?", params = list(task_id))
    })
  }

  list(task_id = task_id, experiment_id = experiment_id, table = info$table,
       changes = changes, n_changed = n_changed, n_removed = n_removed,
       preview = isTRUE(preview))
}
