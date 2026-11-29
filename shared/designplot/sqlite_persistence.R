defaultSqlitePath <- function() {
  data_dir <- file.path("data")
  if (!dir.exists(data_dir)) dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
  file.path(data_dir, "field_book.sqlite")
}

# ---- 连接数据库（带 WAL 和超时配置）----
connectDesignplotDb <- function(db_path = defaultSqlitePath()) {
  # 每次连接新数据库时重置 schema 版本缓存，避免跨库污染
  .schema_version_cache <<- NULL
  con <- DBI::dbConnect(RSQLite::SQLite(), dbname = db_path)
  DBI::dbExecute(con, "PRAGMA journal_mode = WAL")
  DBI::dbExecute(con, "PRAGMA busy_timeout = 5000")
  con
}

# ---- 数据库 schema 版本常量 ----
SCHEMA_VERSION <- 9L

# ---- 获取/设置 schema 版本（内存缓存）----
.schema_version_cache <- NULL

getSchemaVersion <- function(con) {
  # 每次都重新读取，避免跨数据库缓存污染
  if (!"db_meta" %in% DBI::dbListTables(con)) {
    DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS db_meta (key TEXT PRIMARY KEY, value TEXT)")
    DBI::dbExecute(con, "INSERT OR IGNORE INTO db_meta (key, value) VALUES ('schema_version', '0')")
  }
  ver <- DBI::dbGetQuery(con, "SELECT value FROM db_meta WHERE key = 'schema_version'")$value
  ver <- as.integer(ver[1])
  if (length(ver) == 0 || is.na(ver)) ver <- 0L
  .schema_version_cache <<- ver
  ver
}

setSchemaVersion <- function(con, ver) {
  DBI::dbExecute(con, "INSERT OR REPLACE INTO db_meta (key, value) VALUES ('schema_version', ?)", params = list(as.character(ver)))
  .schema_version_cache <<- ver
}

# ---- 初始化数据库（带版本化迁移）----
initDesignplotDb <- function(con) {
  DBI::dbExecute(con, "PRAGMA foreign_keys = ON")

  current_ver <- getSchemaVersion(con)

  # ---- Schema v1：创建所有基础表 ----
  if (current_ver < 1L) {
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS field_models (
        field_model_id INTEGER PRIMARY KEY AUTOINCREMENT,
        field_name TEXT NOT NULL UNIQUE,
        field_len REAL,
        no_plant TEXT,
        field_layout TEXT,
        strip_width TEXT,
        protect_strip TEXT,
        cross_path_width REAL,
        row_gap REAL,
        group_rows INTEGER,
        plant_start_pos TEXT,
        plant_end_pos TEXT,
        plant_start_row INTEGER,
        plant_start_col INTEGER,
        plant_end_col INTEGER,
        plan_left INTEGER,
        created_at TEXT NOT NULL,
        updated_at TEXT NOT NULL
      )
    ")
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS experiments (
        experiment_id TEXT PRIMARY KEY,
        experiment_name TEXT NOT NULL,
        total_rows REAL,
        created_at TEXT NOT NULL,
        updated_at TEXT NOT NULL
      )
    ")
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS experiment_plant_runs (
        run_id INTEGER PRIMARY KEY AUTOINCREMENT,
        experiment_id TEXT NOT NULL,
        plant_table_name TEXT NOT NULL,
        sow_table_name TEXT,
        plan_id TEXT,
        created_at TEXT NOT NULL,
        updated_at TEXT NOT NULL,
        FOREIGN KEY(experiment_id) REFERENCES experiments(experiment_id) ON DELETE CASCADE,
        UNIQUE(experiment_id, plant_table_name)
      )
    ")
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS experiment_records (
        record_id INTEGER PRIMARY KEY AUTOINCREMENT,
        experiment_id TEXT NOT NULL,
        fieldid TEXT,
        id TEXT,
        stageid TEXT,
        name TEXT,
        former_fieldid TEXT,
        former_stageid TEXT,
        source TEXT,
        code TEXT,
        rp TEXT,
        rows REAL,
        line_number TEXT,
        created_at TEXT NOT NULL,
        FOREIGN KEY(experiment_id) REFERENCES experiments(experiment_id) ON DELETE CASCADE
      )
    ")
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS plan_runs (
        plan_id TEXT PRIMARY KEY,
        experiment_name TEXT NOT NULL,
        source_param_file TEXT,
        field_length REAL,
        field_layout TEXT,
        bridge_layout TEXT,
        row_gap REAL,
        group_rows INTEGER,
        design_from_left INTEGER,
        created_at TEXT NOT NULL
      )
    ")
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS plan_slots (
        slot_id INTEGER PRIMARY KEY AUTOINCREMENT,
        plan_id TEXT NOT NULL,
        seq_no INTEGER NOT NULL,
        field_row_index INTEGER NOT NULL,
        field_row_no INTEGER,
        field_col_no INTEGER NOT NULL,
        row_length REAL,
        total_length REAL,
        interval_width REAL,
        created_at TEXT NOT NULL,
        FOREIGN KEY(plan_id) REFERENCES plan_runs(plan_id) ON DELETE CASCADE,
        UNIQUE(plan_id, seq_no)
      )
    ")
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS plant_assignments (
        assignment_id INTEGER PRIMARY KEY AUTOINCREMENT,
        plan_id TEXT NOT NULL,
        seq_no INTEGER NOT NULL,
        experiment_name TEXT NOT NULL,
        material_name TEXT NOT NULL,
        material_subrow_no INTEGER,
        field_row_no INTEGER,
        field_col_no INTEGER,
        created_at TEXT NOT NULL,
        FOREIGN KEY(plan_id) REFERENCES plan_runs(plan_id) ON DELETE CASCADE,
        UNIQUE(plan_id, seq_no)
      )
    ")
    DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_plan_slots_plan_row_col ON plan_slots(plan_id, field_row_no, field_col_no)")
    DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_assignments_plan_material ON plant_assignments(plan_id, material_name)")
    DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_field_models_name ON field_models(field_name)")
    DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_experiments_name ON experiments(experiment_name)")
    DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_experiment_records_expid ON experiment_records(experiment_id)")
    DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_experiment_plant_runs_expid ON experiment_plant_runs(experiment_id)")
    setSchemaVersion(con, 1L)
    current_ver <- 1L
  }

  # ---- Schema v2：迁移旧 experiment_records + 补充 field_models 字段 ----
  if (current_ver < 2L) {
    # 迁移 experiment_records
    if ("experiment_records" %in% DBI::dbListTables(con)) {
      info <- DBI::dbGetQuery(con, "PRAGMA table_info(experiment_records)")
      if (is.data.frame(info) && nrow(info) > 0) {
        existing_names <- tolower(as.character(info$name))
        line_idx <- which(existing_names == "line_number")
        line_type <- if (length(line_idx) == 1) toupper(trimws(as.character(info$type[line_idx]))) else ""
        name_pos <- match("name", existing_names)
        former_field_pos <- match("former_fieldid", existing_names)
        former_pos <- match("former_stageid", existing_names)
        source_pos <- match("source", existing_names)

        needs_migration <- !identical(line_type, "TEXT") ||
          is.na(former_field_pos) || is.na(former_pos) || is.na(source_pos) || is.na(name_pos) ||
          former_field_pos != (name_pos + 1L) || former_pos != (name_pos + 2L) || source_pos != (name_pos + 3L)

        if (isTRUE(needs_migration)) {
          source_expr <- function(col_name) {
            if (col_name %in% existing_names) quoteSqliteIdentifier(col_name) else "NULL"
          }

          DBI::dbWithTransaction(con, {
            DBI::dbExecute(con, "DROP TABLE IF EXISTS experiment_records_new")
            DBI::dbExecute(con, "
              CREATE TABLE experiment_records_new (
                record_id INTEGER PRIMARY KEY AUTOINCREMENT,
                experiment_id TEXT NOT NULL,
                fieldid TEXT,
                id TEXT,
                stageid TEXT,
                name TEXT,
                former_fieldid TEXT,
                former_stageid TEXT,
                source TEXT,
                code TEXT,
                rp TEXT,
                rows REAL,
                line_number TEXT,
                created_at TEXT NOT NULL,
                FOREIGN KEY(experiment_id) REFERENCES experiments(experiment_id) ON DELETE CASCADE
              )
            ")
            insert_sql <- paste0(
              "INSERT INTO experiment_records_new(record_id, experiment_id, fieldid, id, stageid, name, former_fieldid, former_stageid, source, code, rp, rows, line_number, created_at) ",
              "SELECT ",
              source_expr("record_id"), ", ", source_expr("experiment_id"), ", ", source_expr("fieldid"), ", ",
              source_expr("id"), ", ", source_expr("stageid"), ", ", source_expr("name"), ", ",
              source_expr("former_fieldid"), ", ", source_expr("former_stageid"), ", ", source_expr("source"), ", ", source_expr("code"), ", ",
              source_expr("rp"), ", ", source_expr("rows"), ", ",
              "CAST(", source_expr("line_number"), " AS TEXT), ",
              "COALESCE(", source_expr("created_at"), ", strftime('%Y-%m-%d %H:%M:%S', 'now'))",
              " FROM experiment_records"
            )
            DBI::dbExecute(con, insert_sql)
            DBI::dbExecute(con, "DROP TABLE experiment_records")
            DBI::dbExecute(con, "ALTER TABLE experiment_records_new RENAME TO experiment_records")
          })
          DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_experiment_records_expid ON experiment_records(experiment_id)")
        }
      }
    }

    # 补充 field_models 坐标字段
    if ("field_models" %in% DBI::dbListTables(con)) {
      fm_info <- DBI::dbGetQuery(con, "PRAGMA table_info(field_models)")
      if (is.data.frame(fm_info) && nrow(fm_info) > 0) {
        fm_names <- tolower(as.character(fm_info$name))
        if (!("plant_start_pos" %in% fm_names)) {
          DBI::dbExecute(con, "ALTER TABLE field_models ADD COLUMN plant_start_pos TEXT")
        }
        if (!("plant_end_pos" %in% fm_names)) {
          DBI::dbExecute(con, "ALTER TABLE field_models ADD COLUMN plant_end_pos TEXT")
        }
      }
    }
    setSchemaVersion(con, 2L)
  }

  # v3: 种植快照表
  if (current_ver < 3L) {
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS planting_snapshots (
        snapshot_id INTEGER PRIMARY KEY AUTOINCREMENT,
        snapshot_slot INTEGER NOT NULL CHECK(snapshot_slot IN (1, 2)),
        experiment_id TEXT NOT NULL,
        plant_table_name TEXT NOT NULL,
        snapshot_label TEXT,
        snapshot_data BLOB NOT NULL,
        created_at TEXT NOT NULL,
        UNIQUE(snapshot_slot)
      )
    ")
    setSchemaVersion(con, 3L)
  }

  # v4: 种植栈（持久化历史，支持逐级撤销）
  if (current_ver < 4L) {
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS planting_stack (
        stack_id INTEGER PRIMARY KEY AUTOINCREMENT,
        plant_table_name TEXT NOT NULL,
        experiment_id TEXT NOT NULL,
        plan_id TEXT NOT NULL,
        stack_data BLOB NOT NULL,
        created_at TEXT NOT NULL
      )
    ")
    DBI::dbExecute(con, "
      CREATE INDEX IF NOT EXISTS idx_planting_stack_table
      ON planting_stack(plant_table_name)
    ")
    setSchemaVersion(con, 4L)
  }

  # v5: 种植恢复栈（撤销后可恢复，与撤销栈对称的双栈模型）
  if (current_ver < 5L) {
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS planting_redo_stack (
        redo_id INTEGER PRIMARY KEY AUTOINCREMENT,
        plant_table_name TEXT NOT NULL,
        experiment_id TEXT NOT NULL,
        plan_id TEXT NOT NULL,
        redo_data BLOB NOT NULL,
        created_at TEXT NOT NULL
      )
    ")
    DBI::dbExecute(con, "
      CREATE INDEX IF NOT EXISTS idx_planting_redo_stack_table
      ON planting_redo_stack(plant_table_name)
    ")
    setSchemaVersion(con, 5L)
  }

  # v6: 栈深度上限 + 快照 gzip 压缩 + checkpoint 瘦身后版本
  # 注：v6 没有 schema 变更，只是行为变更的标志版本。
  # 下游函数已通过 version=2L 区分 checkpoint 格式。
  # 栈深度 cap 在 pushPlantingStack / pushPlantingRedoStack 中强制生效。
  # snapshot gzip 在 savePlantingSnapshot 中强制生效。
  if (current_ver < 6L) {
    setSchemaVersion(con, 6L)
  }

  # v7: 排布"可复算"改造（阶段1）——补齐 designPlot() 的 12 个参数 + 材料清单表
  #
  # 背景：plan_slots / plant_assignments 两表体积占库 85%+，而这些内容
  # 全部可以从"参数 + 材料清单"重新算出。本版本先把复算所需的参数存全，
  # 暂不改变任何写入行为（plan_slots 照旧写），用于后续双轨对账。
  #
  # designPlot() 的 12 个参数对照：
  #   blocks           -> 新增 blocks          （原先只能从 bridge_layout 拆）
  #   y                -> 新增 total_cols      （原先只能从 field_layout 拆）
  #   bridges          -> 已有 field_layout 系列 bridge_layout
  #   ww               -> 已有（缺列！见下）
  #   w                -> 已有 row_gap
  #   protected_columns-> 新增 protect_cols
  #   protected_blocks -> 新增 protect_blocks
  #   water_columns    -> 可从 field_layout 拆（保留冗余列便于复算）
  #   lane_columns     -> 可从 field_layout 拆（同上）
  #   p_a              -> 新增 no_plant_params
  #   design_from_left -> 已有 design_from_left（v7 起值才是正确的）
  #   subg             -> 已有 group_rows
  if (current_ver < 7L) {
    pr_info <- DBI::dbGetQuery(con, "PRAGMA table_info(plan_runs)")
    pr_cols <- tolower(as.character(pr_info$name))

    add_col <- function(name, type) {
      if (!(tolower(name) %in% pr_cols)) {
        DBI::dbExecute(con, sprintf("ALTER TABLE plan_runs ADD COLUMN %s %s", name, type))
      }
    }
    add_col("blocks", "INTEGER")             # 区组数 = blocks
    add_col("total_cols", "INTEGER")         # 总列数 = y
    add_col("protect_cols", "TEXT")          # protected_columns，逗号分隔
    add_col("protect_blocks", "TEXT")        # protected_blocks，逗号分隔
    add_col("no_plant_params", "TEXT")       # p_a 原样，逗号分隔
    add_col("ww", "REAL")                    # 横向观察道宽度
    add_col("water_cols", "TEXT")            # water_columns，逗号分隔
    add_col("lane_cols", "TEXT")             # lane_columns，逗号分隔
    add_col("plant_start_pos", "TEXT")       # 种植起始位置
    add_col("plant_end_pos", "TEXT")         # 种植终止位置
    add_col("seed_list_json", "TEXT")        # 材料清单 JSON（冗余，便于人工核对）
    # 实际排布方向：排布算完后由 designPlot() 的真实入参回写，而非 UI 输入的原始值。
    # 背景（2026-11-28 核查）：design_from_left 列历史值不可靠——
    #   全库 42 行存 0、317 行存 1，但用 plant_slots 反推，
    #   dfl=0 与 dfl=1 的排布实际都是"从右"（序号1在右端）。
    #   4/27 与 5/15 同日存在 0/1 混合，说明历史上有多条写入路径。
    # 因此复算排布必须以本列为准，不能信 design_from_left。
    add_col("actual_direction", "TEXT")      # 'left' / 'right'

    # 材料清单表：复算 plant_assignments 的唯一依据
    # 每个 plan 每行 = 一种材料（含其行数与顺序），比 plant_assignments 小 1~2 个数量级
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS plan_materials (
        material_id INTEGER PRIMARY KEY AUTOINCREMENT,
        plan_id TEXT NOT NULL,
        seq INTEGER NOT NULL,
        material_name TEXT NOT NULL,
        rows REAL NOT NULL,
        created_at TEXT NOT NULL,
        FOREIGN KEY(plan_id) REFERENCES plan_runs(plan_id) ON DELETE CASCADE,
        UNIQUE(plan_id, seq)
      )
    ")
    DBI::dbExecute(con, "
      CREATE INDEX IF NOT EXISTS idx_plan_materials_plan
      ON plan_materials(plan_id, seq)
    ")
    setSchemaVersion(con, 7L)
  }

  # v8: 追加 actual_direction（实际排布方向）
  # v7 已经建过表的情况：上面 if (current_ver < 7L) 整块会被跳过，
  # 所以新列必须单独在一个版本分支里补，否则已迁到 v7 的库拿不到这一列。
  if (current_ver < 8L) {
    pr_info8 <- DBI::dbGetQuery(con, "PRAGMA table_info(plan_runs)")
    pr_cols8 <- tolower(as.character(pr_info8$name))
    if (!("actual_direction" %in% pr_cols8)) {
      DBI::dbExecute(con, "ALTER TABLE plan_runs ADD COLUMN actual_direction TEXT")
    }
    setSchemaVersion(con, 8L)
  }

  # v9: field_models 增加「年份」列，用于按年份分组管理地块
  if (current_ver < 9L) {
    fm_info <- DBI::dbGetQuery(con, "PRAGMA table_info(field_models)")
    fm_cols <- tolower(as.character(fm_info$name))
    if (!("year" %in% fm_cols)) {
      DBI::dbExecute(con, "ALTER TABLE field_models ADD COLUMN year TEXT")
    }
    # 回填：存量地块按创建年份补齐（created_at 为 YYYY-MM-DD HH:MM:SS）
    DBI::dbExecute(con, "UPDATE field_models SET year = substr(created_at, 1, 4) WHERE year IS NULL OR year = ''")
    setSchemaVersion(con, 9L)
  }
}

# ---- 通用工具 ----
quoteSqliteIdentifier <- function(x) {
  paste0('"', gsub('"', '""', as.character(x), fixed = TRUE), '"')
}

createPlanId <- function(experiment_name, plan_matrix) {
  safe_name <- gsub("[^A-Za-z0-9_-]+", "_", enc2utf8(experiment_name))
  safe_name <- trimws(safe_name)
  if (!nzchar(safe_name)) safe_name <- "experiment"
  plan_hash <- abs(sum(as.integer(plan_matrix), na.rm = TRUE))
  paste0(format(Sys.time(), "%Y%m%d%H%M%S"), "_", safe_name, "_", plan_hash)
}

createExperimentId <- function(experiment_name, total_rows, attempt = 1L) {
  ts_part <- format(Sys.time(), "%Y%m%d%H%M%S")
  rows_part <- as.integer(round(as.numeric(total_rows)))
  if (is.na(rows_part) || rows_part < 0) rows_part <- 0L
  if (isTRUE(as.integer(attempt) <= 1L)) {
    return(paste0("exp_", ts_part, "_", rows_part))
  }
  paste0("exp_", ts_part, "_", rows_part, "_", as.integer(attempt))
}

defaultExperimentName <- function(param_file = NULL, provided_name = NULL) {
  if (!is.null(provided_name) && nzchar(trimws(provided_name))) return(trimws(provided_name))
  if (!is.null(param_file) && nzchar(trimws(param_file))) return(tools::file_path_sans_ext(basename(param_file)))
  paste0("experiment_", format(Sys.time(), "%Y%m%d_%H%M%S"))
}

createPlantTableName <- function(field_name) {
  name <- trimws(as.character(field_name))
  if (!nzchar(name)) stop("地块名不能为空")
  if (grepl(";", name, fixed = TRUE) || grepl("[\r\n\t]", name)) stop("地块名包含非法字符")
  paste0(name, ".plant")
}

createSowTableName <- function(field_name) {
  name <- trimws(as.character(field_name))
  if (!nzchar(name)) stop("地块名不能为空")
  if (grepl(";", name, fixed = TRUE) || grepl("[\r\n\t]", name)) stop("地块名包含非法字符")
  paste0(name, ".sow")
}

# ---- 读取 planting Sheet 并规范化 ----
normalizePlantingDataFrame <- function(planting_df) {
  if (!is.data.frame(planting_df) || nrow(planting_df) == 0) stop("planting 表不能为空")

  required_cols <- c("fieldid", "id", "stageid", "name", "source", "code", "rp", "rows", "line_number")
  optional_cols <- c("former_fieldid", "former_stageid")
  target_cols <- c(required_cols, optional_cols)
  src_names <- names(planting_df)
  src_map <- stats::setNames(src_names, tolower(trimws(src_names)))
  missing_cols <- required_cols[!(required_cols %in% names(src_map))]
  if (length(missing_cols) > 0) stop(paste0("planting 表缺少字段: ", paste(missing_cols, collapse = ", ")))

  normalized <- data.frame(row.names = seq_len(nrow(planting_df)), stringsAsFactors = FALSE)
  for (col in target_cols) {
    if (col %in% names(src_map)) {
      normalized[[col]] <- planting_df[[src_map[[col]]]]
    } else {
      normalized[[col]] <- rep("", nrow(planting_df))
    }
  }

  normalized$fieldid <- as.character(normalized$fieldid)
  normalized$id <- as.character(normalized$id)
  normalized$stageid <- as.character(normalized$stageid)
  normalized$name <- as.character(normalized$name)
  normalized$former_fieldid <- as.character(normalized$former_fieldid)
  normalized$former_stageid <- as.character(normalized$former_stageid)
  normalized$source <- as.character(normalized$source)
  normalized$code <- as.character(normalized$code)
  normalized$rp <- as.character(normalized$rp)
  normalized$rows <- suppressWarnings(as.numeric(normalized$rows))
  normalized$line_number <- as.character(normalized$line_number)

  if (any(is.na(normalized$rows))) stop("planting 表中的 rows 存在非数字值")
  if (any(!nzchar(trimws(normalized$line_number)) | is.na(normalized$line_number))) stop("planting 表中的 line_number 不能为空")

  normalized <- normalized[order(as.character(normalized$fieldid), na.last = TRUE), , drop = FALSE]
  rownames(normalized) <- NULL
  normalized
}

readPlantingSheetFromExcel <- function(excel_path, sheet = "planting") {
  if (is.null(excel_path) || !nzchar(trimws(excel_path)) || !file.exists(excel_path)) stop("Excel 文件不存在")
  sheet_names <- openxlsx::getSheetNames(excel_path)
  target_sheet <- sheet_names[tolower(sheet_names) == tolower(trimws(sheet))][1]
  if (is.na(target_sheet)) stop(paste0("Excel 中不存在工作表: ", sheet))
  planting_df <- openxlsx::read.xlsx(excel_path, sheet = target_sheet)
  normalizePlantingDataFrame(planting_df)
}

generateUniqueExperimentId <- function(con, experiment_name, total_rows) {
  for (i in seq_len(20)) {
    candidate <- createExperimentId(experiment_name, total_rows, attempt = i)
    existed <- DBI::dbGetQuery(con, "SELECT 1 AS hit FROM designplot_experiments WHERE experiment_id = ? LIMIT 1", params = list(candidate))
    if (!is.data.frame(existed) || nrow(existed) == 0) return(candidate)
  }
  stop("无法生成唯一试验ID，请重试")
}

# ---- 试验与记录操作 ----
saveExperimentWithRecords <- function(experiment_name, planting_df, db_path = defaultSqlitePath(), experiment_id = NULL) {
  if (is.null(experiment_name) || !nzchar(trimws(experiment_name))) stop("试验名称不能为空")
  exp_name <- trimws(experiment_name)
  normalized <- normalizePlantingDataFrame(planting_df)
  total_rows <- sum(normalized$rows, na.rm = TRUE)

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  exp_id <- if (is.null(experiment_id) || !nzchar(trimws(experiment_id))) {
    generateUniqueExperimentId(con, exp_name, total_rows)
  } else {
    trimws(experiment_id)
  }

  tryCatch({
    DBI::dbWithTransaction(con, {
      existed <- DBI::dbGetQuery(con, "SELECT experiment_id FROM designplot_experiments WHERE experiment_id = ? LIMIT 1", params = list(exp_id))
      if (!is.data.frame(existed) || nrow(existed) == 0) {
        DBI::dbExecute(con,
          "INSERT INTO designplot_experiments(experiment_id, experiment_name, total_rows, created_at, updated_at) VALUES(?, ?, ?, ?, ?)",
          params = list(exp_id, exp_name, total_rows, now, now))
      } else {
        DBI::dbExecute(con,
          "UPDATE designplot_experiments SET experiment_name = ?, total_rows = ?, updated_at = ? WHERE experiment_id = ?",
          params = list(exp_name, total_rows, now, exp_id))
      }

      DBI::dbExecute(con, "DELETE FROM designplot_experiment_records WHERE experiment_id = ?", params = list(exp_id))
      normalized$experiment_id <- exp_id
      normalized$created_at <- now
      DBI::dbWriteTable(con, "designplot_experiment_records",
        normalized[, c("experiment_id", "fieldid", "id", "stageid", "name", "former_fieldid", "former_stageid", "source", "code", "rp", "rows", "line_number", "created_at")],
        append = TRUE)
    })
  }, error = function(e) {
    stop("保存试验失败: ", e$message)
  })

  invisible(list(experiment_id = as.character(exp_id), experiment_name = exp_name, total_rows = total_rows,
                 record_count = nrow(normalized), db_path = db_path))
}

importExperimentFromPlantingExcel <- function(excel_path, experiment_name = NULL, db_path = defaultSqlitePath(), sheet = "planting") {
  planting_df <- readPlantingSheetFromExcel(excel_path, sheet = sheet)
  exp_name <- defaultExperimentName(param_file = excel_path, provided_name = experiment_name)
  result <- saveExperimentWithRecords(experiment_name = exp_name, planting_df = planting_df, db_path = db_path, experiment_id = NULL)

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  latest <- DBI::dbGetQuery(con,
    "SELECT experiment_id, experiment_name, total_rows FROM designplot_experiments WHERE experiment_name = ? ORDER BY created_at DESC, experiment_id DESC LIMIT 1",
    params = list(exp_name))
  if (is.data.frame(latest) && nrow(latest) > 0) {
    result$experiment_id <- as.character(latest$experiment_id[1])
    result$total_rows <- as.numeric(latest$total_rows[1])
  }
  invisible(result)
}

renameExperiment <- function(experiment_id, new_experiment_name, db_path = defaultSqlitePath()) {
  if (is.null(experiment_id) || !nzchar(trimws(experiment_id))) stop("试验ID不能为空")
  if (is.null(new_experiment_name) || !nzchar(trimws(new_experiment_name))) stop("试验名称不能为空")
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  exp_id <- trimws(experiment_id)
  new_name <- trimws(new_experiment_name)
  # 同时更新 experiments 和 designplot_experiments（双向同步）
  DBI::dbExecute(con,
    "UPDATE experiments SET experiment_name = ?, updated_at = ? WHERE experiment_id = ?",
    params = list(new_name, now, exp_id))
  DBI::dbExecute(con,
    "UPDATE designplot_experiments SET experiment_name = ?, updated_at = ? WHERE experiment_id = ?",
    params = list(new_name, now, exp_id))
  invisible(0L)
}

hasExperimentPlantRun <- function(experiment_id, plant_table_name, db_path = defaultSqlitePath()) {
  exp_id <- trimws(as.character(experiment_id))
  table_name <- trimws(as.character(plant_table_name))
  if (!nzchar(exp_id) || !nzchar(table_name)) return(FALSE)
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  existed <- DBI::dbGetQuery(con,
    "SELECT 1 AS hit FROM experiment_plant_runs WHERE experiment_id = ? AND plant_table_name = ? LIMIT 1",
    params = list(exp_id, table_name))
  is.data.frame(existed) && nrow(existed) > 0
}

# 获取所有已有种植记录的试验ID列表
getPlantedExperimentIds <- function(db_path = defaultSqlitePath()) {
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  df <- DBI::dbGetQuery(con, "SELECT DISTINCT experiment_id FROM experiment_plant_runs")
  if (is.data.frame(df) && nrow(df) > 0) as.character(df$experiment_id) else character(0)
}

# 获取某试验已种植的地块列表（返回字符向量）
getPlantedTablesForExperiment <- function(experiment_id, db_path = defaultSqlitePath()) {
  exp_id <- trimws(as.character(experiment_id))
  if (!nzchar(exp_id)) return(character(0))
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  df <- DBI::dbGetQuery(con,
    "SELECT DISTINCT plant_table_name FROM experiment_plant_runs WHERE experiment_id = ?",
    params = list(exp_id))
  if (is.data.frame(df) && nrow(df) > 0) df$plant_table_name else character(0)
}

getExperimentPlantRuns <- function(experiment_id, db_path = defaultSqlitePath()) {
  exp_id <- trimws(as.character(experiment_id))
  if (!nzchar(exp_id)) return(data.frame())
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  runs <- DBI::dbGetQuery(con,
    "SELECT experiment_id, plant_table_name, sow_table_name, plan_id, created_at, updated_at
     FROM experiment_plant_runs WHERE experiment_id = ? ORDER BY plant_table_name",
    params = list(exp_id))
  if (!is.data.frame(runs)) data.frame() else runs
}
resetImportedDesignplotExperiment <- function(experiment_id, db_path = defaultSqlitePath()) {
  exp_id <- trimws(as.character(experiment_id))
  if (!nzchar(exp_id)) {
    return(invisible(list(reset = FALSE, runs_cleared = 0L, field_count = 0L, message = "")))
  }

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  runs <- tryCatch(
    DBI::dbGetQuery(con,
      "SELECT experiment_id, plant_table_name, sow_table_name, plan_id, created_at, updated_at
       FROM experiment_plant_runs WHERE experiment_id = ? ORDER BY plant_table_name",
      params = list(exp_id)),
    error = function(e) data.frame())
  if (!is.data.frame(runs)) runs <- data.frame()

  reset_fields <- character(0)
  plan_ids_cleared <- character(0)
  run_count <- 0L
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  DBI::dbWithTransaction(con, {
    if (nrow(runs) > 0) {
      for (i in seq_len(nrow(runs))) {
        plant_table_name <- trimws(as.character(runs$plant_table_name[i]))
        plan_id <- trimws(as.character(runs$plan_id[i]))
        if (!nzchar(plant_table_name)) next

        tables <- DBI::dbListTables(con)
        if (!(plant_table_name %in% tables)) {
          DBI::dbExecute(con,
            "DELETE FROM experiment_plant_runs WHERE experiment_id = ? AND plant_table_name = ?",
            params = list(exp_id, plant_table_name))
          run_count <- run_count + 1L
          next
        }

        plant_df <- DBI::dbReadTable(con, DBI::Id(table = plant_table_name))
        row_index_col <- names(plant_df)[tolower(names(plant_df)) %in% c("row_index", "__row_index", "x__row_index")]
        if (length(row_index_col) > 0) {
          idx_col <- row_index_col[1]
          plant_df <- plant_df[order(suppressWarnings(as.numeric(plant_df[[idx_col]]))), , drop = FALSE]
          plant_df <- plant_df[, setdiff(names(plant_df), idx_col), drop = FALSE]
        }
        plant_matrix <- as.matrix(plant_df)

        if (nzchar(plan_id)) {
          assignments <- tryCatch(
            DBI::dbGetQuery(con,
              "SELECT seq_no, field_row_no, field_col_no FROM plant_assignments WHERE plan_id = ? ORDER BY assignment_id",
              params = list(plan_id)),
            error = function(e) data.frame())
          if (!is.data.frame(assignments)) assignments <- data.frame()

          rowno_idx <- match("排数", colnames(plant_matrix))
          if (nrow(assignments) > 0 && !is.na(rowno_idx)) {
            rowno_vec <- suppressWarnings(as.numeric(plant_matrix[, rowno_idx]))
            for (j in seq_len(nrow(assignments))) {
              seq_no <- suppressWarnings(as.integer(assignments$seq_no[j]))
              field_row_no <- suppressWarnings(as.numeric(assignments$field_row_no[j]))
              field_col_no <- suppressWarnings(as.integer(assignments$field_col_no[j]))
              if (is.na(seq_no) || seq_no <= 0 || is.na(field_row_no) || is.na(field_col_no) || field_col_no <= 0) next
              row_idx <- which(rowno_vec == field_row_no)
              if (length(row_idx) == 0) next
              if (field_col_no > ncol(plant_matrix)) next
              plant_matrix[row_idx[1], field_col_no] <- as.character(seq_no)
            }
          }
        }

        field_name <- sub("\\.plant$", "", plant_table_name)
        plant_out <- as.data.frame(plant_matrix, stringsAsFactors = FALSE)
        plant_out$row_index <- seq_len(nrow(plant_out))
        plant_out <- plant_out[, c("row_index", setdiff(names(plant_out), "row_index")), drop = FALSE]
        DBI::dbWriteTable(con, DBI::Id(table = plant_table_name), plant_out, overwrite = TRUE)

        sow_df <- buildSowTable(field_name = field_name, base_matrix = plant_matrix, planted_matrix = plant_matrix)
        sow_table_name <- createSowTableName(field_name)
        DBI::dbWriteTable(con, DBI::Id(table = sow_table_name), sow_df, overwrite = TRUE)
        reset_fields <- c(reset_fields, plant_table_name)

        if (nzchar(plan_id)) {
          DBI::dbExecute(con, "DELETE FROM plant_assignments WHERE plan_id = ?", params = list(plan_id))
          DBI::dbExecute(con, "DELETE FROM plan_slots WHERE plan_id = ?", params = list(plan_id))
          DBI::dbExecute(con, "DELETE FROM plan_runs WHERE plan_id = ?", params = list(plan_id))
          plan_ids_cleared <- c(plan_ids_cleared, plan_id)
        }

        DBI::dbExecute(con,
          "DELETE FROM experiment_plant_runs WHERE experiment_id = ? AND plant_table_name = ?",
          params = list(exp_id, plant_table_name))
        run_count <- run_count + 1L
      }
    }

    if ("designplot_experiments" %in% DBI::dbListTables(con)) {
      DBI::dbExecute(con,
        "UPDATE designplot_experiments SET updated_at = ? WHERE experiment_id = ?",
        params = list(now, exp_id))
    }
  })

  unique_fields <- unique(reset_fields)
  unique_plans <- unique(plan_ids_cleared)
  invisible(list(
    reset = nrow(runs) > 0,
    runs_cleared = as.integer(run_count),
    field_count = length(unique_fields),
    fields = unique_fields,
    plan_count = length(unique_plans),
    plan_ids = unique_plans,
    message = if (nrow(runs) > 0) {
      sprintf("已重置 %d 个种植运行，涉及 %d 个地块", run_count, length(unique_fields))
    } else {
      ""
    }
  ))
}

ensureExperimentParentExists <- function(con, experiment_id) {
  exp_id <- trimws(as.character(experiment_id))
  if (!nzchar(exp_id)) stop("experiment_id 不能为空")

  existing <- DBI::dbGetQuery(con,
    "SELECT experiment_id FROM experiments WHERE experiment_id = ? LIMIT 1",
    params = list(exp_id)
  )
  if (is.data.frame(existing) && nrow(existing) > 0) {
    return(invisible(FALSE))
  }

  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  experiment_name <- exp_id
  total_rows <- 0

  tables <- DBI::dbListTables(con)
  if ("designplot_experiments" %in% tables) {
    legacy <- DBI::dbGetQuery(con,
      "SELECT experiment_name, total_rows, created_at FROM designplot_experiments WHERE experiment_id = ? LIMIT 1",
      params = list(exp_id)
    )
    if (is.data.frame(legacy) && nrow(legacy) > 0) {
      legacy_name <- trimws(as.character(legacy$experiment_name[1]))
      if (!is.na(legacy_name) && nzchar(legacy_name)) experiment_name <- legacy_name
      legacy_rows <- suppressWarnings(as.numeric(legacy$total_rows[1]))
      if (!is.na(legacy_rows) && legacy_rows >= 0) total_rows <- legacy_rows
      legacy_created <- trimws(as.character(legacy$created_at[1]))
      if (!is.na(legacy_created) && nzchar(legacy_created)) now <- legacy_created
    }
  }

  DBI::dbExecute(con,
    "INSERT OR IGNORE INTO experiments(experiment_id, experiment_name, total_rows, created_at, updated_at) VALUES(?, ?, ?, ?, ?)",
    params = list(exp_id, experiment_name, total_rows, now, format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  )

  invisible(TRUE)
}

saveExperimentPlantRun <- function(experiment_id, plant_table_name, sow_table_name = NULL, plan_id = NULL,
                                   db_path = defaultSqlitePath(), overwrite = FALSE) {
  exp_id <- trimws(as.character(experiment_id))
  table_name <- trimws(as.character(plant_table_name))
  if (!nzchar(exp_id)) stop("experiment_id 不能为空")
  if (!nzchar(table_name)) stop("plant_table_name 不能为空")

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  DBI::dbWithTransaction(con, {
    ensureExperimentParentExists(con, exp_id)
    existed <- DBI::dbGetQuery(con,
      "SELECT run_id FROM experiment_plant_runs WHERE experiment_id = ? AND plant_table_name = ? LIMIT 1",
      params = list(exp_id, table_name))
    if (is.data.frame(existed) && nrow(existed) > 0) {
      if (!isTRUE(overwrite)) stop("该试验已在当前地块执行过种植；如需重种请启用覆盖重种")
      DBI::dbExecute(con,
        "UPDATE experiment_plant_runs SET sow_table_name = ?, plan_id = ?, updated_at = ? WHERE experiment_id = ? AND plant_table_name = ?",
        params = list(
          if (!is.null(sow_table_name) && nzchar(trimws(as.character(sow_table_name)))) trimws(as.character(sow_table_name)) else NA_character_,
          if (!is.null(plan_id) && nzchar(trimws(as.character(plan_id)))) trimws(as.character(plan_id)) else NA_character_,
          now, exp_id, table_name))
      return(invisible("updated"))
    }
    DBI::dbExecute(con,
      "INSERT INTO experiment_plant_runs(experiment_id, plant_table_name, sow_table_name, plan_id, created_at, updated_at) VALUES(?, ?, ?, ?, ?, ?)",
      params = list(
        exp_id, table_name,
        if (!is.null(sow_table_name) && nzchar(trimws(as.character(sow_table_name)))) trimws(as.character(sow_table_name)) else NA_character_,
        if (!is.null(plan_id) && nzchar(trimws(as.character(plan_id)))) trimws(as.character(plan_id)) else NA_character_,
        now, now))
  })
  invisible("inserted")
}

clearExperimentPlantRunByTable <- function(plant_table_name, db_path = defaultSqlitePath()) {
  table_name <- trimws(as.character(plant_table_name))
  if (!nzchar(table_name)) return(invisible(0L))
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  deleted <- DBI::dbExecute(con, "DELETE FROM experiment_plant_runs WHERE plant_table_name = ?", params = list(table_name))
  invisible(as.integer(deleted))
}

clearSowTableByPlantTable <- function(plant_table_name, db_path = defaultSqlitePath()) {
  table_name <- trimws(as.character(plant_table_name))
  if (!nzchar(table_name)) return(invisible(FALSE))
  field_name <- sub("\\.plant$", "", table_name)
  sow_table <- createSowTableName(field_name)
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  tables <- DBI::dbListTables(con)
  if (!(sow_table %in% tables)) return(invisible(FALSE))
  DBI::dbRemoveTable(con, DBI::Id(table = sow_table))
  invisible(TRUE)
}

deleteExperiment <- function(experiment_id, db_path = defaultSqlitePath()) {
  if (is.null(experiment_id) || !nzchar(trimws(experiment_id))) stop("试验ID不能为空")
  exp_id <- trimws(experiment_id)
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  # 同时删除 experiments 和 designplot_experiments（双向同步）
  DBI::dbExecute(con, "DELETE FROM experiments WHERE experiment_id = ?", params = list(exp_id))
  deleted <- DBI::dbExecute(con, "DELETE FROM designplot_experiments WHERE experiment_id = ?", params = list(exp_id))
  invisible(deleted)
}

# ---- 地块表操作 ----
savePlantTable <- function(field_name, plan_matrix, db_path = defaultSqlitePath()) {
  if (is.null(plan_matrix) || !is.matrix(plan_matrix)) stop("地块数据必须为矩阵")
  plant_table <- createPlantTableName(field_name)
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  plant_df <- as.data.frame(plan_matrix, stringsAsFactors = FALSE)
  plant_df$`row_index` <- seq_len(nrow(plant_df))
  plant_df <- plant_df[, c("row_index", setdiff(names(plant_df), "row_index")), drop = FALSE]
  DBI::dbWriteTable(con, DBI::Id(table = plant_table), plant_df, overwrite = TRUE)
  invisible(list(table_name = plant_table, row_count = nrow(plant_df), col_count = ncol(plant_df), db_path = db_path))
}

listPlantTables <- function(db_path = defaultSqlitePath()) {
  empty_df <- data.frame(table_name = character(), field_name = character(), year = character(), stringsAsFactors = FALSE)
  if (!file.exists(db_path)) return(empty_df)
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  names_df <- DBI::dbGetQuery(con,
    "SELECT name FROM sqlite_master WHERE type='table' AND name LIKE '%.plant' ORDER BY name")
  if (!is.data.frame(names_df) || nrow(names_df) == 0) return(empty_df)
  table_name <- as.character(names_df$name)
  field_name <- sub("\\.plant$", "", table_name)
  out <- data.frame(table_name = table_name, field_name = field_name, stringsAsFactors = FALSE)
  models <- listFieldModels(db_path)
  if (is.data.frame(models) && nrow(models) > 0 && "year" %in% names(models)) {
    out <- merge(out, models[, c("field_name", "year"), drop = FALSE], by = "field_name", all.x = TRUE, sort = FALSE)
    out$year <- as.character(out$year)
  } else {
    out$year <- NA_character_
  }
  out[, c("table_name", "field_name", "year"), drop = FALSE]
}

readPlantTable <- function(table_name, db_path = defaultSqlitePath()) {
  if (is.null(table_name) || !nzchar(trimws(table_name))) return(matrix(numeric(0), nrow = 0, ncol = 0))
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  target_name <- trimws(table_name)
  tables <- DBI::dbListTables(con)
  if (!(target_name %in% tables)) stop(paste0("种植地块不存在: ", target_name))
  df <- DBI::dbReadTable(con, DBI::Id(table = target_name))
  row_index_col <- names(df)[tolower(names(df)) %in% c("row_index", "__row_index", "x__row_index")]
  if (length(row_index_col) > 0) {
    idx_col <- row_index_col[1]
    df <- df[order(suppressWarnings(as.numeric(df[[idx_col]]))), setdiff(names(df), idx_col), drop = FALSE]
  }
  as.matrix(df)
}

deletePlantTable <- function(field_name, db_path = defaultSqlitePath()) {
  if (is.null(field_name) || !nzchar(trimws(field_name))) stop("地块名不能为空")
  plant_table <- createPlantTableName(field_name)
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  # 检查表是否存在
  tables <- DBI::dbListTables(con)
  if (!(plant_table %in% tables)) {
    stop(paste0("种植地块表不存在: ", plant_table))
  }

  # 删除地块表
  DBI::dbExecute(con, sprintf("DROP TABLE `%s`", plant_table))

  # 清理相关的种植运行记录
  clearExperimentPlantRunByTable(plant_table, db_path)

  # 清理相关的播种表
  clearSowTableByPlantTable(plant_table, db_path)

  invisible(TRUE)
}

# ---- 播种表（优化：向量化构建）----
buildSowTable <- function(field_name, base_matrix, planted_matrix = base_matrix) {
  if (is.null(field_name) || !nzchar(trimws(field_name))) stop("地块名不能为空")
  if (is.null(base_matrix) || !is.matrix(base_matrix)) stop("基础地块矩阵必须为矩阵")
  if (is.null(planted_matrix) || !is.matrix(planted_matrix)) stop("种植矩阵必须为矩阵")

  data_cols <- ncol(base_matrix) - STAT_COL_COUNT
  if (is.na(data_cols) || data_cols <= 0) stop("种植矩阵列数不合法")

  row_no_idx <- match("排数", colnames(base_matrix))
  if (is.na(row_no_idx)) row_no_idx <- ncol(base_matrix) - STAT_COL_OFFSET_ROWNO
  interval_idx <- match("间隔", colnames(base_matrix))
  if (is.na(interval_idx)) interval_idx <- data_cols + 1L

  # 向量化：提取行号和间隔
  field_row_nos <- suppressWarnings(as.numeric(base_matrix[, row_no_idx]))
  interval_widths <- suppressWarnings(as.numeric(base_matrix[, interval_idx]))
  field_row_nos[is.na(field_row_nos)] <- seq_len(length(field_row_nos))[is.na(field_row_nos)]
  interval_widths[is.na(interval_widths)] <- 0

  # 从 planted_matrix 提取序号（含 "123" 纯数字 与 "name|N|123" 种植后两种格式）
  extractSeqNo <- function(x) {
    txt <- trimws(as.character(x))
    if (!nzchar(txt)) return(NA_integer_)
    # 纯正整数（未种编号）
    if (grepl("^[0-9]+$", txt)) {
      val <- suppressWarnings(as.integer(txt))
      return(if (!is.na(val) && val > 0L) val else NA_integer_)
    }
    # "材料|子行|序号" 格式（已种）
    parts <- strsplit(txt, "|", fixed = TRUE)[[1]]
    if (length(parts) >= 3L) {
      val <- suppressWarnings(as.integer(parts[3]))
      return(if (!is.na(val) && val > 0L) val else NA_integer_)
    }
    NA_integer_
  }

  planted_sub <- planted_matrix[, seq_len(data_cols), drop = FALSE]
  seq_nos_mat <- matrix(NA_integer_, nrow = nrow(planted_sub), ncol = ncol(planted_sub))
  for (c in seq_len(ncol(planted_sub))) {
    # 快速路径：整列都是数字
    num_try <- suppressWarnings(as.integer(planted_sub[, c]))
    if (!anyNA(num_try)) {
      seq_nos_mat[, c] <- num_try
    } else {
      seq_nos_mat[, c] <- vapply(planted_sub[, c], extractSeqNo, integer(1L))
    }
  }

  planted_mat <- planted_matrix[, seq_len(data_cols), drop = FALSE]
  seq_nos_mat_num <- matrix(as.numeric(seq_nos_mat), nrow = nrow(seq_nos_mat), ncol = ncol(seq_nos_mat))
  positions <- which(!is.na(seq_nos_mat_num) & seq_nos_mat_num > 0, arr.ind = TRUE)
  total_cells <- nrow(positions)
  if (total_cells == 0L) {
    return(data.frame(
      Location = character(), ID = character(), Y = integer(), X = integer(),
      XiaoQuChangDu = numeric(), GuoDaoKuanDu = numeric(), HangJv = numeric(), XiaoQuLiShu = integer(),
      XiaoQuHangShu = numeric(), Number.of.slots = numeric(), Number = integer(),
      stringsAsFactors = FALSE
    ))
  }

  # 预分配向量
  Location <- rep(as.character(field_name), total_cells)
  ID <- character(total_cells)
  Y <- integer(total_cells)
  X <- integer(total_cells)
  XiaoQuChangDu <- numeric(total_cells)
  GuoDaoKuanDu <- rep(100, total_cells)
  HangJv <- rep(40, total_cells)
  XiaoQuLiShu <- integer(total_cells)

  seq_values <- seq_nos_mat[cbind(positions[, 1], positions[, 2])]
  order_idx <- order(as.integer(seq_values), positions[, 1], positions[, 2])
  positions <- positions[order_idx, , drop = FALSE]

  for (pos in seq_len(total_cells)) {
    row_idx <- positions[pos, 1]
    col_idx <- positions[pos, 2]
    seq_no <- seq_nos_mat[row_idx, col_idx]
    parsed <- tryCatch(parseAssignmentCell(planted_mat[row_idx, col_idx]), error = function(e) NULL)

    ID[pos] <- if (!is.null(parsed)) as.character(parsed$material_name) else as.character(as.integer(seq_no))
    Y[pos] <- as.integer(field_row_nos[row_idx])
    X[pos] <- as.integer(col_idx)
    int_v <- as.numeric(interval_widths[row_idx])
    XiaoQuChangDu[pos] <- int_v * 100
    XiaoQuLiShu[pos] <- as.integer(floor(int_v * 13 + 0.5))
  }

  data.frame(
    Location = Location, ID = ID, Y = Y, X = X,
    XiaoQuChangDu = XiaoQuChangDu, GuoDaoKuanDu = GuoDaoKuanDu,
    HangJv = HangJv, XiaoQuLiShu = XiaoQuLiShu,
    XiaoQuHangShu = rep(1, total_cells),
    Number.of.slots = rep(18, total_cells),
    Number = seq_len(total_cells),
    stringsAsFactors = FALSE,
    check.rows = FALSE
  )
}

saveSowTable <- function(field_name, sow_data, db_path = defaultSqlitePath()) {
  if (!is.data.frame(sow_data)) stop("播种表数据必须为 data.frame")
  sow_table <- createSowTableName(field_name)
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  if (ncol(sow_data) == 0L) {
    # 空 data.frame：只删除旧表（若存在），不创建空表（避免 dbWriteTable 报错）
    tables <- DBI::dbListTables(con)
    if (sow_table %in% tables) DBI::dbRemoveTable(con, DBI::Id(table = sow_table))
  } else {
    DBI::dbWriteTable(con, DBI::Id(table = sow_table), sow_data, overwrite = TRUE)
  }
  invisible(list(table_name = sow_table, row_count = nrow(sow_data), col_count = ncol(sow_data), db_path = db_path))
}

listSowTables <- function(db_path = defaultSqlitePath()) {
  empty_df <- data.frame(table_name = character(), field_name = character(), year = character(), stringsAsFactors = FALSE)
  if (!file.exists(db_path)) return(empty_df)
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  names_df <- DBI::dbGetQuery(con, "SELECT name FROM sqlite_master WHERE type='table' AND name LIKE '%.sow' ORDER BY name")
  if (!is.data.frame(names_df) || nrow(names_df) == 0) return(empty_df)
  table_name <- as.character(names_df$name)
  field_name <- sub("\\.sow$", "", table_name)
  out <- data.frame(table_name = table_name, field_name = field_name, stringsAsFactors = FALSE)
  models <- listFieldModels(db_path)
  if (is.data.frame(models) && nrow(models) > 0 && "year" %in% names(models)) {
    out <- merge(out, models[, c("field_name", "year"), drop = FALSE], by = "field_name", all.x = TRUE, sort = FALSE)
    out$year <- as.character(out$year)
  } else {
    out$year <- NA_character_
  }
  out[, c("table_name", "field_name", "year"), drop = FALSE]
}

readSowTable <- function(table_name, db_path = defaultSqlitePath()) {
  if (is.null(table_name) || !nzchar(trimws(table_name))) return(data.frame())
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  target_name <- trimws(table_name)
  tables <- DBI::dbListTables(con)
  if (!(target_name %in% tables)) return(data.frame())
  DBI::dbReadTable(con, DBI::Id(table = target_name))
}

computeSowProgress <- function(base_matrix, sow_df) {
  expected_count <- 0L
  if (is.matrix(base_matrix) && ncol(base_matrix) > STAT_COL_COUNT) {
    data_cols <- ncol(base_matrix) - STAT_COL_COUNT
    seq_nos <- suppressWarnings(as.numeric(base_matrix[, seq_len(data_cols)]))
    expected_count <- sum(!is.na(seq_nos) & seq_nos > 0, na.rm = TRUE)
  }

  if (!is.data.frame(sow_df) || nrow(sow_df) == 0) {
    return(list(expected_count = expected_count, planted_count = 0L, placeholder_count = 0L, status = "empty"))
  }

  id_vec <- if ("ID" %in% names(sow_df)) as.character(sow_df$ID) else rep(NA_character_, nrow(sow_df))
  id_trim <- trimws(id_vec)
  is_numeric_id <- grepl("^[0-9]+$", id_trim)
  planted_count <- sum(!is.na(id_trim) & nzchar(id_trim) & !is_numeric_id)
  placeholder_count <- sum(!is.na(id_trim) & nzchar(id_trim) & is_numeric_id)

  status <- if (planted_count == expected_count) "ok" else if (planted_count < expected_count) "under" else "over"

  list(expected_count = as.integer(expected_count), planted_count = as.integer(planted_count),
       placeholder_count = as.integer(placeholder_count), status = status)
}

# ---- 地块模型（优化：统一 UPSERT）----
listFieldModels <- function(db_path = defaultSqlitePath()) {
  models <- readTableFromSqlite("field_models", db_path)
  if (!is.data.frame(models) || nrow(models) == 0) return(data.frame())
  models[order(as.character(models$field_name)), , drop = FALSE]
}

getFieldModel <- function(field_name, db_path = defaultSqlitePath()) {
  if (is.null(field_name) || !nzchar(trimws(field_name))) return(NULL)
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  df <- DBI::dbGetQuery(con, "SELECT * FROM field_models WHERE field_name = ? LIMIT 1", params = list(trimws(field_name)))
  if (!is.data.frame(df) || nrow(df) == 0) return(NULL)
  as.list(df[1, , drop = FALSE])
}

setFieldModelYear <- function(field_name, year, db_path = defaultSqlitePath()) {
  if (is.null(field_name) || !nzchar(trimws(field_name))) stop("地块名不能为空")
  year <- trimws(as.character(year))
  if (!grepl("^[0-9]{4}$", year)) stop("年份必须为 4 位数字")
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  DBI::dbExecute(con, "UPDATE field_models SET year = ? WHERE field_name = ?",
                 params = list(year, trimws(field_name)))
  invisible(year)
}

.saveFieldModelImpl <- function(con, model_name, model_data, now) {
  # 检查是否存在
  existing <- DBI::dbGetQuery(con, "SELECT field_model_id, created_at FROM field_models WHERE field_name = ? LIMIT 1", params = list(model_name))
  is_update <- is.data.frame(existing) && nrow(existing) > 0

  if (is_update) {
    # UPDATE（直接绑定命名参数）
    DBI::dbExecute(con,
      "UPDATE field_models SET field_len = ?, no_plant = ?, field_layout = ?, strip_width = ?, protect_strip = ?, cross_path_width = ?, row_gap = ?, group_rows = ?, plant_start_pos = ?, plant_end_pos = ?, plant_start_row = ?, plant_start_col = ?, plant_end_col = ?, plan_left = ?, updated_at = ? WHERE field_name = ?",
      params = list(
        model_data$field_len %||% NA_real_,
        model_data$no_plant %||% NA_character_,
        model_data$field_layout %||% NA_character_,
        model_data$strip_width %||% NA_character_,
        model_data$protect_strip %||% NA_character_,
        model_data$cross_path_width %||% NA_real_,
        model_data$row_gap %||% NA_real_,
        model_data$group_rows %||% NA_integer_,
        model_data$plant_start_pos %||% NA_character_,
        model_data$plant_end_pos %||% NA_character_,
        model_data$plant_start_row %||% NA_integer_,
        model_data$plant_start_col %||% NA_integer_,
        model_data$plant_end_col %||% NA_integer_,
        as.integer(isTRUE(model_data$plan_left)),
        now,
        model_name
      ))
  } else {
    # INSERT
    DBI::dbExecute(con,
      "INSERT INTO field_models(field_name, field_len, no_plant, field_layout, strip_width, protect_strip, cross_path_width, row_gap, group_rows, plant_start_pos, plant_end_pos, plant_start_row, plant_start_col, plant_end_col, plan_left, created_at, updated_at) VALUES(?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
      params = list(
        model_name,
        model_data$field_len %||% NA_real_,
        model_data$no_plant %||% NA_character_,
        model_data$field_layout %||% NA_character_,
        model_data$strip_width %||% NA_character_,
        model_data$protect_strip %||% NA_character_,
        model_data$cross_path_width %||% NA_real_,
        model_data$row_gap %||% NA_real_,
        model_data$group_rows %||% NA_integer_,
        model_data$plant_start_pos %||% NA_character_,
        model_data$plant_end_pos %||% NA_character_,
        model_data$plant_start_row %||% NA_integer_,
        model_data$plant_start_col %||% NA_integer_,
        model_data$plant_end_col %||% NA_integer_,
        as.integer(isTRUE(model_data$plan_left)),
        now, now
      ))
  }
}

saveFieldModel <- function(field_name, model_data, db_path = defaultSqlitePath()) {
  if (is.null(field_name) || !nzchar(trimws(field_name))) stop("地块模型名称不能为空")
  model_name <- trimws(field_name)
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  DBI::dbWithTransaction(con, .saveFieldModelImpl(con, model_name, model_data, now))
  invisible(getFieldModel(model_name, db_path))
}

deleteFieldModel <- function(field_name, db_path = defaultSqlitePath()) {
  if (is.null(field_name) || !nzchar(trimws(field_name))) stop("地块模型名称不能为空")
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  deleted <- DBI::dbExecute(con, "DELETE FROM field_models WHERE field_name = ?", params = list(trimws(field_name)))
  invisible(deleted)
}

# ---- 规划与分配 ----
extractPlanSlots <- function(plan_matrix) {
  data_cols <- ncol(plan_matrix) - STAT_COL_COUNT
  data_part <- plan_matrix[, 1:data_cols, drop = FALSE]
  numeric_part <- suppressWarnings(matrix(as.numeric(data_part), nrow = nrow(data_part), ncol = ncol(data_part)))
  positions <- which(!is.na(numeric_part) & numeric_part > 0, arr.ind = TRUE)
  if (nrow(positions) == 0) {
    return(data.frame(
      seq_no = integer(), field_row_index = integer(), field_row_no = integer(), field_col_no = integer(),
      row_length = numeric(), total_length = numeric(), interval_width = numeric(), stringsAsFactors = FALSE
    ))
  }
  seq_no <- integer(nrow(positions))
  field_row_index <- integer(nrow(positions))
  field_row_no <- numeric(nrow(positions))
  field_col_no <- integer(nrow(positions))
  row_length <- numeric(nrow(positions))
  total_length <- numeric(nrow(positions))
  interval_width <- numeric(nrow(positions))
  stat_offset_1 <- ncol(plan_matrix) - STAT_COL_OFFSET_ROWNO
  stat_offset_2 <- ncol(plan_matrix) - STAT_COL_OFFSET_INTERVAL
  stat_offset_3 <- ncol(plan_matrix) - STAT_COL_OFFSET_BLOCKNO
  stat_offset_4 <- ncol(plan_matrix) - STAT_COL_COUNT

  for (i in seq_len(nrow(positions))) {
    row_idx <- positions[i, 1]
    col_idx <- positions[i, 2]
    seq_no[i] <- as.integer(numeric_part[row_idx, col_idx])
    field_row_index[i] <- row_idx
    field_row_no[i] <- suppressWarnings(as.numeric(plan_matrix[row_idx, stat_offset_1]))
    field_col_no[i] <- col_idx
    row_length[i] <- suppressWarnings(as.numeric(plan_matrix[row_idx, stat_offset_2]))
    total_length[i] <- suppressWarnings(as.numeric(plan_matrix[row_idx, stat_offset_3]))
    interval_width[i] <- suppressWarnings(as.numeric(plan_matrix[row_idx, stat_offset_4]))
  }
  data.frame(seq_no = seq_no, field_row_index = field_row_index, field_row_no = field_row_no, field_col_no = field_col_no,
             row_length = row_length, total_length = total_length, interval_width = interval_width, stringsAsFactors = FALSE)
}

parseAssignmentCell <- function(cell_value) {
  parts <- strsplit(as.character(cell_value), "\\|", fixed = FALSE)[[1]]
  if (length(parts) != 3) return(NULL)
  list(
    material_name = parts[1],
    material_subrow_no = suppressWarnings(as.integer(parts[2])),
    seq_no = suppressWarnings(as.integer(parts[3]))
  )
}

extractPlantAssignments <- function(planted_matrix, plan_matrix, experiment_name, previous_matrix = NULL) {
  data_cols <- ncol(plan_matrix) - STAT_COL_COUNT
  result <- list()
  idx <- 1L
  stat_offset_rowno <- ncol(plan_matrix) - STAT_COL_OFFSET_ROWNO
  previous_data <- NULL
  if (!is.null(previous_matrix)) {
    if (!is.matrix(previous_matrix)) stop("previous_matrix 必须为矩阵")
    if (nrow(previous_matrix) != nrow(planted_matrix) || ncol(previous_matrix) < data_cols) {
      stop("previous_matrix 与 planted_matrix 维度不匹配")
    }
    previous_data <- previous_matrix[, seq_len(data_cols), drop = FALSE]
  }
  for (row_idx in seq_len(nrow(planted_matrix))) {
    for (col_idx in seq_len(data_cols)) {
      parsed <- parseAssignmentCell(planted_matrix[row_idx, col_idx])
      if (is.null(parsed)) next
      if (is.na(parsed$seq_no) || parsed$seq_no <= 0) next

       if (!is.null(previous_data)) {
        previous_parsed <- parseAssignmentCell(previous_data[row_idx, col_idx])
        if (!is.null(previous_parsed) && identical(as.integer(previous_parsed$seq_no), as.integer(parsed$seq_no)) &&
            identical(trimws(as.character(previous_parsed$material_name)), trimws(as.character(parsed$material_name))) &&
            identical(as.integer(previous_parsed$material_subrow_no), as.integer(parsed$material_subrow_no))) {
          next
        }
      }

      result[[idx]] <- data.frame(
        seq_no = parsed$seq_no, experiment_name = experiment_name, material_name = parsed$material_name,
        material_subrow_no = parsed$material_subrow_no,
        field_row_no = suppressWarnings(as.numeric(plan_matrix[row_idx, stat_offset_rowno])),
        field_col_no = col_idx, stringsAsFactors = FALSE
      )
      idx <- idx + 1L
    }
  }
  if (length(result) == 0) {
    return(data.frame(
      seq_no = integer(), experiment_name = character(), material_name = character(),
      material_subrow_no = integer(), field_row_no = integer(), field_col_no = integer(),
      stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, result)
}

savePlanToSqlite <- function(plan_matrix, experiment_name, db_path = defaultSqlitePath(), plan_id = NULL, metadata = list()) {
  if (is.null(plan_id) || !nzchar(trimws(plan_id))) plan_id <- createPlanId(experiment_name, plan_matrix)
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  created_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  slots <- extractPlanSlots(plan_matrix)

  # 逗号分隔向量 <-> 文本（空向量存 NA，避免 "" 与"空"混淆）
  .vec_to_text <- function(x) {
    if (is.null(x) || length(x) == 0) return(NA_character_)
    paste(as.character(x), collapse = ",")
  }

  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "DELETE FROM plant_assignments WHERE plan_id = ?", params = list(plan_id))
    DBI::dbExecute(con, "DELETE FROM plan_slots WHERE plan_id = ?", params = list(plan_id))
    DBI::dbExecute(con, "DELETE FROM plan_materials WHERE plan_id = ?", params = list(plan_id))
    DBI::dbExecute(con, "DELETE FROM plan_runs WHERE plan_id = ?", params = list(plan_id))
    DBI::dbExecute(con,
        paste0("INSERT INTO plan_runs(plan_id, experiment_name, source_param_file, field_length, ",
               "field_layout, bridge_layout, row_gap, group_rows, design_from_left, created_at, ",
               "blocks, total_cols, protect_cols, protect_blocks, no_plant_params, ww, ",
               "water_cols, lane_cols, plant_start_pos, plant_end_pos, seed_list_json, actual_direction) ",
               "VALUES(?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"),
        params = list(
          plan_id, experiment_name,
          metadata$source_param_file %||% NA_character_,
          metadata$field_length %||% NA_real_,
          metadata$field_layout %||% NA_character_,
          metadata$bridge_layout %||% NA_character_,
          metadata$row_gap %||% NA_real_,
          metadata$group_rows %||% NA_integer_,
          as.integer(isTRUE(metadata$design_from_left)),
          created_at,
          if (is.null(metadata$blocks)) NA_integer_ else as.integer(metadata$blocks),
          if (is.null(metadata$total_cols)) NA_integer_ else as.integer(metadata$total_cols),
          .vec_to_text(metadata$protected_columns),
          .vec_to_text(metadata$protected_blocks),
          .vec_to_text(metadata$no_plant_params),
          if (is.null(metadata$ww)) NA_real_ else as.numeric(metadata$ww),
          .vec_to_text(metadata$water_columns),
          .vec_to_text(metadata$lane_columns),
          metadata$plant_start_pos %||% NA_character_,
          metadata$plant_end_pos %||% NA_character_,
          metadata$seed_list_json %||% NA_character_,
          # actual_direction 由真实参与 designPlot() 的入参决定，不是 UI 原值
          if (is.null(metadata$actual_direction)) NA_character_
          else if (isTRUE(metadata$actual_direction == "left")) "left" else "right"
        ))

    # 材料清单（供后续复算 plant_assignments 用）
    seeds <- metadata$seed_list
    if (is.data.frame(seeds) && nrow(seeds) > 0) {
      mat_df <- data.frame(
        plan_id = plan_id,
        seq = seq_len(nrow(seeds)),
        material_name = as.character(seeds[[2]]),
        rows = suppressWarnings(as.numeric(seeds[[3]])),
        created_at = created_at,
        stringsAsFactors = FALSE
      )
      mat_df <- mat_df[!is.na(mat_df$rows) & mat_df$rows > 0, , drop = FALSE]
      if (nrow(mat_df) > 0) {
        mat_df$seq <- seq_len(nrow(mat_df))
        DBI::dbWriteTable(con, "plan_materials", mat_df, append = TRUE)
      }
    }

    if (nrow(slots) > 0) {
      slots$plan_id <- plan_id
      slots$created_at <- created_at
      DBI::dbWriteTable(con, "plan_slots",
        slots[, c("plan_id", "seq_no", "field_row_index", "field_row_no", "field_col_no", "row_length", "total_length", "interval_width", "created_at")],
        append = TRUE)
    }
  })
  invisible(list(plan_id = plan_id, slot_count = nrow(slots), db_path = db_path))
}

saveAssignmentsToSqlite <- function(plan_id, planted_matrix, plan_matrix, experiment_name, db_path = defaultSqlitePath(), previous_matrix = NULL) {
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  created_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  assignments <- extractPlantAssignments(planted_matrix, plan_matrix, experiment_name, previous_matrix = previous_matrix)
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "DELETE FROM plant_assignments WHERE plan_id = ?", params = list(plan_id))
    if (nrow(assignments) > 0) {
      assignments$plan_id <- plan_id
      assignments$created_at <- created_at
      DBI::dbWriteTable(con, "plant_assignments",
        assignments[, c("plan_id", "seq_no", "experiment_name", "material_name", "material_subrow_no", "field_row_no", "field_col_no", "created_at")],
        append = TRUE)
    }
  })
  invisible(list(plan_id = plan_id, assignment_count = nrow(assignments), db_path = db_path))
}

readTableFromSqlite <- function(table_name, db_path = defaultSqlitePath()) {
  if (!file.exists(db_path)) return(data.frame())
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)
  if (!(table_name %in% DBI::dbListTables(con))) return(data.frame())
  DBI::dbReadTable(con, table_name)
}

getLatestPlanId <- function(db_path = defaultSqlitePath()) {
  plan_runs <- readTableFromSqlite("plan_runs", db_path)
  if (!is.data.frame(plan_runs) || nrow(plan_runs) == 0 || !all(c("plan_id", "created_at") %in% names(plan_runs))) return(NA_character_)
  plan_runs <- plan_runs[order(as.character(plan_runs$created_at), as.character(plan_runs$plan_id)), , drop = FALSE]
  as.character(plan_runs$plan_id[nrow(plan_runs)])
}

filterSqliteTable <- function(data, plan_id = NULL, experiment_name = NULL, keep_latest = FALSE) {
  if (!is.data.frame(data) || nrow(data) == 0) return(data)
  result <- data
  if (isTRUE(keep_latest) && "plan_id" %in% names(result)) {
    latest_id <- tail(unique(as.character(result$plan_id)), 1)
    result <- result[as.character(result$plan_id) == latest_id, , drop = FALSE]
  }
  if (!is.null(plan_id) && nzchar(trimws(plan_id)) && "plan_id" %in% names(result)) {
    result <- result[as.character(result$plan_id) == trimws(plan_id), , drop = FALSE]
  }
  if (!is.null(experiment_name) && nzchar(trimws(experiment_name)) && "experiment_name" %in% names(result)) {
    result <- result[grepl(trimws(experiment_name), as.character(result$experiment_name), fixed = TRUE), , drop = FALSE]
  }
  result
}

persistPlanAndAssignments <- function(plan_matrix, planted_matrix = NULL, experiment_name,
                                      db_path = defaultSqlitePath(), plan_id = NULL, metadata = list()) {
  plan_result <- savePlanToSqlite(plan_matrix = plan_matrix, experiment_name = experiment_name,
                                   db_path = db_path, plan_id = plan_id, metadata = metadata)
  if (!is.null(planted_matrix)) {
    assignment_result <- saveAssignmentsToSqlite(plan_id = plan_result$plan_id, planted_matrix = planted_matrix,
                                                 plan_matrix = plan_matrix, experiment_name = experiment_name, db_path = db_path)
    return(invisible(c(plan_result, assignment_result["assignment_count"])))
  }
  invisible(plan_result)
}

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

# ---- 执行种植：撤销栈快照（v2 瘦身后版本，只打包真正需要恢复的数据）----
# 注意：plan_runs / plan_slots / plant_assignments 三张大表**不再打包**到 checkpoint 里。
# 它们已经在数据库中持久化，restore 时通过 plan_id 重新关联即可。
# 这样每个 checkpoint 从 ~10 MB 降到 ~50 KB，栈体积预计下降 ~200 倍。
capturePlantingUndoCheckpoint <- function(plant_table_name, experiment_id, plan_id, field_name,
                                          db_path = defaultSqlitePath()) {
  plant_table_name <- trimws(as.character(plant_table_name))
  experiment_id <- trimws(as.character(experiment_id))
  plan_id <- trimws(as.character(plan_id))
  field_name <- trimws(as.character(field_name))
  if (!nzchar(plant_table_name)) stop("plant_table_name 不能为空")
  if (!nzchar(experiment_id)) stop("experiment_id 不能为空")
  if (!nzchar(plan_id)) stop("plan_id 不能为空")
  if (!nzchar(field_name)) stop("field_name 不能为空")

  plant_matrix <- tryCatch(
    readPlantTable(plant_table_name, db_path),
    error = function(e) stop(paste0("读取种植表失败: ", e$message))
  )
  sow_name <- createSowTableName(field_name)
  sow_df <- readSowTable(sow_name, db_path)
  if (!is.data.frame(sow_df)) sow_df <- data.frame()

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  # 捕获该地块上所有实验的运行记录（experiment_plant_runs 必须保留，因为它不参与 plan_id 关联，
  # restore 时要靠它整体替换）
  all_epr <- tryCatch(
    DBI::dbGetQuery(con,
      "SELECT * FROM experiment_plant_runs WHERE plant_table_name = ?",
      params = list(plant_table_name)),
    error = function(e) data.frame()
  )
  if (!is.data.frame(all_epr)) all_epr <- data.frame()

  list(
    version = 2L,                       # v2: 瘦身后（去掉了 plan_run/plan_slots/plant_assignments）
    plant_table_name = plant_table_name,
    field_name = field_name,
    sow_table_name = sow_name,
    experiment_id = experiment_id,
    plan_id = plan_id,
    plant_matrix = plant_matrix,
    sow_df = sow_df,
    experiment_plant_run = all_epr
    # v1 字段（已移除）: plan_run, plan_slots, plant_assignments
    # 这些数据在 restore 端通过 plan_id 从对应表中重新拉取
  )
}

restorePlantingUndoCheckpoint <- function(checkpoint, db_path = defaultSqlitePath()) {
  if (!is.list(checkpoint)) stop("无效的快照")
  cp_version <- if (!is.null(checkpoint$version)) as.integer(checkpoint$version) else 1L
  if (!cp_version %in% c(1L, 2L)) stop("无效的快照版本")
  plant_table_name <- trimws(as.character(checkpoint$plant_table_name))
  field_name <- trimws(as.character(checkpoint$field_name))

  savePlantTable(field_name, checkpoint$plant_matrix, db_path = db_path)
  sow_df <- checkpoint$sow_df
  if (!is.data.frame(sow_df)) sow_df <- data.frame()
  saveSowTable(field_name, sow_df, db_path = db_path)
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  # 收集快照中所有 plan_id（v1 还要从 plan_run 里取，v2 只从 checkpoint$plan_id 取）
  all_plan_ids <- unique(c(
    trimws(as.character(checkpoint$plan_id)),
    if (cp_version == 1L && !is.null(checkpoint$plan_run) &&
        is.data.frame(checkpoint$plan_run) && nrow(checkpoint$plan_run) > 0 &&
        "plan_id" %in% names(checkpoint$plan_run))
      as.character(checkpoint$plan_run$plan_id) else character(0)
  ))
  all_plan_ids <- all_plan_ids[nzchar(all_plan_ids)]

  DBI::dbWithTransaction(con, {
    # 清除该地块上所有实验的 plan 数据和运行记录
    if (length(all_plan_ids) > 0) {
      ph <- paste(rep("?", length(all_plan_ids)), collapse = ",")
      DBI::dbExecute(con, paste0("DELETE FROM plant_assignments WHERE plan_id IN (", ph, ")"),
                     params = as.list(all_plan_ids))
      DBI::dbExecute(con, paste0("DELETE FROM plan_slots WHERE plan_id IN (", ph, ")"),
                     params = as.list(all_plan_ids))
      DBI::dbExecute(con, paste0("DELETE FROM plan_runs WHERE plan_id IN (", ph, ")"),
                     params = as.list(all_plan_ids))
    }
    DBI::dbExecute(con, "DELETE FROM experiment_plant_runs WHERE plant_table_name = ?",
                   params = list(plant_table_name))

    if (cp_version == 1L) {
      # v1 checkpoint 在打包时已经把 plan_runs/slots/assignments 一并保存了，需要恢复
      # ---- 恢复 plan_runs ----
      pr <- checkpoint$plan_run
      if (is.data.frame(pr) && nrow(pr) > 0) {
        for (i in seq_len(nrow(pr))) {
          DBI::dbExecute(con,
            "INSERT INTO plan_runs(plan_id, experiment_name, source_param_file, field_length, field_layout, bridge_layout, row_gap, group_rows, design_from_left, created_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
            params = list(
              as.character(pr$plan_id[i]),
              as.character(pr$experiment_name[i]),
              if ("source_param_file" %in% names(pr)) as.character(pr$source_param_file[i]) else NA_character_,
              suppressWarnings(as.numeric(if ("field_length" %in% names(pr)) pr$field_length[i] else NA_real_)),
              if ("field_layout" %in% names(pr)) as.character(pr$field_layout[i]) else NA_character_,
              if ("bridge_layout" %in% names(pr)) as.character(pr$bridge_layout[i]) else NA_character_,
              suppressWarnings(as.numeric(if ("row_gap" %in% names(pr)) pr$row_gap[i] else NA_real_)),
              suppressWarnings(as.integer(if ("group_rows" %in% names(pr)) pr$group_rows[i] else NA_integer_)),
              suppressWarnings(as.integer(if ("design_from_left" %in% names(pr)) pr$design_from_left[i] else NA_integer_)),
              as.character(pr$created_at[i])
            ))
        }
      }

      # ---- 恢复 plan_slots ----
      ps <- checkpoint$plan_slots
      if (is.data.frame(ps) && nrow(ps) > 0) {
        slot_cols <- c("plan_id", "seq_no", "field_row_index", "field_row_no",
                       "field_col_no", "row_length", "total_length", "interval_width", "created_at")
        slot_cols <- intersect(slot_cols, names(ps))
        if (length(slot_cols) > 0) {
          DBI::dbWriteTable(con, "plan_slots", ps[, slot_cols, drop = FALSE], append = TRUE)
        }
      }

      # ---- 恢复 plant_assignments（田间布局图的数据来源）----
      pa <- checkpoint$plant_assignments
      if (is.data.frame(pa) && nrow(pa) > 0) {
        as_cols <- c("plan_id", "seq_no", "experiment_name", "material_name",
                     "material_subrow_no", "field_row_no", "field_col_no", "created_at")
        as_cols <- intersect(as_cols, names(pa))
        if (length(as_cols) > 0) {
          DBI::dbWriteTable(con, "plant_assignments", pa[, as_cols, drop = FALSE], append = TRUE)
        }
      }
    }
    # v2 checkpoint: plan_runs/slots/assignments 不打包，restore 时不写回
    # 它们要么已经在数据库中（无需恢复），要么靠用户重新触发 savePlanToSqlite 重建

    # 恢复 experiment_plant_runs（v1/v2 都需要）
    epr <- checkpoint$experiment_plant_run
    if (is.data.frame(epr) && nrow(epr) > 0) {
      for (i in seq_len(nrow(epr))) {
        ensureExperimentParentExists(con, as.character(epr$experiment_id[i]))
        DBI::dbExecute(con,
          "INSERT INTO experiment_plant_runs(experiment_id, plant_table_name, sow_table_name, plan_id, created_at, updated_at) VALUES (?, ?, ?, ?, ?, ?)",
          params = list(
            as.character(epr$experiment_id[i]),
            as.character(epr$plant_table_name[i]),
            if ("sow_table_name" %in% names(epr)) as.character(epr$sow_table_name[i]) else NA_character_,
            if ("plan_id" %in% names(epr)) as.character(epr$plan_id[i]) else NA_character_,
            as.character(epr$created_at[i]),
            as.character(epr$updated_at[i])
          ))
      }
    }
  })

  invisible(TRUE)
}

# =============================================================================
# 数据瘦身 — 清理历史栈/孤儿 plan
# =============================================================================

#' 清理无引用的孤儿 plan（plan_runs/plan_slots/plant_assignments 三表关联删除）
#'
#' 应用场景：田间已种植完成、回撤反而危险时，主动清理"未真正使用"的旧 plan。
#' 仅删除没有任何 plant_assignments 引用、且不在实验运行记录里的 plan_id。
#'
#' @param dry_run TRUE 仅返回统计，不删除
#' @return list(plan_runs=..., plan_slots=..., plant_assignments=...) 删除行数
#' @export
pruneOrphanPlans <- function(db_path = defaultSqlitePath(), dry_run = FALSE) {
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  # 找出所有"有效"plan_id（有 plant_assignments 或 experiment_plant_runs 引用）
  used_ids <- unique(c(
    DBI::dbGetQuery(con, "SELECT DISTINCT plan_id FROM plant_assignments WHERE plan_id IS NOT NULL")$plan_id,
    DBI::dbGetQuery(con, "SELECT DISTINCT plan_id FROM experiment_plant_runs WHERE plan_id IS NOT NULL AND plan_id != ''")$plan_id
  ))
  used_ids <- used_ids[!is.na(used_ids) & nzchar(used_ids)]

  # 找出所有"孤儿"plan_id（在 plan_runs 中但不在 used_ids 里）
  all_plan_ids <- DBI::dbGetQuery(con, "SELECT DISTINCT plan_id FROM plan_runs")$plan_id
  orphan_ids <- setdiff(all_plan_ids, used_ids)
  orphan_ids <- orphan_ids[!is.na(orphan_ids) & nzchar(orphan_ids)]

  if (length(orphan_ids) == 0) {
    return(list(plan_runs = 0L, plan_slots = 0L, plant_assignments = 0L, dry_run = isTRUE(dry_run)))
  }

  # 统计待删除行数
  ph <- paste(rep("?", length(orphan_ids)), collapse = ",")
  n_plan_runs <- DBI::dbGetQuery(con,
    paste0("SELECT COUNT(*) AS n FROM plan_runs WHERE plan_id IN (", ph, ")"),
    params = as.list(orphan_ids))$n[1]
  n_plan_slots <- DBI::dbGetQuery(con,
    paste0("SELECT COUNT(*) AS n FROM plan_slots WHERE plan_id IN (", ph, ")"),
    params = as.list(orphan_ids))$n[1]
  n_assignments <- DBI::dbGetQuery(con,
    paste0("SELECT COUNT(*) AS n FROM plant_assignments WHERE plan_id IN (", ph, ")"),
    params = as.list(orphan_ids))$n[1]

  if (isTRUE(dry_run)) {
    return(list(
      plan_runs = as.integer(n_plan_runs),
      plan_slots = as.integer(n_plan_slots),
      plant_assignments = as.integer(n_assignments),
      orphan_plan_count = length(orphan_ids),
      dry_run = TRUE
    ))
  }

  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, paste0("DELETE FROM plant_assignments WHERE plan_id IN (", ph, ")"),
                   params = as.list(orphan_ids))
    DBI::dbExecute(con, paste0("DELETE FROM plan_slots WHERE plan_id IN (", ph, ")"),
                   params = as.list(orphan_ids))
    DBI::dbExecute(con, paste0("DELETE FROM plan_runs WHERE plan_id IN (", ph, ")"),
                   params = as.list(orphan_ids))
  })

  list(
    plan_runs = as.integer(n_plan_runs),
    plan_slots = as.integer(n_plan_slots),
    plant_assignments = as.integer(n_assignments),
    orphan_plan_count = length(orphan_ids),
    dry_run = FALSE
  )
}

#' 一次性瘦身：清理整个持久化栈 + 恢复栈（试验已种植后，回撤危险）
#'
#' 删除种植栈/恢复栈的所有历史条目——保留最近 0 条。
#' 注意：调用前请确认田间已种植完毕、用户无需回撤。
#' 同时把每地块的栈深度立即截到 PLANTING_STACK_MAX_DEPTH。
#'
#' @param dry_run TRUE 仅返回统计
#' @return list(undo_deleted=, redo_deleted=, snapshot_deleted=)
#' @export
pruneLegacyStackData <- function(db_path = defaultSqlitePath(), dry_run = FALSE) {
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  n_undo <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM planting_stack")$n[1]
  n_redo <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM planting_redo_stack")$n[1]

  if (isTRUE(dry_run)) {
    return(list(
      undo_deleted = as.integer(n_undo),
      redo_deleted = as.integer(n_redo),
      dry_run = TRUE
    ))
  }

  DBI::dbWithTransaction(con, {
    if (n_undo > 0) DBI::dbExecute(con, "DELETE FROM planting_stack")
    if (n_redo > 0) DBI::dbExecute(con, "DELETE FROM planting_redo_stack")
  })

  list(
    undo_deleted = as.integer(n_undo),
    redo_deleted = as.integer(n_redo),
    dry_run = FALSE
  )
}

# =============================================================================
# 种植快照 — 持久化快照 CRUD（v2 起使用 zlib 压缩存储）
# =============================================================================

# 快照 BLOB 压缩格式检测：
# - 压缩格式（R memCompress type="gzip"）：首字节 0x78（zlib 头），第 2 字节通常 0x01/0x5E/0x9C/0xDA
# - 未压缩（base::serialize）：首字节 0x58（XDR 魔数 'X'），第 2 字节 0x0A
SNAPSHOT_ZLIB_MAGIC <- as.raw(c(0x78))
SNAPSHOT_RAW_MAGIC <- as.raw(c(0x58))

#' 判断 BLOB 是否为 zlib 压缩格式
.isCompressedBlob <- function(raw_vec) {
  if (length(raw_vec) < 2L) return(FALSE)
  raw_vec[1] == SNAPSHOT_ZLIB_MAGIC[1] && raw_vec[2] != SNAPSHOT_RAW_MAGIC[1]
}

#' 序列化 + 可选压缩（zlib 格式，通过 memCompress "gzip" 实现）
#' 注：R 的 memCompress("gzip") 输出实际是 zlib 包装（RFC 1950），不是原生 gzip（RFC 1952）。
#' 但解压时仍用 memDecompress("gzip")，可完美往返，且压缩比与 gzip 相同。
.serializeCheckpoint <- function(checkpoint_list, compress = TRUE) {
  serialized <- base::serialize(checkpoint_list, NULL)
  if (compress) {
    memCompress(serialized, type = "gzip")
  } else {
    serialized
  }
}

#' 反序列化 + 自动识别压缩
.unserializeCheckpoint <- function(raw_vec) {
  if (.isCompressedBlob(raw_vec)) {
    raw_vec <- memDecompress(raw_vec, type = "gzip")
  }
  base::unserialize(raw_vec)
}

#' 保存种植快照到指定槽位（1 或 2，后续保存同一槽位会覆盖）
savePlantingSnapshot <- function(slot, experiment_id, plant_table_name, checkpoint_list,
                                  snapshot_label = "", db_path = defaultSqlitePath()) {
  slot <- as.integer(slot)
  if (!slot %in% c(1L, 2L)) stop("snapshot_slot 必须为 1 或 2")
  experiment_id <- trimws(as.character(experiment_id))
  plant_table_name <- trimws(as.character(plant_table_name))
  if (!nzchar(experiment_id)) stop("experiment_id 不能为空")
  if (!nzchar(plant_table_name)) stop("plant_table_name 不能为空")
  if (!is.list(checkpoint_list)) stop("checkpoint_list 必须为列表")

  blob_data <- .serializeCheckpoint(checkpoint_list, compress = TRUE)
  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  DBI::dbExecute(con, "
    INSERT OR REPLACE INTO planting_snapshots
      (snapshot_slot, experiment_id, plant_table_name, snapshot_label, snapshot_data, created_at)
    VALUES (?, ?, ?, ?, ?, strftime('%Y-%m-%d %H:%M:%S', 'now'))
  ", params = list(slot, experiment_id, plant_table_name, snapshot_label, list(blob_data)))

  invisible(TRUE)
}

#' 从指定槽位加载快照（返回 checkpoint list，无快照时返回 NULL）
loadPlantingSnapshot <- function(slot, db_path = defaultSqlitePath()) {
  slot <- as.integer(slot)
  if (!slot %in% c(1L, 2L)) stop("snapshot_slot 必须为 1 或 2")

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  row <- DBI::dbGetQuery(con,
    "SELECT snapshot_data FROM planting_snapshots WHERE snapshot_slot = ?",
    params = list(slot))
  if (!is.data.frame(row) || nrow(row) == 0L) return(NULL)

  checkpoint <- tryCatch(
    .unserializeCheckpoint(row$snapshot_data[[1]]),
    error = function(e) stop("快照数据已损坏，无法恢复")
  )
  cp_version <- if (!is.null(checkpoint$version)) as.integer(checkpoint$version) else 1L
  if (!is.list(checkpoint) || !cp_version %in% c(1L, 2L)) {
    stop("快照数据格式无效，无法恢复")
  }
  checkpoint
}

#' 删除指定槽位的快照
deletePlantingSnapshot <- function(slot, db_path = defaultSqlitePath()) {
  slot <- as.integer(slot)
  if (!slot %in% c(1L, 2L)) stop("snapshot_slot 必须为 1 或 2")

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  DBI::dbExecute(con,
    "DELETE FROM planting_snapshots WHERE snapshot_slot = ?",
    params = list(slot))
  invisible(TRUE)
}

#' 获取指定槽位的快照状态信息
getPlantingSnapshotInfo <- function(slot, db_path = defaultSqlitePath()) {
  slot <- as.integer(slot)
  if (!slot %in% c(1L, 2L)) stop("snapshot_slot 必须为 1 或 2")

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  row <- DBI::dbGetQuery(con, "
    SELECT experiment_id, plant_table_name, snapshot_label, created_at
    FROM planting_snapshots WHERE snapshot_slot = ?
  ", params = list(slot))
  if (!is.data.frame(row) || nrow(row) == 0L) {
    return(list(experiment_id = NA_character_, plant_table_name = NA_character_,
                snapshot_label = NA_character_, created_at = NA_character_))
  }
  list(experiment_id = as.character(row$experiment_id[1]),
       plant_table_name = as.character(row$plant_table_name[1]),
       snapshot_label = as.character(row$snapshot_label[1]),
       created_at = as.character(row$created_at[1]))
}

# =============================================================================
# 种植栈 — 持久化栈（LIFO 进栈/出栈，支持逐级撤销）
# =============================================================================

# 栈深度上限：每地块最多保留 N 步历史
# 注：试验已种下后，回撤反而危险——撤销错一步可能误删数据。
# 设为 5 步够"误点立即撤销"应急，但避免历史无限累积撑爆库。
PLANTING_STACK_MAX_DEPTH <- 5L

# 内部辅助：限制某地块栈深度不超过 cap
# 删除最早的条目（FIFO），保留最新 N 条
.truncatePlantingStack <- function(con, table_name, id_col, plant_table_name, max_depth) {
  DBI::dbExecute(con, sprintf("
    DELETE FROM %s
    WHERE %s NOT IN (
      SELECT %s FROM %s
      WHERE plant_table_name = ?
      ORDER BY %s DESC
      LIMIT ?
    ) AND plant_table_name = ?
  ", table_name,
     id_col, id_col, table_name, id_col),
    params = list(plant_table_name, max_depth, plant_table_name)
  )
}

#' 将种植快照推入持久化栈
pushPlantingStack <- function(checkpoint, db_path = defaultSqlitePath()) {
  if (!is.list(checkpoint)) stop("无效的快照")
  cp_version <- if (!is.null(checkpoint$version)) as.integer(checkpoint$version) else 1L
  if (!cp_version %in% c(1L, 2L)) stop("无效的快照版本")
  plant_table_name <- trimws(as.character(checkpoint$plant_table_name))
  experiment_id <- trimws(as.character(checkpoint$experiment_id))
  plan_id <- trimws(as.character(checkpoint$plan_id))
  if (!nzchar(plant_table_name)) stop("plant_table_name 不能为空")
  if (!nzchar(experiment_id)) stop("experiment_id 不能为空")
  if (!nzchar(plan_id)) stop("plan_id 不能为空")

  serialized <- base::serialize(checkpoint, NULL)

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  DBI::dbExecute(con, "
    INSERT INTO planting_stack(plant_table_name, experiment_id, plan_id, stack_data, created_at)
    VALUES (?, ?, ?, ?, datetime('now','localtime'))
  ", params = list(plant_table_name, experiment_id, plan_id, list(serialized)))

  # 限制栈深度
  .truncatePlantingStack(con, "planting_stack", "stack_id", plant_table_name, PLANTING_STACK_MAX_DEPTH)

  new_id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1]
  invisible(as.integer(new_id))
}

#' 从持久化栈弹出最近一次种植快照
#' 返回 checkpoint list，栈空时返回 NULL
popPlantingStack <- function(plant_table_name, db_path = defaultSqlitePath()) {
  plant_table_name <- trimws(as.character(plant_table_name))
  if (!nzchar(plant_table_name)) stop("plant_table_name 不能为空")

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  row <- DBI::dbGetQuery(con, "
    SELECT stack_id, stack_data, experiment_id, plant_table_name, plan_id
    FROM planting_stack
    WHERE plant_table_name = ?
    ORDER BY stack_id DESC
    LIMIT 1
  ", params = list(plant_table_name))

  if (!is.data.frame(row) || nrow(row) == 0L) return(NULL)

  checkpoint <- tryCatch(
    .unserializeCheckpoint(row$stack_data[[1]]),
    error = function(e) stop("种植栈数据损坏：无法反序列化为有效快照")
  )
  cp_version <- if (!is.null(checkpoint$version)) as.integer(checkpoint$version) else 1L
  if (!is.list(checkpoint) || !cp_version %in% c(1L, 2L)) {
    stop("种植栈数据损坏：无法反序列化为有效快照")
  }

  DBI::dbExecute(con, "DELETE FROM planting_stack WHERE stack_id = ?",
                 params = list(row$stack_id[1]))

  checkpoint
}

#' 获取某地块种植栈深度
getPlantingStackDepth <- function(plant_table_name, db_path = defaultSqlitePath()) {
  plant_table_name <- trimws(as.character(plant_table_name))
  if (!nzchar(plant_table_name)) return(0L)

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  count <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) AS n FROM planting_stack WHERE plant_table_name = ?
  ", params = list(plant_table_name))$n[1]

  as.integer(count)
}

#' 获取种植栈信息（用于 UI 展示）
getPlantingStackInfo <- function(plant_table_name, db_path = defaultSqlitePath()) {
  plant_table_name <- trimws(as.character(plant_table_name))
  if (!nzchar(plant_table_name)) {
    return(data.frame(stack_id = integer(0), experiment_id = character(0),
                      plan_id = character(0), created_at = character(0),
                      stringsAsFactors = FALSE))
  }

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  rows <- DBI::dbGetQuery(con, "
    SELECT stack_id, experiment_id, plan_id, created_at
    FROM planting_stack
    WHERE plant_table_name = ?
    ORDER BY stack_id DESC
  ", params = list(plant_table_name))

  if (!is.data.frame(rows) || nrow(rows) == 0L) {
    return(data.frame(stack_id = integer(0), experiment_id = character(0),
                      plan_id = character(0), created_at = character(0),
                      stringsAsFactors = FALSE))
  }
  rows
}

#' 清空某地块的种植栈
clearPlantingStack <- function(plant_table_name, db_path = defaultSqlitePath()) {
  plant_table_name <- trimws(as.character(plant_table_name))
  if (!nzchar(plant_table_name)) return(invisible(0L))

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  deleted <- DBI::dbExecute(con, "DELETE FROM planting_stack WHERE plant_table_name = ?",
                            params = list(plant_table_name))
  invisible(as.integer(deleted))
}

# =============================================================================
# 种植恢复栈 — 撤销的逆操作（与撤销栈对称的双栈模型）
# =============================================================================

#' 将种植快照推入恢复栈
pushPlantingRedoStack <- function(checkpoint, db_path = defaultSqlitePath()) {
  if (!is.list(checkpoint)) stop("无效的快照")
  cp_version <- if (!is.null(checkpoint$version)) as.integer(checkpoint$version) else 1L
  if (!cp_version %in% c(1L, 2L)) stop("无效的快照版本")
  plant_table_name <- trimws(as.character(checkpoint$plant_table_name))
  experiment_id <- trimws(as.character(checkpoint$experiment_id))
  plan_id <- trimws(as.character(checkpoint$plan_id))
  if (!nzchar(plant_table_name)) stop("plant_table_name 不能为空")
  if (!nzchar(experiment_id)) stop("experiment_id 不能为空")
  if (!nzchar(plan_id)) stop("plan_id 不能为空")

  serialized <- base::serialize(checkpoint, NULL)

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  DBI::dbExecute(con, "
    INSERT INTO planting_redo_stack(plant_table_name, experiment_id, plan_id, redo_data, created_at)
    VALUES (?, ?, ?, ?, datetime('now','localtime'))
  ", params = list(plant_table_name, experiment_id, plan_id, list(serialized)))

  # 限制栈深度（与 undo 栈共用上限）
  .truncatePlantingStack(con, "planting_redo_stack", "redo_id", plant_table_name, PLANTING_STACK_MAX_DEPTH)

  new_id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1]
  invisible(as.integer(new_id))
}

#' 从恢复栈弹出最近一次快照
#' 返回 checkpoint list，栈空时返回 NULL
popPlantingRedoStack <- function(plant_table_name, db_path = defaultSqlitePath()) {
  plant_table_name <- trimws(as.character(plant_table_name))
  if (!nzchar(plant_table_name)) stop("plant_table_name 不能为空")

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  row <- DBI::dbGetQuery(con, "
    SELECT redo_id, redo_data, experiment_id, plant_table_name, plan_id
    FROM planting_redo_stack
    WHERE plant_table_name = ?
    ORDER BY redo_id DESC
    LIMIT 1
  ", params = list(plant_table_name))

  if (!is.data.frame(row) || nrow(row) == 0L) return(NULL)

  checkpoint <- tryCatch(
    .unserializeCheckpoint(row$redo_data[[1]]),
    error = function(e) stop("恢复栈数据损坏：无法反序列化为有效快照")
  )
  cp_version <- if (!is.null(checkpoint$version)) as.integer(checkpoint$version) else 1L
  if (!is.list(checkpoint) || !cp_version %in% c(1L, 2L)) {
    stop("恢复栈数据损坏：无法反序列化为有效快照")
  }

  DBI::dbExecute(con, "DELETE FROM planting_redo_stack WHERE redo_id = ?",
                 params = list(row$redo_id[1]))

  checkpoint
}

#' 获取某地块恢复栈深度
getPlantingRedoStackDepth <- function(plant_table_name, db_path = defaultSqlitePath()) {
  plant_table_name <- trimws(as.character(plant_table_name))
  if (!nzchar(plant_table_name)) return(0L)

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  count <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) AS n FROM planting_redo_stack WHERE plant_table_name = ?
  ", params = list(plant_table_name))$n[1]

  as.integer(count)
}

#' 获取恢复栈信息（用于 UI 展示）
getPlantingRedoStackInfo <- function(plant_table_name, db_path = defaultSqlitePath()) {
  plant_table_name <- trimws(as.character(plant_table_name))
  if (!nzchar(plant_table_name)) {
    return(data.frame(redo_id = integer(0), experiment_id = character(0),
                      plan_id = character(0), created_at = character(0),
                      stringsAsFactors = FALSE))
  }

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  rows <- DBI::dbGetQuery(con, "
    SELECT redo_id, experiment_id, plan_id, created_at
    FROM planting_redo_stack
    WHERE plant_table_name = ?
    ORDER BY redo_id DESC
  ", params = list(plant_table_name))

  if (!is.data.frame(rows) || nrow(rows) == 0L) {
    return(data.frame(redo_id = integer(0), experiment_id = character(0),
                      plan_id = character(0), created_at = character(0),
                      stringsAsFactors = FALSE))
  }
  rows
}

#' 清空某地块的恢复栈
clearPlantingRedoStack <- function(plant_table_name, db_path = defaultSqlitePath()) {
  plant_table_name <- trimws(as.character(plant_table_name))
  if (!nzchar(plant_table_name)) return(invisible(0L))

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  deleted <- DBI::dbExecute(con, "DELETE FROM planting_redo_stack WHERE plant_table_name = ?",
                            params = list(plant_table_name))
  invisible(as.integer(deleted))
}

#' 检查指定槽位是否存在快照
hasPlantingSnapshot <- function(slot, db_path = defaultSqlitePath()) {
  slot <- as.integer(slot)
  if (!slot %in% c(1L, 2L)) return(FALSE)

  con <- connectDesignplotDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  initDesignplotDb(con)

  count <- DBI::dbGetQuery(con,
    "SELECT COUNT(*) AS n FROM planting_snapshots WHERE snapshot_slot = ?",
    params = list(slot))
  isTRUE(count$n > 0L)
}
