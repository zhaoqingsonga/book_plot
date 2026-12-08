#!/usr/bin/env Rscript
# 探针：验证 designPlot() 的「从左/从右」方向是否真的生效。
#
# 用途：用户不在电脑旁 / 屏幕锁着 / 不想开 Shiny 时，用纯函数自证。
#       ESP32 状态灯板锁屏时点击输入全无效，这条路是唯一可走的。
#
# 判据：序号 1 落在左半场 = 从左；落在右半场 = 从右。
#      ⚠️ 不要用第 2 行反推 —— applySerpentineNumbering() 从【最底部偶数行】
#         开始往上编号，第 2 行不在第一轮里（2026-11-28 曾因此误报）。
#         本脚本用 which(m == 1) 全局找，天然规避这个坑。
#
# 跑法：
#   cd ~/GitHub/book_plot && Rscript <本脚本路径>

setwd("~/GitHub/book_plot")
source("shared/designplot/constants.R")
source("shared/designplot/core_design.R")

# 干净的测试参数：4 区 x 10 列，无保护行/水沟/观察道干扰
run <- function(dfl) {
  m <- designPlot(blocks = 4, y = 10,
                  bridges = c(1, 1, 1, 1), ww = 1, w = 0,
                  protected_columns = c(1), protected_blocks = c(),
                  water_columns = c(), lane_columns = c(),
                  p_a = NULL, design_from_left = dfl, subg = 2)
  m[, 1:(ncol(m) - STAT_COL_COUNT), drop = FALSE]   # 去掉末尾统计列
}

results <- list()
for (d in c(TRUE, FALSE)) {
  m  <- run(d)
  nc <- ncol(m)
  pos <- which(m == 1, arr.ind = TRUE)
  if (nrow(pos) == 0) {
    cat(sprintf("design_from_left=%-5s : 未找到序号 1（参数有问题）\n", d))
    next
  }
  col <- pos[1, 2]
  side <- if (col <= nc / 2) "左半场" else "右半场"
  results[[as.character(d)]] <- col
  cat(sprintf("design_from_left=%-5s : 序号1 在 第%d行/第%d列 (共%d列) -> %s\n",
              d, pos[1, 1], col, nc, side))
}

cat("\n矩阵前 3 行（对照镜像关系）:\n")
for (d in c(TRUE, FALSE)) {
  cat(sprintf("-- design_from_left=%s --\n", d))
  print(run(d)[1:min(3, nrow(run(d))), , drop = FALSE])
}

cat("\n判定:\n")
if (length(results) == 2) {
  same <- identical(results[["TRUE"]], results[["FALSE"]])
  if (same) {
    cat("  ✗ 两个方向结果相同 —— 方向参数未生效（去 grep identical/TRUE 写法）\n")
  } else {
    left_ok  <- results[["TRUE"]]  <= 5
    right_ok <- results[["FALSE"]] >  5
    cat(sprintf("  %s 从左生效（序号1 在列 %d）\n",
                if (left_ok) "✓" else "✗", results[["TRUE"]]))
    cat(sprintf("  %s 从右生效（序号1 在列 %d）\n",
                if (right_ok) "✓" else "✗", results[["FALSE"]]))
  }
}
