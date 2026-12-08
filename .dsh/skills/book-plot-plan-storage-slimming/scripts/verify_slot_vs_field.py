#!/usr/bin/env python3
"""
book_plot 排布数据「存残了没有」—— plan_slots 是否与 .plant/.sow 对得上

用途：
  在做任何清理/迁移决策前，先回答「plan_slots 里的排布可不可信」。
  2026-11-28 实测结果：30 个已种植试验里，plan_slots 只有 4 个与 .sow 一致。

为什么不能只看 plan_slots：
  plan_slots 本身就是被验证对象。必须用两条独立证据交叉：
    .plant  —— 田地当前实际内容（偶数行=种植行，格子值 "材料名|子行号|序号"）
    .sow    —— 播种明细，Y=行号 / X=列号，按地块存、不挂 plan

用法：
  python3 verify_slot_vs_field.py            # 全量
  python3 verify_slot_vs_field.py --limit 10 # 只看前 10 个

只读，immutable=1。先确认 -wal 是 0 字节，否则读到旧数据。
"""
import sqlite3
import argparse
import os
import sys

DB = "/Users/m4/GitHub/book_plot/data/field_book.sqlite"


def check_wal(db_path):
    wal = db_path + "-wal"
    if os.path.exists(wal):
        sz = os.path.getsize(wal)
        if sz > 0:
            print("⚠️  -wal 有 %d 字节，immutable=1 会读到旧数据。先停 Shiny 或等 checkpoint。" % sz)
            return False
    return True


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--db", default=DB)
    ap.add_argument("--limit", type=int, default=0)
    args = ap.parse_args()

    check_wal(args.db)
    con = sqlite3.connect("file:%s?immutable=1" % args.db, uri=True)
    c = con.cursor()

    rows = c.execute("""
        SELECT r.plan_id, r.plant_table_name, r.experiment_id, p.experiment_name,
               (SELECT count(*) FROM plan_slots s WHERE s.plan_id = r.plan_id) AS n_slots
        FROM experiment_plant_runs r
        JOIN plan_runs p ON p.plan_id = r.plan_id
        ORDER BY r.experiment_id
    """).fetchall()

    if args.limit:
        rows = rows[: args.limit]

    print("已种植试验: %d 个\n" % len(rows))
    print("%-46s %8s %8s %8s   %s" % ("试验", "plan_slots", ".sow", ".plant材料格", "判定"))
    print("-" * 96)

    n_ok = n_bad = n_missing = 0
    for pid, ptbl, eid, ename, n_slots in rows:
        sow_tbl = ptbl.replace(".plant", ".sow")

        sow_n = None
        if c.execute("SELECT 1 FROM sqlite_master WHERE type='table' AND name=?",
                     (sow_tbl,)).fetchone():
            sow_n = c.execute('SELECT count(*) FROM "%s"' % sow_tbl).fetchone()[0]

        plant_cells = None
        if c.execute("SELECT 1 FROM sqlite_master WHERE type='table' AND name=?",
                     (ptbl,)).fetchone():
            cols = [r[1] for r in c.execute('PRAGMA table_info("%s")' % ptbl)]
            dcols = [x for x in cols if x.startswith("L") and x[1:].isdigit()]
            if dcols:
                q = 'SELECT %s FROM "%s"' % (
                    ",".join('"%s"' % d for d in dcols), ptbl)
                df = c.execute(q).fetchall()
                # 真正种了东西的格子 = 形如 材料|子行|序号，且不是保护行
                cnt = 0
                for row in df:
                    for v in row:
                        s = (v or "")
                        if "|" in s and not s.startswith("保护行"):
                            cnt += 1
                plant_cells = cnt

        if sow_n is None:
            verdict = "无 .sow 表"
            n_missing += 1
        elif n_slots == sow_n:
            verdict = "✓ 一致"
            n_ok += 1
        else:
            diff = n_slots - sow_n
            pct = (100.0 * diff / sow_n) if sow_n else 0
            verdict = "✗ 差 %+d (%.0f%%)" % (diff, pct)
            n_bad += 1

        print("%-46s %8s %8s %8s   %s" % (
            (ename or "")[:46],
            n_slots,
            sow_n if sow_n is not None else "-",
            plant_cells if plant_cells is not None else "-",
            verdict))

    print("-" * 96)
    print("汇总: 一致 %d / 不一致 %d / 无表 %d" % (n_ok, n_bad, n_missing))
    print()
    print("判读：")
    print("  plan_slots 与 .sow 大面积不一致 => 排布存储本身在丢数据（不是没种）。")
    print("  此时 .sow 是唯一的完整基准；现算 designPlot() 应与 .sow 对得上。")

    con.close()


if __name__ == "__main__":
    main()
