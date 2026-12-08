#!/usr/bin/env python3
"""book_plot 排布方向反推 —— 用 plant_slots 的实际编号判断排布是「从左」还是「从右」。

⚠️ 判据来自 applySerpentineNumbering()（core_design.R:373）：
   蛇形编号从【最底部】的偶数行开始往上，所以不能假设第 2 行就是第一条编号行。
   正确做法：先找 seq_no=1 落在哪个 field_row_index，再在该行内比较列位置。

用法：
    python3 verify_plan_direction.py                     # 查全库
    python3 verify_plan_direction.py <plan_id>           # 只查一个
    python3 verify_plan_direction.py --db /path/to.db
"""
import sqlite3
import sys

DEFAULT_DB = "/Users/m4/GitHub/book_plot/data/field_book.sqlite"


def open_ro(db_path):
    # 铁律：只读必须 immutable=1，且调用前应确认 -wal 是 0 字节
    return sqlite3.connect("file:%s?immutable=1" % db_path, uri=True)


def detect_direction(con, plan_id):
    """返回 ('left'|'right'|None, 详情 dict)。判据见模块 docstring。"""
    cur = con.cursor()
    rows = cur.execute(
        "SELECT field_row_index, field_col_no, seq_no FROM plan_slots "
        "WHERE plan_id = ? AND seq_no > 0",
        (plan_id,),
    ).fetchall()
    if not rows:
        return None, {"reason": "no slots"}

    min_seq = min(r[2] for r in rows)
    # 关键：seq_no==1（或最小序号）所在的那一行，才是"第一条被编号的行"
    first_row = [r for r in rows if r[2] == min_seq][0][0]
    in_row = [r for r in rows if r[0] == first_row]

    row_min_seq = min(r[2] for r in in_row)
    row_max_seq = max(r[2] for r in in_row)
    col_of_min = [r[1] for r in in_row if r[2] == row_min_seq][0]
    col_of_max = [r[1] for r in in_row if r[2] == row_max_seq][0]

    direction = "left" if col_of_min < col_of_max else "right"
    return direction, {
        "row": first_row,
        "col_of_min": col_of_min,
        "col_of_max": col_of_max,
        "min_seq": row_min_seq,
        "max_seq": row_max_seq,
    }


def main():
    args = [a for a in sys.argv[1:]]
    db = DEFAULT_DB
    if "--db" in args:
        i = args.index("--db")
        db = args[i + 1]
        del args[i:i + 2]
    target = args[0] if args else None

    con = open_ro(db)
    cur = con.cursor()

    if target:
        plan_ids = [target]
    else:
        plan_ids = [r[0] for r in cur.execute(
            "SELECT plan_id FROM plan_runs ORDER BY created_at DESC")]

    # 若库里有 actual_direction 列（schema>=8），一并对照
    cols = [r[1] for r in cur.execute("PRAGMA table_info(plan_runs)")]
    has_ad = "actual_direction" in cols

    print("%-58s %-8s %-8s %s" % ("plan_id", "实测", "库里存", "判定"))
    print("-" * 90)
    mismatch = 0
    for pid in plan_ids:
        d, info = detect_direction(con, pid)
        stored = ""
        if has_ad:
            row = cur.execute(
                "SELECT actual_direction FROM plan_runs WHERE plan_id = ?", (pid,)
            ).fetchone()
            stored = (row[0] or "") if row else ""
        if d is None:
            print("%-58s %-8s %-8s %s" % (pid[:58], "-", stored, info.get("reason")))
            continue
        verdict = ""
        if has_ad and stored:
            verdict = "✓" if stored == d else "✗ 不一致"
            if stored != d:
                mismatch += 1
        print("%-58s %-8s %-8s %s (序号1在列%s, 最大在列%s)"
              % (pid[:58], d, stored or "-", verdict,
                 info["col_of_min"], info["col_of_max"]))

    if has_ad:
        print("\n不一致条数:", mismatch)
    con.close()


if __name__ == "__main__":
    main()
