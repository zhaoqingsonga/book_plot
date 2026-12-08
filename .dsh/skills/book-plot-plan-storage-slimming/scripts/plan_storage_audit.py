#!/usr/bin/env python3
"""book_plot 排布存储体检 —— 只读，绝不写库。

用法:
    python3 plan_storage_audit.py [/path/to/field_book.sqlite]

输出:
  1. 各表体积排行（dbstat）
  2. 每个 plan 的 slots/asg 行数、是否为 live（eper 引用）
  3. 三类候选分类：空壳 / 半壳 / 疑似调试名
  4. live 中 slots=0 的 plan（说明排布存储本身在失败）

踩过的坑（别重犯）:
  - pruneOrphanPlans() 的判据把 plant_assignments 当"有引用" → 孤儿恒为 0，不能信。
  - 名字含 "TEST"/"测试" 的 plan 里混着真试验（N-5.2 多点测试 等），不能按名字删。
  - 半壳版（slots=0 但 asg>0）可能是已种植试验的唯一落位凭据，不能删。
"""
import os
import re
import sqlite3
import sys
from collections import defaultdict

DEFAULT_DB = os.path.expanduser("~/GitHub/book_plot/data/field_book.sqlite")
TEST_PAT = re.compile(r"TEST|tesk|测试|demo", re.I)


def main():
    db_path = sys.argv[1] if len(sys.argv) > 1 else DEFAULT_DB
    db_path = os.path.expanduser(db_path)
    if not os.path.exists(db_path):
        sys.exit("找不到数据库: %s" % db_path)

    wal = db_path + "-wal"
    if os.path.exists(wal):
        sz = os.path.getsize(wal)
        print("!! -wal 大小 = %d 字节" % sz)
        if sz > 0:
            print("!! 非 0：immutable=1 会读到旧数据，先 checkpoint 或等写入结束\n")
        else:
            print("   (0 字节，安全)\n")

    con = sqlite3.connect("file:%s?immutable=1" % db_path, uri=True)
    c = con.cursor()

    print("=" * 78)
    print("1. 表体积排行（dbstat）")
    print("=" * 78)
    try:
        total = 0
        for name, mb, pages in c.execute(
                "SELECT name, sum(pgsize)/1048576.0, count(*) FROM dbstat "
                "GROUP BY name ORDER BY 2 DESC LIMIT 20"):
            print("  %-45s %8.1f MB  (%d pages)" % (name[:45], mb or 0, pages))
        total = c.execute("SELECT sum(pgsize)/1048576.0 FROM dbstat").fetchone()[0]
        print("  %-45s %8.1f MB" % ("—— 合计 ——", total))
    except Exception as e:
        print("  dbstat 不可用: %s" % e)

    slots = dict(c.execute("SELECT plan_id, count(*) FROM plan_slots GROUP BY plan_id"))
    asgs = dict(c.execute("SELECT plan_id, count(*) FROM plant_assignments GROUP BY plan_id"))
    live = dict(c.execute(
        "SELECT plan_id, plant_table_name FROM experiment_plant_runs "
        "WHERE plan_id IS NOT NULL AND plan_id != ''"))
    plans = c.execute("SELECT plan_id, experiment_name, created_at FROM plan_runs").fetchall()

    print("\n" + "=" * 78)
    print("2. 总量")
    print("=" * 78)
    tot_slots = c.execute("SELECT count(*) FROM plan_slots").fetchone()[0]
    tot_asg = c.execute("SELECT count(*) FROM plant_assignments").fetchone()[0]
    print("  plan_runs          : %d" % len(plans))
    print("  plan_slots         : %d" % tot_slots)
    print("  plant_assignments  : %d" % tot_asg)
    print("  experiment_plant_runs (真种了的): %d" % len(live))
    print("  planting_snapshots : %d 行, %d 字节" % c.execute(
        "SELECT count(*), coalesce(sum(length(snapshot_data)),0) FROM planting_snapshots").fetchone())

    print("\n" + "=" * 78)
    print("3. ★ live 中 slots=0 的 plan —— 说明排布存储本身在失败")
    print("=" * 78)
    bad = [(p, live[p]) for p in live if slots.get(p, 0) == 0]
    print("  共 %d / %d 个真试验没有排布槽位" % (len(bad), len(live)))
    for p, pt in sorted(bad):
        print("    %-30s asg=%-5d  <- %s" % (p[6:36], asgs.get(p, 0), pt[:32]))

    print("\n" + "=" * 78)
    print("4. 分类候选")
    print("=" * 78)
    buckets = defaultdict(list)
    for pid, name, created in plans:
        ns, na = slots.get(pid, 0), asgs.get(pid, 0)
        is_test_name = bool(TEST_PAT.search(pid) or TEST_PAT.search(name or ""))
        if ns == 0 and na == 0:
            buckets["空壳(slots=0,asg=0)"].append((pid, name, ns, na))
        elif ns == 0 and na > 0:
            buckets["半壳(slots=0,asg>0) ⚠️多数不能删"].append((pid, name, ns, na))
        elif is_test_name:
            buckets["正常但有测试名 ⚠️逐个确认"].append((pid, name, ns, na))
        else:
            buckets["正常"].append((pid, name, ns, na))

    for k in ["空壳(slots=0,asg=0)", "半壳(slots=0,asg>0) ⚠️多数不能删", "正常但有测试名 ⚠️逐个确认", "正常"]:
        rows = buckets.get(k, [])
        if not rows:
            continue
        print("\n  【%s】 %d 个 plan  slots=%d  asg=%d"
              % (k, len(rows), sum(r[2] for r in rows), sum(r[3] for r in rows)))
        if k != "正常":
            for pid, name, ns, na in sorted(rows, key=lambda r: -(r[3])):
                flag = " ★LIVE-真试验" if pid in live else ""
                print("     %-50s slots=%-6d asg=%-5d%s" % ((name or "")[:50], ns, na, flag))

    print("\n" + "=" * 78)
    print("5. 同名试验重复版本 TOP 15（B 方案要解决的体积根因）")
    print("=" * 78)
    dup = defaultdict(int)
    for pid, name, created in plans:
        dup[name or "(无名)"] += 1
    for k, v in sorted(dup.items(), key=lambda x: -x[1])[:15]:
        if v > 1:
            print("  %-56s %d 版" % (k[:56], v))

    print("\n提示：清理前 read skill book-plot-plan-storage-slimming 的『风险边界』一节。")


if __name__ == "__main__":
    main()
