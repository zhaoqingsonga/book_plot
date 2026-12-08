#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
恢复 / 检查 book_plot 的「田间种植」(designplot) 入口

背景：2026-10-28 提交 7fbf8b6 把 designplot 模块从 app.R 摘除，2026-11-29 恢复。
恢复必须改三处，只改第一处（source 块）不生效 —— 本脚本一次做完三处，并给出验收判据。

用法：
    python3 restore_designplot_entry.py --check      # 只看现状，不改
    python3 restore_designplot_entry.py --apply      # 备份 + 改三处
    python3 restore_designplot_entry.py --verify     # 改完重启后用 curl 验收

改完务必：
    cd ~/GitHub/book_plot
    Rscript -e 'parse("app.R"); cat("语法OK\\n")'
    pm2 restart book-plot
    python3 restore_designplot_entry.py --verify
"""
import argparse
import io
import os
import re
import shutil
import subprocess
import sys
import time

APP = os.path.expanduser("~/GitHub/book_plot/app.R")

SOURCE_BLOCK_RE = re.compile(
    r"^#.*田间种植设计模块.*\n"
    r"(?:# source\(\"shared/designplot/[^\n]*\n)+",
    re.M,
)

SOURCE_BLOCK_NEW = (
    '# 田间种植设计模块（2026-11-29 恢复加载，库仍用 data/field_book.sqlite）\n'
    'source("shared/designplot/constants.R")\n'
    'source("shared/designplot/sqlite_persistence.R")\n'
    'source("shared/designplot/parsers.R")\n'
    'source("shared/designplot/core_design.R")\n'
    'source("shared/designplot/app_ui.R", local = TRUE)\n'
    'source("shared/designplot/app_server.R", local = TRUE)\n'
)

TABPANEL_OLD_RE = re.compile(
    r"[ \t]*# === 5\. 田间种植 ===[ \t]*\n"
    r"[ \t]*#[ \t]*已移至独立软件[^\n]*\n"
)

TABPANEL_NEW = (
    '  # === 5. 田间种植（2026-11-29 恢复入口）===\n'
    '  tabPanel(\n'
    '    "田间种植",\n'
    '    icon = icon("seedling"),\n'
    '    buildDesignplotUI()\n'
    '  ),\n'
)

SERVER_OLD_RE = re.compile(
    r"[ \t]*#[ \t]*buildDesignplotServer\(input, output, session\)[^\n]*\n"
)

SERVER_NEW = "  buildDesignplotServer(input, output, session)\n"


def read_app():
    if not os.path.exists(APP):
        sys.exit(f"找不到 {APP}")
    return io.open(APP, encoding="utf-8").read()


def status(s):
    """返回三处的当前状态：'ok' / 'missing'"""
    src_ok = 'source("shared/designplot/app_server.R"' in s and \
             not re.search(r'^# source\("shared/designplot/app_server\.R"', s, re.M)
    tab_ok = 'buildDesignplotUI()' in s
    srv_ok = bool(re.search(r'^[ \t]*buildDesignplotServer\(input, output, session\)', s, re.M))
    return src_ok, tab_ok, srv_ok


def cmd_check():
    s = read_app()
    src_ok, tab_ok, srv_ok = status(s)
    print(f"文件: {APP}  ({len(s)} 字符)")
    print()
    print(f"  [1] source 块        : {'✅ 已加载' if src_ok else '❌ 被注释'}")
    print(f"  [2] tabPanel 入口    : {'✅ 存在' if tab_ok else '❌ 缺失'}")
    print(f"  [3] buildDesignplotServer : {'✅ 已调用' if srv_ok else '❌ 被注释'}")
    print()
    if src_ok and tab_ok and srv_ok:
        print("→ 三处齐全。若页面仍无「田间种植」，先看是否改了没重启、或重启没成功。")
        return 0
    print("→ 未齐全。改完三处再重启，只改 [1] 不会生效。")
    print("  python3 restore_designplot_entry.py --apply")
    return 1


def cmd_apply():
    s = read_app()
    src_ok, tab_ok, srv_ok = status(s)
    if src_ok and tab_ok and srv_ok:
        print("三处都已就位，无需修改。")
        return 0

    bak = f"{APP}.bak-{time.strftime('%Y%m%d-%H%M%S')}"
    shutil.copy2(APP, bak)
    print(f"已备份 -> {bak}")

    changed = []

    if not src_ok:
        s2, n = SOURCE_BLOCK_RE.subn(SOURCE_BLOCK_NEW, s, count=1)
        if n == 0:
            print("  ⚠️ [1] source 块未匹配到，需手工处理（见 SKILL.md §零）")
        else:
            s = s2
            changed.append("[1] source 块")

    if not tab_ok:
        s2, n = TABPANEL_OLD_RE.subn(TABPANEL_NEW, s, count=1)
        if n == 0:
            print("  ⚠️ [2] tabPanel 占位注释未匹配到，需手工处理（见 SKILL.md §零）")
        else:
            s = s2
            changed.append("[2] tabPanel 入口")

    if not srv_ok:
        s2, n = SERVER_OLD_RE.subn(SERVER_NEW, s, count=1)
        if n == 0:
            print("  ⚠️ [3] buildDesignplotServer 注释行未匹配到，需手工处理（见 SKILL.md §零）")
        else:
            s = s2
            changed.append("[3] buildDesignplotServer")

    if not changed:
        print("没有实际改动，原文件未写回。")
        return 1

    io.open(APP, "w", encoding="utf-8").write(s)
    print(f"已修改: {', '.join(changed)}")
    print()
    print("下一步（顺序不能乱）：")
    print("  cd ~/GitHub/book_plot")
    print("  Rscript -e 'parse(\"app.R\"); cat(\"语法OK\\n\")'")
    print("  pm2 restart book-plot")
    print("  python3 restore_designplot_entry.py --verify")
    return 0


def cmd_verify():
    url = "http://localhost:3681/"
    tmp = "/tmp/bp_verify.html"
    try:
        subprocess.run(["curl", "-s", "-m", "20", url, "-o", tmp], check=True)
    except Exception as e:
        print(f"curl 失败: {e}")
        return 2

    size = os.path.getsize(tmp)
    html = io.open(tmp, encoding="utf-8", errors="ignore").read()

    tabs = re.findall(r'data-value="([^"]*)"', html)
    has_entry = "田间种植" in tabs or "田间种植" in html
    subs = {k: html.count(k) for k in ["田间规划", "种植试验", "种植展示", "播种列表", "田间布局图"]}

    print(f"页面大小: {size} 字节")
    print(f"  恢复前基线 164350 → 恢复后应约 199638")
    print(f"  「田间种植」入口: {'✅ 有' if has_entry else '❌ 无'}")
    for k, v in subs.items():
        print(f"  {k}: {'✅' if v else '❌'} ({v})")

    ok = has_entry and all(subs.values()) and size > 180000
    print()
    print("→ 全部通过，恢复成功。" if ok else "→ 未通过。检查 pm2 日志与 app.R 三处改动。")
    return 0 if ok else 1


def main():
    ap = argparse.ArgumentParser(description="恢复 book_plot 田间种植入口")
    g = ap.add_mutually_exclusive_group(required=True)
    g.add_argument("--check", action="store_true", help="只看现状")
    g.add_argument("--apply", action="store_true", help="备份并修改三处")
    g.add_argument("--verify", action="store_true", help="curl 验收重启后的页面")
    a = ap.parse_args()
    if a.check:
        sys.exit(cmd_check())
    if a.apply:
        sys.exit(cmd_apply())
    sys.exit(cmd_verify())


if __name__ == "__main__":
    main()
