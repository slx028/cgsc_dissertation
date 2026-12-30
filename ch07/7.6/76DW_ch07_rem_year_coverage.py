# -*- coding: utf-8 -*-
r"""
第七章第六节（REM）前置：746 条关系记录的年份可得性盘点
=========================================================
用途
----
关系事件模型（REM）需要每条事件有时间戳 t。本脚本不改动任何数据，
只对 nodes85+edges(p1-p4).xlsx 的 edges_746 逐条判定"年份可得性"，
为"第六节是否成立"提供可复算的依据。

判定规则（四档）
----------------
1. 确年     : 该记录可对应一处史料直记的系年事件（锚点表 ANCHORS）。
2. 确年_存疑: 有锚点，但年份落在当事人[生年,卒年]之外 —— 或为节点生卒有误，
              或为关系归属有误。单独标出，不入正文之数。
3. 区间     : 两端生卒俱全，事件只能落在二人生涯交集之内；有区间而无确年，
              REM 不能用作 t，只能作粗序参照。
4. 仅期     : 只有 period（P1–P4），无年、无区间。
5. 无考     : 两端皆无生卒，且无 period 之外任何时间信息。

输入
----
..\_code chapter\ch08\nodes85+edges(p1-p4).xlsx
   - nodes_total : id, Label, 身份, birth_year, death_year, ...
   - edges_746   : source, target, label_s, label_t, relationship_type,
                   relationship_dir, period

输出
----
_output\year_coverage.csv          746 行，逐条判定
_output\year_coverage_summary.csv  分档、分期、分类型汇总

运行
----
python 76DW_ch07_rem_year_coverage.py
"""

import csv
import os

import openpyxl

BASE = r"D:\cgsc_dissertation"
XLSX = os.path.join(BASE, "_code chapter", "ch08", "nodes85+edges(p1-p4).xlsx")
OUT_DIR = os.path.join(BASE, "_code chapter", "ch07", "7.6", "_output")

MIN_AGE = 15   # 发起关系行为的最低年龄，用于识别"年岁不合"的锚点

# ---------------------------------------------------------------
# 锚点表：只收"史料直记其年"的事件，且在 ch04 第一节/第二节或
# 《澄观四期期末事件考证》中可核。键为 (source, target, type, period)，
# 因同一对、同一类型可能跨期重复，须以 period 定位到唯一记录。
# ---------------------------------------------------------------
ANCHORS = {
    ("EM01", "MO00", "遇恩得度", "P1"): (
        748, "年", "《宋高僧传》卷五；ch04 第一节：天宝七载（748）蒙恩得度"
    ),
    ("MO08", "MO00", "师徒", "P1"): (
        757, "年", "《法界宗五祖略记》；ch04 第一节：至德二年（757）受具戒于昙一"
    ),
    ("EM03", "MO00", "召译不空译场", "P1"): (
        768, "年", "《宋高僧传》：大历三年（768）诏入内，与不空译经，为润文大德"
    ),
    ("MO11", "MO00", "师徒", "P2"): (
        775, "年", "《宋高僧传》：大历十年（775）从湛然习天台止观"
    ),
    ("MA17", "MO00", "请法", "P2"): (
        791, "年", "ch04 第二节：贞元七年（791）河东节度使李自良请于崇福寺讲"
    ),
    ("EM04", "MO00", "诏译赐号", "P2"): (
        796, "年", "《宋高僧传》：贞元十二年（796）奉诏入京译《华严》后分；799 赐号同组"
    ),
    # 以下两条有锚点，但年份与生卒冲突，单列"确年_存疑"
    ("MO33", "MO00", "护法", "P2"): (
        788, "年", "ch04 第二节：贞元四年（788）寺主贤林请讲新疏〔贤林生 788，冲突〕"
    ),
    ("MA24", "MO00", "迎请", "P2"): (
        791, "年", "ch04 第二节：贞元七年（791）德宗遣中使李辅光宣诏〔李辅光生 779，时年十二〕"
    ),
}


def load():
    wb = openpyxl.load_workbook(XLSX, read_only=True, data_only=True)
    nodes = {}
    for r in wb["nodes_total"].iter_rows(min_row=2, values_only=True):
        nid = r[0]
        nodes[nid] = {
            "label": r[1],
            "identity": r[3],
            "birth": _num(r[4]),
            "death": _num(r[5]),
        }
    edges = [r for r in wb["edges_746"].iter_rows(min_row=2, values_only=True)]
    wb.close()
    return nodes, edges


def _num(v):
    """生卒年转 int；'?'、空、非数字一律 None。"""
    if v is None:
        return None
    s = str(v).strip()
    if not s or s in ("?", "？"):
        return None
    s = s.replace("–", "-").replace("—", "-")
    if "-" in s:            # 形如 "738-839" 的区间
        s = s.split("-")[0]
    try:
        return int(float(s))
    except ValueError:
        return None


def lifespan(nodes, nid):
    n = nodes.get(nid, {})
    return n.get("birth"), n.get("death")


def classify(nodes, edges):
    rows = []
    for i, r in enumerate(edges, start=1):
        src, tgt, ls, lt, typ, _, period = r[0], r[1], r[2], r[3], r[4], r[5], r[6]
        sb, sd = lifespan(nodes, src)
        tb, td = lifespan(nodes, tgt)
        status, year, w0, w1 = "仅期", "", "", ""
        evidence, precision, note = "", "", ""

        anchor = ANCHORS.get((src, tgt, typ, period))
        if anchor:
            y, prec, ev = anchor
            year, precision, evidence = y, prec, ev
            # 与生卒核校：年份须落在双方生涯之内
            ok_s = (sb is None or y >= sb) and (sd is None or y <= sd)
            ok_t = (tb is None or y >= tb) and (td is None or y <= td)
            # 年龄核校：发起方在事件之年至少 MIN_AGE 岁，否则与"请讲/宣诏/护法"一类行迹不合
            age_s = y - sb if sb is not None else None
            young = age_s is not None and age_s < MIN_AGE
            if ok_s and ok_t and not young:
                status = "确年"
            else:
                status = "确年_存疑"
                bits = []
                if not ok_s:
                    size_s = f"{sb}–{sd}"
                    bits.append(f"{ls}（{size_s}）")
                if not ok_t:
                    bits.append(f"{lt}（{tb}–{td}）")
                if young:
                    bits.append(f"{ls}时年{age_s}岁（生{sb}）")
                note = "；".join(bits) + "，年份与生涯不合"
        elif sb is not None and sd is not None and tb is not None and td is not None:
            w0, w1 = max(sb, tb), min(sd, td)
            if w0 <= w1:
                status = "区间"
                note = f"二人生涯交集 {w0}–{w1}"
            else:
                status = "无考"
                note = f"生涯无交集（{sb}–{sd} 与 {tb}–{td}）"
        elif sb is None and sd is None and tb is None and td is None:
            status = "无考"
        else:
            status = "仅期"

        rows.append({
            "event_id": f"E{i:03d}",
            "source": src,
            "target": tgt,
            "label_s": ls,
            "label_t": lt,
            "type": typ,
            "period": period,
            "status": status,
            "year": year,
            "window_start": w0,
            "window_end": w1,
            "precision": precision,
            "evidence": evidence,
            "note": note,
        })
    return rows


def summarize(rows):
    out = []
    total = len(rows)

    def add(dim, key, n, extra=""):
        out.append({"维度": dim, "取值": key, "条数": n,
                    "占比": f"{100 * n / total:.1f}%", "备注": extra})

    # 分档
    for k, v in sorted(_count(rows, "status").items(), key=lambda x: -x[1]):
        add("年份可得性", k, v)
    # 分期
    for k, v in sorted(_count(rows, "period").items()):
        add("四期", k, v)
    # 是否涉澄观
    cg = sum(1 for r in rows if r["source"] == "MO00" or r["target"] == "MO00")
    add("是否涉澄观", "涉澄观", cg)
    add("是否涉澄观", "不涉澄观", total - cg)
    # 涉澄观者中的分档
    for k, v in _count([r for r in rows if "MO00" in (r["source"], r["target"])], "status").items():
        add("涉澄观·分档", k, v)
    # 类型前 15
    for k, v in sorted(_count(rows, "type").items(), key=lambda x: -x[1])[:15]:
        add("关系类型（前15）", k, v)
    return out


def _count(rows, key):
    d = {}
    for r in rows:
        d[r[key]] = d.get(r[key], 0) + 1
    return d


def main():
    os.makedirs(OUT_DIR, exist_ok=True)
    nodes, edges = load()
    rows = classify(nodes, edges)
    summary = summarize(rows)

    p1 = os.path.join(OUT_DIR, "year_coverage.csv")
    with open(p1, "w", newline="", encoding="utf-8-sig") as f:
        w = csv.DictWriter(f, fieldnames=list(rows[0].keys()))
        w.writeheader()
        w.writerows(rows)

    p2 = os.path.join(OUT_DIR, "year_coverage_summary.csv")
    with open(p2, "w", newline="", encoding="utf-8-sig") as f:
        w = csv.DictWriter(f, fieldnames=["维度", "取值", "条数", "占比", "备注"])
        w.writeheader()
        w.writerows(summary)

    # 控制台摘要
    print(f"记录总数 {len(rows)}")
    for r in summary:
        if r["维度"] == "年份可得性":
            print(f"  {r['取值']:<8} {r['条数']:>4}  {r['占比']}")
    print("\n确年记录：")
    for r in rows:
        if r["status"] == "确年":
            print(f"  {r['event_id']} {r['label_s']}→{r['label_t']} "
                  f"[{r['type']}] {r['year']} {r['period']}")
    print("\n存疑记录：")
    for r in rows:
        if r["status"] == "确年_存疑":
            print(f"  {r['event_id']} {r['label_s']}→{r['label_t']} "
                  f"[{r['type']}] {r['year']} {r['period']}  {r['note']}")
    print(f"\n已写出：{p1}\n         {p2}")


if __name__ == "__main__":
    main()
