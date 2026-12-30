# -*- coding: utf-8 -*-
"""
ch07 7.6 关系事件表 v3：以段落级 80 组为骨架，子句级取类型
输入：2025澄观年谱_new.docx；nodes85+edges(p1-p4).xlsx
输出：_output/events_rem.csv

v3 规则（与 v1/v2 的差别）：
  1. 骨架 = "以澄观为端、对方在 85 人框内"的段落，按（年、对方）成组；不因多人群像而拆散，
     也不把同段两句不相干的句子配对（类型只从"同时含澄观/师与该名"的子句取）。
  2. 子句缺主语时回退到段级（basis=paragraph），并标 review=check。
  3. type 由动词规则给出 type_guess；type 列留空，供人工定稿。
  4. 多史料同组时合并，n_sources=不同书名数；bulk=1 表示"咸慕/结交"类群像。
"""
import docx, re, openpyxl, csv, os, collections

ZP = r"D:\cgsc_dissertation\2025澄观年谱_new.docx"
NODES = r"D:\cgsc_dissertation\_code chapter\ch08\nodes85+edges(p1-p4).xlsx"
OUT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "_output")
os.makedirs(OUT, exist_ok=True)

lab = {}
wb = openpyxl.load_workbook(NODES, read_only=True, data_only=True)
for r in wb["nodes_total"].iter_rows(min_row=2, values_only=True):
    if r[0] and r[1]:
        lab[r[1].strip()] = r[0]
wb.close()
NAMES = [n for n in lab if n != "澄观"]

d = docx.Document(ZP)
paras = [x.text.strip() for x in d.paragraphs if x.text.strip()]
cur = None
rows = []
for p in paras:
    m = re.match(r"^#{0,4}\s*(\d{3})年", p) or re.match(r"^(\d{3})年，", p)
    if m:
        cur = int(m.group(1))
        continue
    if cur:
        rows.append((cur, p))

SUBJ = re.compile(r"澄觀|澄观|國師|国师|師(?!子|資|資)|師受|師禮|師從|師乃|師遂|師即|師便|師仍|師又|師因|師以|師自")
TYPE_RULES = [
    ("译场共事", r"譯|译|潤文|润文|刊正|筆受|笔受|梵夾|梵夹"),
    ("诏请迎送", r"詔|敕|遣|迎|宣|召|徵|征|延|請|请|命|賜|赐"),
    ("师承受戒", r"受戒|受具|禮|礼|從|从|依|學|学|謁|谒|參|参|師事|师事|為師|为师|授"),
    ("请法讲说", r"講|讲|說|说|闡|阐|問|问|咨決|咨决|討論|讨论"),
    ("护法供养", r"護|护|供養|供养|施|贈|赠|度|供"),
    ("撰述赠序", r"撰|述|造|註|注|疏|鈔|钞|序|銘|铭"),
]
def tguess(t):
    for k, v in TYPE_RULES:
        if re.search(v, t):
            return k
    return ""

BULK_RE = re.compile(r"咸慕|歸向|归向|結交|结交|禮而師之|礼而师之|或從戒訓|或从戒训")
SRC_RE = re.compile(r"《([^》]{2,28})》")
BOOK_OK = re.compile(r"傳|传|記|记|錄|录|統紀|统纪|略記|略记|僧傳|僧传|通論|通论|資鑑|资鉴|稽古|會玄|会玄|塔記|塔记|山志|道影|贊|赞|正統|正统")

def direction(t):
    if re.search(r"譯|译|潤文|润文|梵夾|梵夹", t):
        return "mutual"
    if re.search(r"詔|敕|遣|迎|宣|召|徵|征|延|請|请|命|賜|赐", t):
        return "them2cg"
    if re.search(r"受戒|受具|禮|礼|從|从|依|學|学|謁|谒|參|参|師事|师事|為師|为师|授", t):
        return "them2cg"
    if re.search(r"講|讲|說|说|撰|述|造|註|注|疏|序|銘|铭", t):
        return "cg2them"
    return ""

groups = collections.OrderedDict()
for y, p in rows:
    if not SUBJ.search(p):
        continue
    ns = [n for n in NAMES if n in p]
    if not ns:
        continue
    for n in ns:
        k = (y, n)
        if k not in groups:
            groups[k] = {"year": y, "alter": n, "texts": [p], "sources": set(),
                         "bulk": 1 if BULK_RE.search(p) else 0}
        else:
            groups[k]["texts"].append(p)
            groups[k]["bulk"] = max(groups[k]["bulk"], 1 if BULK_RE.search(p) else 0)
        groups[k]["sources"] |= {s for s in SRC_RE.findall(p) if BOOK_OK.search(s)}

out = []
for (y, n), g in groups.items():
    # 找"同时含澄观/师与对方"的子句
    best = ""
    for t in g["texts"]:
        for c in re.split(r"[。；\n　]+", t):
            if len(c.strip()) >= 4 and SUBJ.search(c) and n in c:
                best = c.strip()
                break
        if best:
            break
    basis = "clause" if best else "paragraph"
    if not best:
        best = g["texts"][0]
    tp = tguess(best)
    dr = direction(best)
    mon = re.search(r"(\d{1,2})月", best) or re.match(r"^(\d{1,2})月", g["texts"][0])
    mv = ""
    if mon:
        mv = mon.group(1) if mon.re is not None and mon.lastindex else ""
        if not mv:
            m2 = re.match(r"^(\d{1,2})月", g["texts"][0])
            mv = m2.group(1) if m2 else ""
    dm = re.search(r"[\d]{1,2}月([\d]{1,2})日", best)
    dv = dm.group(1) if dm else ""
    prec = "day" if dv else ("month" if mv else "year")
    review = "ok" if (tp and dr and basis == "clause") else "check"
    out.append({"year": y, "alter": n, "month": mv, "day": dv, "precision": prec,
                "type_guess": tp, "direction": dr or "unknown", "basis": basis,
                "n_sources": len(g["sources"]), "sources": ";".join(sorted(g["sources"])),
                "bulk": g["bulk"], "review": review, "quote": best[:110].replace("\n", " "),
                "n_paras": len(g["texts"])})

cnt_y = collections.Counter(e["year"] for e in out)
cnt_m = collections.Counter((e["year"], e["month"]) for e in out if e["month"])
for e in out:
    e["tied"] = (1 if cnt_y[e["year"]] > 1 else 0) if e["precision"] == "year" else \
                (1 if cnt_m[(e["year"], e["month"])] > 1 else 0) if e["precision"] == "month" else 0
    e["sender"] = e["alter"] if e["direction"] == "them2cg" else ("澄观" if e["direction"] == "cg2them" else "")
    e["receiver"] = "澄观" if e["direction"] == "them2cg" else (e["alter"] if e["direction"] == "cg2them" else "")

out.sort(key=lambda x: (x["year"], x["month"] or "99", x["alter"]))
head = ["event_id", "year", "month", "day", "precision", "tied", "sender", "receiver", "alter",
        "direction", "type_guess", "type", "n_sources", "n_paras", "sources", "bulk", "basis", "review", "quote"]
p = os.path.join(OUT, "events_rem.csv")
with open(p, "w", encoding="utf-8-sig", newline="") as f:
    w = csv.writer(f)
    w.writerow(head)
    for i, e in enumerate(out, 1):
        w.writerow([f"R{i:03d}", e["year"], e["month"], e["day"], e["precision"], e["tied"],
                    e["sender"], e["receiver"], e["alter"], e["direction"], e["type_guess"], "",
                    e["n_sources"], e["n_paras"], e["sources"], e["bulk"], e["basis"], e["review"], e["quote"]])

print("事件数", len(out), "| 剔 bulk", sum(1 for e in out if not e["bulk"]))
print("精度", dict(collections.Counter(e["precision"] for e in out)))
print("tied", sum(e["tied"] for e in out))
print("方向", dict(collections.Counter(e["direction"] for e in out)))
print("类", dict(collections.Counter(e["type_guess"] or "(空)" for e in out)))
print("取型依据", dict(collections.Counter(e["basis"] for e in out)))
print("需复核", sum(1 for e in out if e["review"] == "check"))
for a, b, nm in [(738, 768, "P1"), (769, 799, "P2"), (800, 810, "P3"), (811, 839, "P4")]:
    print(f"  {nm}: {sum(1 for e in out if a <= e['year'] <= b)}")
print("单源", sum(1 for e in out if e["n_sources"] <= 1), "| 年份覆盖", len({e['year'] for e in out}))
print("多人段(bulk)", sum(1 for e in out if e["bulk"]))
