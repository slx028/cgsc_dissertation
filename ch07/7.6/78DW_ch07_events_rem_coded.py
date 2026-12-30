# -*- coding: utf-8 -*-
"""
ch07 7.6 关系事件表：人工编码版（v4）
——自动抽取只能给候选，不能给结论。本文件把 102 个自动候选逐条判定后，保留 32 条文本直证的 dyad。

字段口径：
  year/month/day  取自年谱纪年；无月日者 precision=year
  sender/receiver direction=them2cg 表示对方发起、澄观受；cg2them 反之；mutual 为共事
  type            六类：诏请迎送 / 请法讲说 / 师承受戒 / 译场共事 / 护法供养 / 撰述赠序
  conf            high=原文直述二人关系；mid=名单式并记；low=间接（经由第三人）
  note            判定理由或存疑点
输出：_output/events_rem.csv
"""
import csv, os, collections

OUT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "_output")
os.makedirs(OUT, exist_ok=True)

# (year, month, day, alter, direction, type, conf, quote, note)
EV = [
    (746, "", "", "体真", "them2cg", "师承受戒", "high", "年九岁，礼本州宝林寺禅德体真大师为师", "《妙觉塔记》；宋高僧传作“霈禅师”"),
    (757, "", "", "昙一", "them2cg", "师承受戒", "high", "师受具戒于昙一大师门下", "《法界宗五祖略记》"),
    (757, "", "", "常照", "them2cg", "师承受戒", "high", "又礼常照禅师，授菩萨戒", "同上"),
    (768, "", "", "不空", "mutual", "译场共事", "high", "代宗大历三年，诏师入内，与大辩正不空三藏于大兴善寺译经，命为润文大德", "《法界宗五祖略记》"),
    (771, "", "", "不空", "mutual", "译场共事", "high", "至六年进所译经，凡七十七部，一百二十卷", "《法界宗五祖略记》十二；译场之收束"),
    (758, "", "", "醴", "them2cg", "师承受戒", "high", "干元中，依润州栖霞寺醴律师，学相部律", "《宋高僧传》；乾元中(758-760)，无确年，按区间计"),
    (766, "", "", "慧量", "them2cg", "师承受戒", "low", "大历初于瓦官传涅槃、起信等经论，又从成都慧量，覆寻三论", "《释门正统》；大历初，年谱系于764条，无确年"),
    (772, "", "", "慧量", "them2cg", "师承受戒", "high", "七年，往剡溪，从成都慧量法师，覆寻《三论》", "《宋高僧传》；大历七年"),
    (775, "", "", "湛然", "them2cg", "师承受戒", "high", "十年就苏州，从湛然法师习天台《止观》《法华》《维摩》等经疏", "《宋高僧传》"),
    (775, "", "", "牛头忠", "them2cg", "师承受戒", "high", "又谒牛头山忠师", "《宋高僧传》"),
    (775, "", "", "道钦", "them2cg", "师承受戒", "high", "径山钦师，咨决南宗禅法", "《宋高僧传》；道钦即径山钦"),
    (775, "", "", "无名", "them2cg", "师承受戒", "high", "洛阳无名师，咨决南宗禅法", "《宋高僧传》；《景德传灯录》列澄观为无名法嗣"),
    (775, "", "", "慧云", "them2cg", "师承受戒", "high", "复见慧云禅师，了北宗玄理", "《宋高僧传》"),
    (784, "", "", "贤林", "them2cg", "请法讲说", "high", "时寺主贤林，请讲大经，并演诸论", "《宋高僧传》；在五台大华严寺"),
    (788, "1", "", "贤林", "them2cg", "请法讲说", "high", "四年春正月，寺主贤林请讲新疏", "《宋高僧传》；贞元四年正月"),
    (791, "", "", "李自良", "them2cg", "请法讲说", "high", "贞元七年，河东节度使李自良，请师于崇福寺讲新疏", "《法界宗五祖略记》"),
    (791, "", "", "李辅光", "them2cg", "诏请迎送", "high", "德宗闻其风，遣中使李辅光，宣诏入都", "同上"),
    (795, "", "", "德宗", "them2cg", "护法供养", "high", "德宗赐澄观清凉法师教授和上", "《佛祖统纪》卷51；与796赐紫衲为两事"),
    (796, "6", "5", "般若", "mutual", "译场共事", "high", "贞元十二年，於六月五日为始翻译", "《法界宗五祖略记》二十；与795译场名录同为一事，取日级系年"),
    (795, "", "", "广济", "mutual", "译场共事", "mid", "东都天宫寺沙门广济译语", "译场名录"),
    (795, "", "", "道弘", "mutual", "译场共事", "mid", "成都府正觉寺沙门道弘润文", "译场名录"),
    (795, "", "", "智通", "mutual", "译场共事", "mid", "保寿寺沙门智通缀文", "译场名录"),
    (796, "4", "", "德宗", "them2cg", "护法供养", "high", "帝悦，赐紫衲方袍，礼为教授和尚", "《法界宗五祖略记》；四月诞节"),
    (796, "", "", "李诜", "them2cg", "诏请迎送", "high", "宣河东节度使礼部尚书李诜，备礼迎师入京", "同上；贞元十二年"),
    (798, "2", "24", "般若", "mutual", "译场共事", "high", "至十四年二月二十四日译就，共四十卷，进上", "《法界宗五祖略记》二十；与796-06-05为首尾"),
    (798, "4", "", "德宗", "them2cg", "请法讲说", "high", "是年四月，帝生诞，诏请师於麟德殿，开示新译华严宗旨，羣臣大集", "同上二十一；群像段之主体为帝，非群像"),
    (798, "5", "", "霍仙鸣", "them2cg", "诏请迎送", "high", "五月遣中使霍仙鸣，传宣催入", "年谱原系791，前稿改796，今从法界宗序列改798；三说并陈"),
    (796, "", "", "圆照", "mutual", "译场共事", "mid", "西明寺赐紫沙门圆照笔受", "译场名录；另见“圆照鉴虚灵邃澄观润文证义”"),
    (796, "", "", "鉴虚", "mutual", "译场共事", "mid", "章敬寺沙门鉴虚润文", "译场名录"),
    (796, "", "", "灵邃", "mutual", "译场共事", "mid", "圆照鉴虚灵邃澄观润文证义", "译场名录"),
    (799, "4", "", "德宗", "them2cg", "诏请迎送", "high", "四月帝诞节，勅有司备仪辇，迎教授和尚入内殿，阐扬大经", "《法界宗五祖略记》；贞元十五年"),
    (799, "", "", "德宗", "them2cg", "护法供养", "high", "贞元十五年，诏受镇国大师号，进天下大僧录", "同上；与四月讲经为两事"),
    (805, "", "", "顺宗", "them2cg", "诏请迎送", "high", "永贞元年，顺宗登帝位，诏师於兴唐寺为造普光殿、华严阁", "《法界宗五祖略记》二十七"),
    (807, "", "", "武元衡", "them2cg", "请法讲说", "high", "宪宗元和二年，南康王韦臬、相国武元衡，请着法界观玄镜一卷", "《法界宗五祖略记》"),
    (807, "", "", "韦皋", "them2cg", "请法讲说", "mid", "同上；“南康王韦臬”当即韦皋", "名讳异写，须核"),
    (810, "3", "", "宪宗", "them2cg", "诏请迎送", "high", "元和五年，宪宗宣诏澄观入内讲法，勅铸金印，加号大统国师", "《历朝释氏资鉴》"),
    (810, "", "", "宗密", "them2cg", "撰述赠序", "low", "宗密于恢觉寺遇灵峯闍黎，得授清凉澄观《华严经疏》", "间接：经灵峰转授，非直接授受"),
    (811, "", "", "宗密", "them2cg", "师承受戒", "high", "宗密向澄观遥述门人之礼", "《法界宗五祖略记》五祖传"),
    (831, "", "", "文宗", "them2cg", "师承受戒", "high", "文宗太和五年，帝受心戒於师，誓不食蛤", "《法界宗五祖略记》三十一；妙觉塔记作大和辛亥受心印，双源"),
    (837, "", "", "文宗", "them2cg", "护法供养", "high", "开成元年，帝以师百岁寿诞，赐衣财食味，加封大统国师", "同上"),
    (839, "3", "6", "文宗", "them2cg", "护法供养", "high", "开成三年三月，清凉国师澄观入寂，帝谓以祖圣宗仰，特辍朝三日", "《释氏稽古略》"),
    (839, "", "", "裴休", "them2cg", "撰述赠序", "high", "裴相国铭", "裴休撰《妙觉塔记》并铭"),
    (839, "", "", "海岸", "cg2them", "师承受戒", "high", "谓其徒海岸等曰：吾闻偶运无功，先圣悼叹", "《佛祖历代通载》；临终付嘱"),
]

rows = []
for i, (y, m, dd, alter, dr, tp, conf, q, note) in enumerate(EV, 1):
    prec = "day" if dd else ("month" if m else "year")
    # 乾元中 / 大历初 等区间事件：按年份置 interval，窗口在该行 note 标注
    WEND = {758: 760, 766: 768}   # 乾元中=758-760；大历初=766-768
    if y in WEND and not m and not dd:
        prec = "interval"
    sender = alter if dr == "them2cg" else ("澄观" if dr == "cg2them" else "")
    receiver = "澄观" if dr == "them2cg" else (alter if dr == "cg2them" else "")
    rows.append(dict(event_id=f"R{i:03d}", year=y, month=m, day=dd, precision=prec,
                     sender=sender, receiver=receiver, alter=alter, direction=dr, type=tp,
                     window_end=WEND.get(y, "") if prec == "interval" else "",
                     confidence=conf, quote=q, note=note))

cy = collections.Counter(r["year"] for r in rows)
cm = collections.Counter((r["year"], r["month"]) for r in rows if r["month"])
for r in rows:
    r["tied"] = 1 if (cm[(r["year"], r["month"])] > 1 if r["month"] else cy[r["year"]] > 1) else 0

head = ["event_id", "year", "month", "day", "precision", "window_end", "tied", "sender", "receiver", "alter",
        "direction", "type", "confidence", "quote", "note"]
p = os.path.join(OUT, "events_rem.csv")
with open(p, "w", encoding="utf-8-sig", newline="") as f:
    w = csv.writer(f)
    w.writerow(head)
    for r in rows:
        w.writerow([r.get(h, "") for h in head])

print("条数", len(rows))
print("方向", dict(collections.Counter(r["direction"] for r in rows)))
print("类型", dict(collections.Counter(r["type"] for r in rows)))
print("置信", dict(collections.Counter(r["confidence"] for r in rows)))
print("精度", dict(collections.Counter(r["precision"] for r in rows)))
for a, b, nm in [(738, 768, "P1"), (769, 799, "P2"), (800, 810, "P3"), (811, 839, "P4")]:
    print(f"  {nm}: {sum(1 for r in rows if a <= r['year'] <= b)}")
print("tied", sum(r["tied"] for r in rows), "| 年份", len({r['year'] for r in rows}))
print("发送者去重", len({r['sender'] for r in rows} - {"", "澄观"}))
