# -*- coding: utf-8 -*-
"""
23DW_ch02_表1-20至1-27_CBETA统计.py
ch02 第一节“帝网地位量化论证”所据的 CBETA 检索统计。
正文提到的四份检索结果文件（帝网.txt、因陀罗网.txt、六相.txt、十玄门.txt）由 CBReader
全文检索导出，置于 _input/cbeta/；本脚本据其重算表1-20—表1-27，供 ch02 正文引用。

输入：ch02/_input/cbeta/ 四份 CBReader 导出（JSON，记录形如 "藏,册,经号,页"）
      ch02/_input/cbeta/ 三份“各经出现次数”索引表（含经名、作译者；导出本身不含经名）
输出：本目录下 表1-20.csv … 表1-27.csv

口径：
  1. 记录条数取去重后的行数；部数按“藏+经号”去重（按“藏+册+经号”会把 X 藏算成 251 部）。
  2. 表1-24 须同时限定藏别与经号：X 藏另有 0279 号经，只按经号筛会把 T0279 的六相算成 3 条。
  3. 法藏、澄观著作按人定书目：明清另有两位同名法藏（J B299 三峰藏和尚语录、X 1279 五宗原）须排除；
     大香山隐士释法藏（F1084）同名异人，书稿表1-25 的“15 部、44 条”未计，表1-26 单列一行。
  4. 表1-9（双词条卷次分布）需 CBETA 卷页对照方能由页码推卷次，本目录未含该对照表，未生成。
"""
import os
import json
import pandas as pd

HERE = os.path.dirname(os.path.abspath(__file__))
SRC = os.path.normpath(os.path.join(HERE, '..', '_input', 'cbeta'))
NAMESAKE = {('J', 'B299'), ('X', '1279')}
F1084 = '1084'


def load_records(fn):
    o = json.load(open(os.path.join(SRC, fn), encoding='utf-8'))
    recs = []
    for s in o['search_sutra']:
        parts = [x.strip() for x in s.split(',')]
        if len(parts) >= 4:
            recs.append(tuple(parts[:4]))
    return set(recs)


def is_fazang(row, with_f1084):
    if '法藏' not in str(row['作译者']):
        return False
    key = (str(row['藏别']).strip(), str(row['经号']).strip())
    if key in NAMESAKE:
        return False
    if key[1] == F1084 and not with_f1084:
        return False
    return True


def dump(df, name):
    df.to_csv(os.path.join(HERE, name + '.csv'), index=False, encoding='utf-8-sig')
    print('\n==', name)
    print(df.to_string(index=False))


def main():
    di = load_records('帝網.txt')
    yin = load_records('因陀羅網.txt')
    liu = load_records('六相.txt')
    shi = load_records('十玄門.txt')
    both = di | yin

    rows = []
    for name, s in [('帝网', di), ('因陀罗网', yin), ('帝网＋因陀罗网（合并去重）', both),
                    ('六相', liu), ('十玄门', shi)]:
        rows.append({'检索词': name, '检索结果条数': len(s),
                     '涉及经典数': len({(r[0], r[2]) for r in s}),
                     '涉及藏别数': len({r[0] for r in s})})
    dump(pd.DataFrame(rows), '表1-20')

    idx = pd.read_excel(os.path.join(SRC, '帝網_因陀羅網_各经出现次数.xlsx'))
    zang_name = idx.drop_duplicates('藏别').set_index('藏别')['藏名'].to_dict()
    zdi = pd.DataFrame({'藏别': [r[0] for r in di], '经号': [r[2] for r in di]})
    zyin = pd.DataFrame({'藏别': [r[0] for r in yin], '经号': [r[2] for r in yin]})
    zall = pd.concat([zdi, zyin])
    g = pd.DataFrame({
        '部数': zall.groupby('藏别')['经号'].nunique(),
        '帝网记录数': zdi.groupby('藏别').size(),
        '因陀罗网记录数': zyin.groupby('藏别').size(),
    }).fillna(0).astype(int)
    g['两词合计'] = g['帝网记录数'] + g['因陀罗网记录数']
    g['藏名'] = [zang_name.get(x, '') for x in g.index]
    g = g.sort_values('两词合计', ascending=False)[['藏名', '部数', '帝网记录数', '因陀罗网记录数', '两词合计']]
    dump(g.reset_index().rename(columns={'index': '藏别'}), '表1-21')

    top = idx.sort_values(['两词合计次数', '帝網次数'], ascending=False).head(15)
    dump(top[['藏别', '经号', '经名', '作译者', '帝網次数', '因陀羅網次数',
              '两词合计次数', '合并去重位置数']].rename(
        columns={'帝網次数': '帝网', '因陀羅網次数': '因陀罗网',
                 '两词合计次数': '合计', '合并去重位置数': '去重位置'}), '表1-22')

    xc = pd.read_excel(os.path.join(SRC, '六相_各经出现次数.xlsx'))
    xm = pd.read_excel(os.path.join(SRC, '十玄門_各经出现次数.xlsx'))
    dump(pd.DataFrame([
        ('检索记录总数', len(di) + len(yin), len(liu), len(shi)),
        ('其中帝网', len(di), '—', '—'),
        ('其中因陀罗网', len(yin), '—', '—'),
        ('合并去重位置数', len(both), len(liu), len(shi)),
        ('涉及经典数', len({(r[0], r[2]) for r in both}),
         len({(r[0], r[2]) for r in liu}), len({(r[0], r[2]) for r in shi})),
        ('涉及藏别数', len({r[0] for r in both}), len({r[0] for r in liu}), len({r[0] for r in shi})),
        ('单部最高记录数',
         '%d（%s）' % (idx['两词合计次数'].max(), idx.loc[idx['两词合计次数'].idxmax(), '经名']),
         '%d（%s）' % (xc['六相次数'].max(), xc.loc[xc['六相次数'].idxmax(), '经名']),
         '%d（%s）' % (xm['十玄門次数'].max(), xm.loc[xm['十玄門次数'].idxmax(), '经名'])),
    ], columns=['指标', '帝网（含因陀罗网）', '六相', '十玄门']), '表1-23')

    def cnt(s, sid):
        return len({r for r in s if r[0] == 'T' and r[2] == sid})

    dump(pd.DataFrame([
        ('八十卷本（T0279）', cnt(di, '0279'), cnt(yin, '0279'), cnt(both, '0279'),
         cnt(liu, '0279'), cnt(shi, '0279')),
        ('六十卷本（T0278）', cnt(di, '0278'), cnt(yin, '0278'), cnt(both, '0278'),
         cnt(liu, '0278'), cnt(shi, '0278')),
    ], columns=['译本', '帝网', '因陀罗网', '帝网（含因陀罗网）去重', '六相', '十玄门']), '表1-24')

    def corpus(df, pred):
        return df[df.apply(pred, axis=1)]

    lf = corpus(idx, lambda r: is_fazang(r, False))
    cg = corpus(idx, lambda r: '澄觀' in str(r['作译者']))
    lf6 = corpus(xc, lambda r: is_fazang(r, False))
    cg6 = corpus(xc, lambda r: '澄觀' in str(r['作译者']))
    lfs = corpus(xm, lambda r: is_fazang(r, False))
    cgs = corpus(xm, lambda r: '澄觀' in str(r['作译者']))

    dump(pd.DataFrame([
        ('帝网（含因陀罗网）记录数', lf['两词合计次数'].sum(), cg['两词合计次数'].sum()),
        ('合并去重位置数', lf['合并去重位置数'].sum(), cg['合并去重位置数'].sum()),
        ('六相', '%d（%d部）' % (lf6['六相次数'].sum(), lf6['经号'].nunique()),
         '%d（%d部）' % (cg6['六相次数'].sum(), cg6['经号'].nunique())),
        ('十玄门', '%d（%d部）' % (lfs['十玄門次数'].sum(), lfs['经号'].nunique()),
         '%d（%d部）' % (cgs['十玄門次数'].sum(), cgs['经号'].nunique())),
    ], columns=['术语', '法藏著作', '澄观著作']), '表1-25')

    for tag, a in [('表1-26', corpus(idx, lambda r: is_fazang(r, True)).sort_values('两词合计次数', ascending=False)),
                   ('表1-27', cg.sort_values('两词合计次数', ascending=False))]:
        dump(a[['藏别', '经号', '经名', '作译者', '帝網次数', '因陀羅網次数',
                '两词合计次数', '合并去重位置数']].rename(
            columns={'帝網次数': '帝网', '因陀羅網次数': '因陀罗网',
                     '两词合计次数': '合计', '合并去重位置数': '去重'}), tag)


def is_cg(r):
    return '澄觀' in str(r['作译者'])


if __name__ == '__main__':
    main()
