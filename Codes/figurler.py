import json
import re
import sys

import numpy as np
import pandas as pd
from matplotlib.patches import Rectangle

from figur_stili import (BOYUT, CIZGI_TIPI, ETIKET, GENISLIK, ISARET, KALINLIK, KOK, NOKTA, VERI, eksen_bicimi, figur_adlari, kalin,
                         kaydet, panel_harfi, plt, santim, sayi, tema_kur)

GECIS = (62.5, 78.5)
METIN = ETIKET['figure_text']
EKSEN = ETIKET['axes']
GRUP = ETIKET['groups']
TASARIM = ETIKET['design']
GEBELIK = (79 - 280 / 30.4375, 79)


def sayilar():
    return json.loads((KOK / 'Results' / 'sayilar.json').read_text(encoding='utf-8'))


def takvim_ekseni(ax, r, etiketli):
    ax.set_xlim(-1.5, 108.5)
    ax.set_xticks([12 * k - 0.5 for k in range(1, 9)])
    ax.set_xticklabels([])
    ax.set_xticks([12 * k + 5.5 for k in range(9)], minor=True)
    ax.tick_params(axis='x', which='minor', length=0, pad=5)
    ax.set_xticklabels([str(2016 + k) for k in range(9)] if etiketli else [], minor=True)
    ax.axvspan(*GECIS, color=r['gecis'], lw=0, zorder=0)
    ax.grid(axis='y', color=r['kilavuz'], lw=KALINLIK['kilavuz'], zorder=0.5)


def donem_bantlari(ax, s, r, tema):
    ay = {'pre': s['P0.months_pre'], 'transition': s['P0.months_transition'], 'late': s['P0.months_late'], 'y2025': s['V1.months_2025']}
    ay = {k: v['value'] for k, v in ay.items()}
    x = -0.5
    for k, zemin in (('pre', r['donem']), ('transition', r['gecis']), ('late', r['donem']), ('y2025', r['donem_2025'])):
        ax.axvspan(x, x + ay[k], color=zemin, lw=0, zorder=0)
        if x > 0:
            ax.axvline(x, color=r['cerceve'], lw=KALINLIK['kilavuz'], zorder=1)
        for i, satir in enumerate(TASARIM['periods'][k]):
            ax.annotate(satir.format(**{a: sayi(b) for a, b in ay.items()}), xy=(x + ay[k] / 2, 1), xycoords=('data', 'axes fraction'), xytext=(0, -12 - 10 * i), textcoords='offset points',
                        ha='center', va='baseline', fontsize=BOYUT['not'], color=r['murekkep'], zorder=6, **(kalin(tema) if i == 0 else {}))
        x += ay[k]
    return x


def odenek_basamaklari(ax, s, r):
    d = pd.read_csv(KOK / 'Veri' / 'wic_politika_fiyat.csv')['cvb_reference_usd']
    d = pd.concat([d, pd.Series([s['P0.benefit.january_september2025']['value']] * 9)], ignore_index=True)
    blok = (d.fillna(-1) != d.fillna(-1).shift()).cumsum()
    onceki = None
    for _, k in d[d.notna()].groupby(blok[d.notna()]):
        x0, x1, y = k.index.min() - 0.5, k.index.max() + 0.5, k.iloc[0]
        if onceki and onceki[0] == x0:
            ax.plot([x0, x0], [onceki[1], y], color=r['odenek'], lw=1.8, solid_capstyle='butt', zorder=4)
        ax.plot([x0, x1], [y, y], color=r['odenek'], lw=1.8, solid_capstyle='projecting' if onceki and onceki[0] == x0 else 'butt', zorder=4)
        ax.annotate('$' + sayi(y), xy=((x0 + x1) / 2, y), xytext=(-4 if x1 - x0 < 6 else 0, 3), textcoords='offset points', ha='center', va='bottom', fontsize=BOYUT['taban'], color=r['murekkep'], zorder=6)
        onceki = (x1, y)


def zaman_cizgisi(ax, s, r, tema):
    son = donem_bantlari(ax, s, r, tema)
    ax.set_xlim(-0.5, son)
    ax.set_ylim(0, 78)
    ax.set_xticks([12 * k - 0.5 for k in range(1, 10)])
    ax.set_xticklabels([])
    ax.set_xticks([12 * k + 5.5 for k in range(10)], minor=True)
    ax.tick_params(axis='x', which='minor', length=0, pad=5)
    ax.set_xticklabels([str(2016 + k) for k in range(10)], minor=True)
    ax.set_yticks([0, 20, 40])
    ax.set_ylabel(EKSEN['benefit'].replace('$', r'\$'))
    odenek_basamaklari(ax, s, r)
    ax.axvline(49.5, color=r['ikincil'], lw=0.9, ls=(0, (1.2, 1.6)), zorder=3)
    ax.annotate(TASARIM['level'], xy=(49.5, 33), xytext=(-5, 0), textcoords='offset points', ha='right', va='center', fontsize=BOYUT['not'], linespacing=0.95, zorder=6)
    bas, bit = GEBELIK
    ax.plot([62.8, 62.8, 64.2, 64.2], [12.6, 11, 11, 12.6], color=r['ikincil'], lw=0.7, zorder=4)
    ax.plot([63.5, 63.5, bit], [11, 6.5, 6.5], color=r['ikincil'], lw=0.7, zorder=4)
    ax.annotate(TASARIM['no_amount'], xy=(bit, 6.5), xytext=(5, 0), textcoords='offset points', ha='left', va='center', fontsize=BOYUT['not'], linespacing=0.95, zorder=6)
    ax.plot([68.5, 68.5], [35, 19.5], color=r['odenek'], lw=0.7, ls=(0, (1.2, 1.6)), zorder=3)
    ax.barh(23.5, bit - bas, left=bas, height=7, color=r['ikincil'], ec=r['murekkep'], lw=0.6, zorder=5)
    ax.annotate(TASARIM['pregnancy'], xy=(bit, 23.5), xytext=(5, 0), textcoords='offset points', ha='left', va='center', fontsize=BOYUT['not'], linespacing=0.95, zorder=6)


def parcala(satir):
    parca, vurgu = [], None
    for x in re.split(r'(</?[a-z]>)', satir):
        if re.fullmatch(r'<[a-z]>', x):
            vurgu = x[1]
        elif x.startswith('</'):
            vurgu = None
        elif x:
            parca.append((x, vurgu))
    return parca


def zengin_satir(ax, x, y, satir, tema, sigmali):
    r, cizici, x0 = tema['renk'], ax.figure.canvas.get_renderer(), x
    olcek = ax.transData.inverted()
    for metin, vurgu in parcala(satir):
        t = ax.text(x, y, metin, ha='left', va='baseline', fontsize=BOYUT['not'], color=r['murekkep'], zorder=5, **(kalin(tema) if vurgu else {}))
        k = t.get_window_extent(cizici).transformed(olcek)
        if vurgu in ('p', 'n', 'g'):
            ax.plot([x, k.x1], [y - 0.1, y - 0.1], color=r[{'p': 'participants', 'n': 'nonparticipants', 'g': 'gap'}[vurgu]], lw=1.3, solid_capstyle='butt', zorder=4.5)
        x = k.x1
    if x - x0 > sigmali:
        raise SystemExit(f'Kutuya sığmayan metin: {satir} ({x - x0:.2f} cm, yer {sigmali:.2f} cm)')


def kutu_ciz(ax, k, x, y, en, boy, tema, metin, serit=None, esas=False):
    r = tema['renk']
    ax.add_patch(Rectangle((x, y - boy / 2), en, boy, fc=r['gap_bant'] if esas else r['zemin'], ec=r['gap'] if esas else r['cerceve'], lw=1.2 if esas else KALINLIK['cerceve'], zorder=3, clip_on=False))
    if serit:
        ax.add_patch(Rectangle((x, y - boy / 2), 0.11, boy, fc=r[serit], ec='none', lw=0, zorder=4))
    sag = [0.1, 0.1]
    if k in TASARIM['tests']:
        t = ax.text(x + en - 0.14, y + 0.105, TASARIM['tests'][k], ha='right', va='baseline', fontsize=BOYUT['taban'], color=r['murekkep'], zorder=5, **kalin(tema))
        sag[0] = x + en - t.get_window_extent(ax.figure.canvas.get_renderer()).transformed(ax.transData.inverted()).x0 + 0.08
    for satir, dy, bos in zip(metin, (0.105, -0.265), sag):
        zengin_satir(ax, x + 0.24, y + dy, satir, tema, en - 0.24 - bos)


def ok_ciz(ax, noktalar, r):
    xs, ys = zip(*noktalar)
    ax.plot(xs[:-1], ys[:-1], color=r['ikincil'], lw=0.9, solid_capstyle='butt', solid_joinstyle='miter', zorder=2)
    ax.annotate('', xy=noktalar[-1], xytext=noktalar[-2], zorder=2,
                arrowprops={'arrowstyle': '-|>,head_length=0.26,head_width=0.12', 'color': r['ikincil'], 'lw': 0.9, 'shrinkA': 0, 'shrinkB': 0})


def sema(ax, s, tema, yukseklik):
    r = tema['renk']
    deger = {'births': sayi(s['P0.births']['value']), 'states': sayi(s['E1.states']['value']), 'states_month': sayi(s['E2.states']['value']), 'states_2025': sayi(s['V1.states']['value'])}
    metin = {k: [x.format(**deger) for x in v] for k, v in TASARIM['boxes'].items()}
    sutun = {'data': (0.0, 5.15), 'comparison': (5.85, 5.32), 'analysis': (11.87, 6.13)}
    boy, ara = 0.9, 0.16
    ust = yukseklik - 0.6
    satir = [ust - boy / 2 - k * (boy + ara) for k in range(7)]
    orta = {'standardized': np.mean(satir[:4]), 'groups': satir[4], 'within': np.mean(satir[5:])}
    for k, (x, en) in sutun.items():
        baslik, alt = TASARIM['columns'][k]
        t = ax.text(x, yukseklik - 0.36, baslik, ha='left', va='baseline', fontsize=BOYUT['taban'] + 0.5, zorder=5, **kalin(tema))
        if alt:
            x1 = t.get_window_extent(ax.figure.canvas.get_renderer()).transformed(ax.transData.inverted()).x1
            ax.text(x + en, yukseklik - 0.36, alt, ha='right', va='baseline', fontsize=BOYUT['not'], color=r['ikincil'], zorder=5)
        ax.plot([x, x + en], [yukseklik - 0.46] * 2, color=r['cerceve'], lw=KALINLIK['cerceve'], zorder=2)
    x, en = sutun['analysis']
    ax.text(x + en, yukseklik - 0.36, TASARIM['hypothesis'], ha='right', va='baseline', fontsize=BOYUT['not'], color=r['ikincil'], zorder=5)
    yer = {k: (sutun['analysis'], y) for k, y in zip(('primary', 'subgroups', 'steps', 'other', 'outside', 'states', 'y2025'), satir)}
    yer.update({k: (sutun['comparison'], y) for k, y in orta.items()})
    yer.update(natality=(sutun['data'], orta['standardized']), wonder=(sutun['data'], orta['within']))
    serit = {'standardized': 'gap', 'within': 'gap', 'outside': 'nonparticipants', **{k: 'gap' for k in ('primary', 'subgroups', 'steps', 'other', 'states', 'y2025')}}
    for k, ((x, en), y) in yer.items():
        kutu_ciz(ax, k, x, y, en, boy, tema, metin[k], serit.get(k), k == 'primary')
    sag = lambda k: yer[k][0][0] + yer[k][0][1]
    for a, b in (('natality', 'standardized'), ('wonder', 'within'), ('groups', 'outside')):
        ok_ciz(ax, [(sag(a), yer[a][1]), (yer[b][0][0], yer[b][1])], r)
    ortasi = np.mean([yer['groups'][0][0], sag('groups')])
    ok_ciz(ax, [(ortasi, yer['groups'][1] + boy / 2), (ortasi, yer['standardized'][1] - boy / 2)], r)
    ok_ciz(ax, [(ortasi, yer['groups'][1] - boy / 2), (ortasi, yer['within'][1] + boy / 2)], r)
    for a, hedef in (('standardized', ('primary', 'subgroups', 'steps', 'other')), ('within', ('states', 'y2025'))):
        for b in hedef:
            dirsek = (sag(a) + yer[b][0][0]) / 2 - 0.08
            ok_ciz(ax, [(sag(a), yer[a][1]), (dirsek, yer[a][1]), (dirsek, yer[b][1]), (yer[b][0][0], yer[b][1])], r)


def figur_tasarim(tema):
    r, s = tema['renk'], sayilar()
    ust, serit, alt = 5.0, 0.55, 7.9
    boy = serit + ust + 0.62 + serit + alt + 0.1
    fig = plt.figure(figsize=(santim(GENISLIK['tam']), santim(boy)), dpi=NOKTA)
    a = fig.add_axes([0.085, 1 - (serit + ust) / boy, 0.903, ust / boy])
    zaman_cizgisi(a, s, r, tema)
    en = 18.0
    b = fig.add_axes([0.2 / GENISLIK['tam'], 0.1 / boy, en / GENISLIK['tam'], alt / boy])
    b.set_xlim(0, en)
    b.set_ylim(0, alt)
    b.set_axis_off()
    sema(b, s, tema, alt)
    panel_harfi(a, 'a', tema)
    panel_harfi(b, 'b', tema)
    return fig


def figur_oranlar(tema):
    r = tema['renk']
    d = pd.read_csv(VERI / 'fig1.csv')
    B = sayilar()['P0.B']['value']
    fig, (a, b, c) = plt.subplots(3, 1, figsize=(santim(GENISLIK['tam']), santim(16.2)), sharex=False,
                                  gridspec_kw={'height_ratios': [3.1, 3.3, 1.25], 'hspace': 0.2, 'left': 0.085, 'right': 0.988, 'top': 0.968, 'bottom': 0.045})

    takvim_ekseni(a, r, False)
    for g in ('nonparticipants', 'participants'):
        a.plot(d.t, d[g], color=r[g], lw=KALINLIK['seri'], marker=ISARET[g], ms=3.1 if ISARET[g] == 'o' else 2.8, mew=0, label=GRUP[g], zorder=3)
    a.set_ylim(50, 106)
    a.set_yticks(range(50, 101, 10))
    a.set_ylabel(EKSEN['rate'])
    tutamac, ad = a.get_legend_handles_labels()
    a.legend(tutamac[::-1], ad[::-1], loc='upper left', borderaxespad=0.7)
    a.text(np.mean(GECIS), 104.2, METIN['transition'], ha='center', va='top', fontsize=BOYUT['not'], color=r['ikincil'])

    takvim_ekseni(b, r, False)
    b.axhline(0, color=r['sifir'], lw=KALINLIK['sifir'], zorder=2)
    gec, on = d[d.period == 'late'], d[d.period == 'pre']
    ara = d[d.t >= 62]
    b.fill_between(ara.t, ara.ext_sa_lo, ara.ext_sa_hi, color=r['gap_bant'], lw=0, zorder=1)
    b.plot(ara.t, ara.extension_sa, color=r['gap_acik'], lw=KALINLIK['uzanti'], ls=CIZGI_TIPI['uzanti'], label=METIN['extension'], zorder=3)
    b.plot(d.t, d.gap, ls='none', marker=ISARET['gap'], ms=3.0, mew=0, color=r['gap'], alpha=0.62, label=GRUP['gap_short'], zorder=4)
    for parca, ad in ((on[on.t < 50], METIN['fit']), (on[on.t >= 50], None), (gec, None)):
        b.plot(parca.t, parca.fitted_sa, color=r['gap'], lw=KALINLIK['uyum'], label=ad, zorder=5)
    orta = d[d.t == 93].iloc[0]
    b.annotate('', xy=(93, orta.fitted_sa), xytext=(93, orta.extension_sa), zorder=6,
               arrowprops={'arrowstyle': '-|>,head_length=0.28,head_width=0.13', 'color': r['murekkep'], 'lw': 0.9, 'shrinkA': 0, 'shrinkB': 0})
    b.annotate(sayi(B, 1), xy=(93, (orta.fitted_sa + orta.extension_sa) / 2), xytext=(4, 7), textcoords='offset points', ha='left', va='center',
               **kalin(tema), fontsize=BOYUT['taban'] + 0.5, color=r['murekkep'], zorder=7)
    b.set_ylim(-12.2, 1.4)
    b.set_yticks(range(-12, 1, 2))
    eksen_bicimi(b.yaxis)
    b.set_ylabel(EKSEN['gap'])
    tutamac, ad = b.get_legend_handles_labels()
    sira = [ad.index(x) for x in (GRUP['gap_short'], METIN['fit'], METIN['extension'])]
    b.legend([tutamac[i] for i in sira], [ad[i] for i in sira], loc='lower left', borderaxespad=0.7)

    takvim_ekseni(c, r, True)
    bloklar = d.assign(blok=(d.benefit.fillna(-1) != d.benefit.fillna(-1).shift()).cumsum()).dropna(subset=['benefit']).groupby('blok')
    for _, k in bloklar:
        x0, x1, y = k.t.min() - 0.5, k.t.max() + 0.5, k.benefit.iloc[0]
        c.fill_between([x0, x1], 0, y, color=r['odenek'], alpha=0.16, lw=0, zorder=1)
        c.plot([x0, x1], [y, y], color=r['odenek'], lw=1.6, solid_capstyle='butt', zorder=3)
        c.annotate('$' + sayi(y), xy=((x0 + x1) / 2, y), xytext=(0, 2.5), textcoords='offset points', ha='center', va='bottom', fontsize=BOYUT['not'], color=r['murekkep'])
    c.set_ylim(0, 64)
    c.set_yticks([0, 20, 40, 60])
    c.set_ylabel(EKSEN['benefit'].replace('$', r'\$'))
    fig.align_ylabels([a, b, c])
    for ax, h in ((a, 'a'), (b, 'b'), (c, 'c')):
        panel_harfi(ax, h, tema)
    return fig


def eyalet_listesi(ax, e, theta, en_buyuk, r):
    y = np.arange(len(e))
    ax.grid(axis='x', color=r['kilavuz'], lw=KALINLIK['kilavuz'], zorder=0.5)
    ax.axvline(0, color=r['sifir'], lw=KALINLIK['sifir'], zorder=2)
    ax.axvline(theta, color=r['gap_acik'], lw=KALINLIK['uzanti'], ls=CIZGI_TIPI['uzanti'], zorder=2)
    ax.hlines(y, 0, e.degisim, color=r['gap_acik'], lw=0.8, zorder=2.5)
    ax.scatter(e.degisim, y, s=alan(e.dogum, en_buyuk), color=r['gap'], alpha=0.85, lw=0.6, edgecolor=r['zemin'], zorder=3)
    ax.set_yticks(y, e.eyalet, fontsize=BOYUT['eyalet'])
    ax.tick_params(axis='y', length=0)
    ax.set_xlim(-18, 10)
    ax.set_xticks(range(-15, 11, 5))
    eksen_bicimi(ax.xaxis)


def alan(dogum, en_buyuk):
    return 6 + 150 * dogum / en_buyuk


def figur_eyaletler(tema):
    r = tema['renk']
    olay = pd.read_csv(VERI / 'fig2a.csv').sort_values('yil')
    e = pd.read_csv(VERI / 'fig2b.csv').sort_values('degisim').reset_index(drop=True)
    theta = sayilar()['E1.theta']['value']
    yari = (len(e) + 1) // 2
    ust, alt = 5.4, 0.37 * yari + 0.3
    boy = 0.6 + ust + 1.35 + alt + 1.35
    fig = plt.figure(figsize=(santim(GENISLIK['tam']), santim(boy)))
    a = fig.add_axes([0.085, 1 - (0.6 + ust) / boy, 0.903, ust / boy])
    sol = fig.add_axes([0.165, 1.35 / boy, 0.325, alt / boy])
    sag = fig.add_axes([0.663, 1.35 / boy, 0.325, alt / boy])
    a.axhline(0, color=r['sifir'], lw=KALINLIK['sifir'], zorder=2)
    a.axvspan(2020.5, 2022.5, color=r['gecis'], lw=0, zorder=0)
    a.grid(axis='y', color=r['kilavuz'], lw=KALINLIK['kilavuz'], zorder=0.5)
    ana, yeni = olay[olay.yil <= 2024], olay[olay.yil == 2025]
    a.plot(ana.yil, ana.b, color=r['gap'], lw=KALINLIK['seri'], zorder=3)
    for p, dolgu in ((ana, r['gap']), (yeni, r['zemin'])):
        a.vlines(p.yil, p.alt, p.ust, color=r['gap'], lw=KALINLIK['aralik'], zorder=3)
        a.plot(p.yil, p.b, ls='none', marker=ISARET['gap'], ms=5.2, mfc=dolgu, mec=r['gap'], mew=1.2, zorder=4)
    yillar = list(range(2016, int(olay.yil.max()) + 1))
    a.set_xlim(yillar[0] - 0.5, yillar[-1] + 0.5)
    a.set_xticks(yillar, [str(y) for y in yillar])
    eksen_bicimi(a.yaxis)
    a.set_ylabel(EKSEN['change_2019'])

    for ax, parca in ((sol, e.iloc[:yari]), (sag, e.iloc[yari:])):
        eyalet_listesi(ax, parca, theta, e.dogum.max(), r)
        ax.set_ylim(yari - 0.3, -0.9)
    ortak = (sol.get_position().x0 + sag.get_position().x1) / 2
    fig.text(ortak, 0.22 / boy, EKSEN['state_change'], ha='center', va='bottom', fontsize=BOYUT['eksen'])
    sol.text(5.0, yari - 6.9, METIN['births_key'], ha='center', va='center', fontsize=BOYUT['eyalet'], color=r['ikincil'])
    for k, dogum in enumerate((100000, 500000, 1500000)):
        yy = yari - 5.2 + 1.45 * k
        sol.scatter([2.7], [yy], s=alan(dogum, e.dogum.max()), color=r['gap'], alpha=0.85, lw=0.6, edgecolor=r['zemin'], zorder=3)
        sol.text(9.3, yy, sayi(dogum), ha='right', va='center', fontsize=BOYUT['eyalet'], color=r['ikincil'])
    for ax, h in ((a, 'a'), (sol, 'b')):
        panel_harfi(ax, h, tema)
    return fig


def figur_duyarlilik(tema):
    r = tema['renk']
    d = pd.read_csv(VERI / 'duyarlilik.csv')
    d = d[d.olcek == 'per1000'].set_index('kod')
    satir, y = [], 0.0
    for g, baslik in ETIKET['sensitivity_groups'].items():
        kodlar = [k for k in ETIKET['sensitivity'] if ETIKET['sensitivity_group_of'].get(k, k.split('.')[0]) == g and k in d.index]
        if not kodlar:
            continue
        if g != 'R0':
            y -= 0.45
            satir.append((y, None, baslik))
            y -= 1
        for k in kodlar:
            satir.append((y, k, ETIKET['sensitivity'][k]))
            y -= 1
    esas = d.loc['R0.primary']
    boy = 0.47 * (1.1 - y) + 1.45
    fig, ax = plt.subplots(figsize=(santim(GENISLIK['tam']), santim(boy)), gridspec_kw={'left': 0.332, 'right': 0.79, 'top': 1 - 0.17 / boy, 'bottom': 1.28 / boy})
    ax.axvspan(esas.alt, esas.ust, color=r['gap_bant'], lw=0, zorder=0)
    ax.axvline(0, color=r['sifir'], lw=KALINLIK['sifir'], zorder=2)
    ax.axvline(esas.B, color=r['gap_acik'], lw=KALINLIK['uzanti'], ls=CIZGI_TIPI['uzanti'], zorder=1.5)
    for yy, k, ad in satir:
        if k is None:
            ax.annotate(ad, xy=(0, yy), xycoords=('axes fraction', 'data'), xytext=(-168, 0), textcoords='offset points', ha='left', va='center',
                        **kalin(tema), fontsize=BOYUT['taban'])
            continue
        s = d.loc[k]
        ax.hlines(yy, s.alt, s.ust, color=r['gap'], lw=KALINLIK['aralik'] + 0.2, zorder=3)
        ax.plot(s.B, yy, marker='D' if k == 'R0.primary' else ISARET['gap'], ms=5.4 if k == 'R0.primary' else 4.6, mfc=r['gap'], mec=r['zemin'], mew=0.5, zorder=4)
        ax.annotate(ad, xy=(0, yy), xycoords=('axes fraction', 'data'), xytext=(-168 if k == 'R0.primary' else -160, 0), textcoords='offset points', ha='left', va='center',
                    fontsize=BOYUT['taban'], **(kalin(tema) if k == 'R0.primary' else {}))
        ax.annotate(f'{sayi(s.B, 2)} ({aralik(s.alt, s.ust, 2)})', xy=(1, yy), xycoords=('axes fraction', 'data'), xytext=(8, 0), textcoords='offset points',
                    ha='left', va='center', fontsize=BOYUT['not'])
    ax.set_ylim(y + 0.3, 0.8)
    ax.set_yticks([])
    ax.set_xlim(-12.4, 5.4)
    ax.set_xticks(range(-12, 6, 2))
    ax.grid(axis='x', color=r['kilavuz'], lw=KALINLIK['kilavuz'], zorder=0.5)
    eksen_bicimi(ax.xaxis)
    ax.set_xlabel(EKSEN['deviation'])
    return fig


def aralik(alt, ust, basamak):
    ayirici = ' to ' if alt < 0 or ust < 0 else '\u2013'
    return sayi(alt, basamak) + ayirici + sayi(ust, basamak)


def figur_tani(tema):
    r = tema['renk']
    d = pd.read_csv(VERI / 'fig1.csv')
    k = pd.read_csv(VERI / 'acf.csv')
    k = k[k.gecikme <= 24]
    fig, (a, b) = plt.subplots(1, 2, figsize=(santim(GENISLIK['tam']), santim(6.6)),
                               gridspec_kw={'width_ratios': [1.55, 1], 'wspace': 0.22, 'left': 0.075, 'right': 0.988, 'top': 0.92, 'bottom': 0.18})
    takvim_ekseni(a, r, True)
    a.axhline(0, color=r['sifir'], lw=KALINLIK['sifir'], zorder=2)
    a.vlines(d.t, 0, d.gap - d.fitted, color=r['gap_acik'], lw=0.9, zorder=3)
    a.plot(d.t, d.gap - d.fitted, ls='none', marker=ISARET['gap'], ms=3.2, mew=0, color=r['gap'], zorder=4)
    a.set_ylim(-5, 5)
    a.text(np.mean(GECIS), 4.7, METIN['transition'], ha='center', va='top', fontsize=BOYUT['not'], color=r['ikincil'])
    eksen_bicimi(a.yaxis)
    a.set_ylabel(EKSEN['residual'])
    b.axhspan(-k.sinir.iloc[0], k.sinir.iloc[0], color=r['gap_bant'], lw=0, zorder=0)
    b.axhline(0, color=r['sifir'], lw=KALINLIK['sifir'], zorder=2)
    b.vlines(k.gecikme, 0, k.acf, color=r['gap'], lw=1.5, zorder=3)
    b.plot(k.gecikme, k.acf, ls='none', marker=ISARET['gap'], ms=4, mew=0, color=r['gap'], zorder=4)
    b.set_xlim(0, k.gecikme.max() + 1)
    b.set_xticks(range(0, int(k.gecikme.max()) + 1, 6))
    b.set_ylim(-0.5, 0.5)
    b.set_yticks([-0.4, -0.2, 0, 0.2, 0.4])
    eksen_bicimi(b.yaxis, 1)
    b.set_xlabel(EKSEN['lag'])
    b.set_ylabel(EKSEN['acf'])
    for ax, h in ((a, 'a'), (b, 'b')):
        panel_harfi(ax, h, tema)
    return fig


def figur_ayristirma(tema):
    r = tema['renk']
    d = pd.read_csv(VERI / 'decomposition.csv')
    fig, eksenler = plt.subplots(3, 3, figsize=(santim(GENISLIK['tam']), santim(12.4)), sharex=True,
                                 gridspec_kw={'height_ratios': [2.5, 1, 1], 'hspace': 0.1, 'wspace': 0.2, 'left': 0.085, 'right': 0.988, 'top': 0.955, 'bottom': 0.055})
    for j, (g, h) in enumerate((('participants', 'a'), ('nonparticipants', 'b'), ('gap', 'c'))):
        x = d[d.series == g]
        ust, orta, alt = eksenler[:, j]
        for ax in (ust, orta, alt):
            ax.set_xlim(-1.5, 108.5)
            ax.set_xticks([12 * k - 0.5 for k in range(1, 9)])
            ax.set_xticklabels([])
            ax.set_xticks([12 * k + 5.5 for k in range(0, 9, 2)], minor=True)
            ax.tick_params(axis='x', which='minor', length=0, pad=5)
            ax.axvspan(*GECIS, color=r['gecis'], lw=0, zorder=0)
            ax.grid(axis='y', color=r['kilavuz'], lw=KALINLIK['kilavuz'], zorder=0.5)
        alt.set_xticklabels([str(2016 + k) for k in range(0, 9, 2)], minor=True)
        ust.plot(x.t, x.observed, ls='none', marker=ISARET[g], ms=2.5, mew=0, color=r[g], alpha=0.55, label=METIN['observed'], zorder=3)
        ust.plot(x.t, x.trend, color=r[g], lw=KALINLIK['uyum'], label=METIN['trend'], zorder=4)
        ust.legend(loc='upper left', borderaxespad=0.6)
        if g == 'gap':
            ust.set_ylim(-13, 7)
            ust.set_yticks(range(-12, 7, 3))
            ust.axhline(0, color=r['sifir'], lw=KALINLIK['sifir'], zorder=2)
            ust.legend(loc='lower left', borderaxespad=0.6)
        else:
            ust.set_ylim(50, 106)
            ust.set_yticks(range(50, 101, 10))
        orta.plot(x.t, x.seasonal, color=r[g], lw=KALINLIK['seri'], zorder=3)
        alt.vlines(x.t, 0, x.remainder, color=r[g], lw=0.9, zorder=3)
        for ax in (orta, alt):
            ax.axhline(0, color=r['sifir'], lw=0.6, zorder=2)
            ax.set_ylim(-8, 8)
            ax.set_yticks([-5, 0, 5])
        for ax in (ust, orta, alt):
            eksen_bicimi(ax.yaxis)
        panel_harfi(ust, h, tema)
        ust.annotate(GRUP['gap_short'] if g == 'gap' else GRUP[g], xy=(0, 1), xycoords='axes fraction', xytext=(17, 4.6), textcoords='offset points', ha='left', va='bottom', fontsize=BOYUT['taban'])
    for ax, k in zip(eksenler[:, 0], ('observed', 'seasonal', 'remainder')):
        ax.set_ylabel(EKSEN[k])
    fig.align_ylabels(eksenler[:, 0])
    return fig


CIZIM = {'design': figur_tasarim, 'decomposition': figur_ayristirma, 'rates': figur_oranlar, 'states': figur_eyaletler, 'sensitivity': figur_duyarlilik, 'diagnostics': figur_tani}
FIGURLER = {ad: (anahtar, CIZIM[anahtar]) for anahtar, ad in figur_adlari().items()}


def main(istenen):
    tema = tema_kur()
    for ad, (anahtar, ciz) in FIGURLER.items():
        if istenen and ad not in istenen:
            continue
        if anahtar in ('design', 'states') and not (VERI / 'fig2b.csv').exists():
            print(f'{ad} atlandı: eyalet verisi yok')
            continue
        yol, piksel, fontlar = kaydet(ciz(tema), ad)
        if not fontlar or not all('HankenGrotesk' in f for f in fontlar):
            raise SystemExit(f'{ad}: PDF fontları beklenenden farklı: {fontlar}')
        print(f'{ad}: {piksel[0]} × {piksel[1]} piksel, font {fontlar}')


if __name__ == '__main__':
    main(sys.argv[1:])
