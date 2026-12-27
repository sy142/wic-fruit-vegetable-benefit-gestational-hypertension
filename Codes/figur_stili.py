import json
import re
import warnings
from pathlib import Path

import matplotlib

matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib import font_manager
from matplotlib.ticker import FuncFormatter
from PIL import Image

KOK = Path(__file__).resolve().parents[1]
VERI = KOK / 'R_Data ve Python Data' / 'figur_verileri'
CIKTI = KOK / 'Figures'
ETIKET = json.loads((KOK / 'Codes' / 'etiketler.json').read_text(encoding='utf-8'))

GENISLIK = {'tam': 18.4, 'metin': 13.8}
NOKTA = 600
EKSI = '\u2212'
CIZGI = '\u2013'

TEMA = {
    'font': 'Hanken Grotesk',
    'font_klasoru': KOK / 'Codes' / 'fonts',
    'renk': {
        'participants': '#9E1B64',
        'nonparticipants': '#3A97D3',
        'gap': '#96690A',
        'gap_acik': '#C9A45C',
        'gap_bant': '#F3EAD6',
        'murekkep': '#22252B',
        'ikincil': '#5A5F69',
        'cerceve': '#3A3E46',
        'kilavuz': '#E3E5E9',
        'gecis': '#ECEDF0',
        'donem': '#FBF7EE',
        'donem_2025': '#FFFFFF',
        'sifir': '#22252B',
        'odenek': '#3F444D',
        'zemin': '#FFFFFF',
    },
}

BOYUT = {'taban': 8.0, 'eksen': 8.0, 'isaret': 7.5, 'lejant': 7.5, 'not': 7.5, 'eyalet': 7.0, 'panel': 9.5}
KALINLIK = {'cerceve': 0.7, 'kilavuz': 0.5, 'seri': 0.9, 'uyum': 1.7, 'uzanti': 1.4, 'sifir': 0.8, 'aralik': 1.1}
ISARET = {'participants': 'o', 'nonparticipants': 's', 'gap': 'o'}
CIZGI_TIPI = {'participants': '-', 'nonparticipants': '-', 'uzanti': (0, (4.2, 2.2))}


def figur_adlari():
    metin = (KOK / 'Codes' / 'R' / '85_altyazilar.R').read_text(encoding='utf-8')
    adlar = {}
    for liste, kok in (('ANA_SEKIL', 'Figure_'), ('EK_SEKIL', 'Figure_S')):
        ogeler = re.search(liste + r' <- c\(([^)]*)\)', metin).group(1)
        adlar |= {anahtar: f'{kok}{i}' for i, anahtar in enumerate(re.findall(r'"(\w+)"', ogeler), 1)}
    return adlar


def tema_kur(tema=None):
    tema = tema or TEMA
    for yol in sorted(Path(tema['font_klasoru']).glob('*.ttf')):
        font_manager.fontManager.addfont(str(yol))
    for ad, agirlik in ((tema['font'], 400), (tema['font'] + ' SemiBold', 600)):
        font_manager.findfont(font_manager.FontProperties(family=ad, weight=agirlik), fallback_to_default=False)
    r = tema['renk']
    warnings.filterwarnings('error', message='.*[Gg]lyph.*')
    warnings.filterwarnings('error', message='.*findfont.*')
    plt.rcParams.update({
        'font.family': [tema['font']], 'font.size': BOYUT['taban'], 'text.color': r['murekkep'],
        'mathtext.fontset': 'custom', 'mathtext.rm': tema['font'],
        'axes.unicode_minus': True, 'axes.edgecolor': r['cerceve'], 'axes.labelcolor': r['murekkep'],
        'axes.linewidth': KALINLIK['cerceve'], 'axes.labelsize': BOYUT['eksen'], 'axes.facecolor': r['zemin'],
        'axes.spines.top': True, 'axes.spines.right': True, 'axes.axisbelow': True,
        'xtick.labelsize': BOYUT['isaret'], 'ytick.labelsize': BOYUT['isaret'],
        'xtick.color': r['cerceve'], 'ytick.color': r['cerceve'], 'xtick.labelcolor': r['murekkep'], 'ytick.labelcolor': r['murekkep'],
        'xtick.major.width': 0.6, 'ytick.major.width': 0.6, 'xtick.major.size': 3.0, 'ytick.major.size': 3.0,
        'legend.fontsize': BOYUT['lejant'], 'legend.frameon': False, 'legend.handlelength': 2.2, 'legend.borderaxespad': 0.5,
        'legend.labelspacing': 0.35, 'legend.handletextpad': 0.6,
        'figure.facecolor': r['zemin'], 'savefig.facecolor': r['zemin'],
        'pdf.fonttype': 42, 'ps.fonttype': 42, 'svg.fonttype': 'none', 'lines.solid_capstyle': 'round',
    })
    return tema


def kalin(tema):
    return {'fontfamily': tema['font'] + ' SemiBold', 'fontweight': 600}


def sayi(x, basamak=0):
    m = f'{abs(x):.{basamak}f}'
    tam, _, ondalik = m.partition('.')
    if len(tam) >= 5:
        tam = f'{int(tam):,}'
    m = tam + ('.' + ondalik if ondalik else '')
    return (EKSI if x < 0 and float(m.replace(',', '')) != 0 else '') + m


def eksen_bicimi(eksen, basamak=0):
    eksen.set_major_formatter(FuncFormatter(lambda v, _: sayi(v, basamak)))


def panel_harfi(ax, harf, tema):
    ax.annotate(f'({harf})', xy=(0, 1), xycoords='axes fraction', xytext=(0, 4), textcoords='offset points',
                ha='left', va='bottom', **kalin(tema), fontsize=BOYUT['panel'], color=tema['renk']['murekkep'])


def santim(x):
    return x / 2.54


def kaydet(fig, ad, klasor=None):
    klasor = Path(klasor or CIKTI)
    klasor.mkdir(parents=True, exist_ok=True)
    png, tif, pdf = (klasor / f'{ad}.{u}' for u in ('png', 'tiff', 'pdf'))
    fig.savefig(png, dpi=NOKTA, metadata={'Software': None})
    fig.savefig(pdf, metadata={'Creator': None, 'Producer': None, 'CreationDate': None})
    plt.close(fig)
    with Image.open(png) as im:
        rgb = im.convert('RGB')
    rgb.save(png, dpi=(NOKTA, NOKTA), optimize=True)
    rgb.save(tif, dpi=(NOKTA, NOKTA), compression='tiff_lzw')
    fontlar = set(re.findall(rb'/BaseFont /([A-Za-z0-9+\-]+)', pdf.read_bytes()))
    return png, rgb.size, sorted(f.decode() for f in fontlar)
