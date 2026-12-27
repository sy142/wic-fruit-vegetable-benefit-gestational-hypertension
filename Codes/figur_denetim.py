import csv
import re
import sys
from itertools import combinations
from pathlib import Path

import numpy as np
from colorspacious import cspace_convert, deltaE
from PIL import Image

from figur_stili import CIKTI, KOK, NOKTA, TEMA, figur_adlari

GORUS = {'normal': None, 'deuteranopi': 'deuteranomaly', 'protanopi': 'protanomaly', 'tritanopi': 'tritanomaly'}
CIFTLER = list(combinations(('participants', 'nonparticipants', 'gap'), 2))


def rgb(h):
    return np.array([int(h[i:i + 2], 16) / 255 for i in (1, 3, 5)])


def gor(x, tur):
    if tur is None:
        return x
    return np.clip(cspace_convert(x, {'name': 'sRGB1+CVD', 'cvd_type': tur, 'severity': 100}, 'sRGB1'), 0, 1)


def acik(x):
    return cspace_convert(x, 'sRGB1', 'CIELab')[..., 0]


def renkler(yaz):
    for a, b in CIFTLER:
        x, y = rgb(TEMA['renk'][a]), rgb(TEMA['renk'][b])
        for ad, tur in GORUS.items():
            fark = float(deltaE(gor(x, tur), gor(y, tur), input_space='sRGB1'))
            yaz(f'{a} / {b}', f'renk farkı, {ad}', round(fark, 1), fark >= 15)
        fark = abs(float(acik(x) - acik(y)))
        yaz(f'{a} / {b}', 'gri tonlama açıklık farkı (L*)', round(fark, 1), None if 'gap' in (a, b) else fark >= 15)


def dosyalar(yaz):
    for png in sorted(CIKTI.glob('Figure_*.png')):
        with Image.open(png) as im:
            nokta = round(im.info['dpi'][0])
            yaz(png.name, 'çözünürlük', nokta, nokta == NOKTA)
            yaz(png.name, 'renk kipi', im.mode, im.mode == 'RGB')
            yaz(png.name, 'üst veri', ', '.join(k for k in im.info if k != 'dpi') or 'yok', not [k for k in im.info if k != 'dpi'])
            dizi = np.asarray(im.convert('L'))
        kenar = min(dizi[:6].min(), dizi[-6:].min(), dizi[:, :6].min(), dizi[:, -6:].min())
        yaz(png.name, 'kenarda kesilen öğe', 'yok' if kenar > 250 else 'var', kenar > 250)
        with Image.open(png.with_suffix('.tiff')) as im:
            etiket = [str(im.tag_v2.get(k, '')) for k in (270, 305, 315)]
            yaz(png.with_suffix('.tiff').name, 'çözünürlük ve üst veri', round(float(im.info['dpi'][0])), round(float(im.info['dpi'][0])) == NOKTA and not any(etiket))
        b = png.with_suffix('.pdf').read_bytes()
        fontlar = {f.decode().split('+')[-1] for f in re.findall(rb'/BaseFont /([A-Za-z0-9+\-]+)', b)}
        yaz(png.with_suffix('.pdf').name, 'gömülü font', ' '.join(sorted(fontlar)), bool(fontlar) and all(f.startswith(TEMA['font'].replace(' ', '')) for f in fontlar) and b'/FontFile2' in b)
        yaz(png.with_suffix('.pdf').name, 'üretici izi', 'yok', not re.search(rb'(?i)matplotlib|/Producer|/Creator|/CreationDate', b))


def benzetim(ad):
    with Image.open(CIKTI / f'{ad}.png') as im:
        x = np.asarray(im.resize((im.width // 4, im.height // 4), Image.LANCZOS)) / 255
    parca = [gor(x, t) for t in ('deuteranomaly', 'protanomaly', 'tritanomaly')]
    gri = np.repeat((acik(x) / 100)[..., None], 3, axis=2)
    izgara = np.vstack([np.hstack(parca[:2]), np.hstack([parca[2], gri])])
    hedef = KOK / 'Results' / 'denetim' / f'figur_renk_benzetimi_{ad}.png'
    Image.fromarray((np.clip(izgara, 0, 1) * 255).astype('uint8')).save(hedef)
    return hedef


def main():
    satirlar = []
    yaz = lambda oge, olcu, deger, tamam: satirlar.append([oge, olcu, deger, {True: 'tamam', False: 'SORUN', None: 'ölçüt uygulanmıyor, renk tek başına anlam taşımıyor'}[tamam if tamam is None else bool(tamam)]])
    renkler(yaz)
    dosyalar(yaz)
    with open(KOK / 'Results' / 'denetim' / 'figur_denetim.csv', 'w', encoding='utf-8', newline='') as f:
        csv.writer(f).writerows([['oge', 'olcu', 'deger', 'durum']] + satirlar)
    sorun = [s for s in satirlar if s[3] == 'SORUN']
    print(f'{len(satirlar)} denetim, {len(sorun)} sorun')
    for s in satirlar if '--hepsi' in sys.argv else sorun:
        print(' | '.join(map(str, s)))
    for anahtar in ('design', 'rates'):
        print(benzetim(figur_adlari()[anahtar]).relative_to(KOK))


if __name__ == '__main__':
    main()
