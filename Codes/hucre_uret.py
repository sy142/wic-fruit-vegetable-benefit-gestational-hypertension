import json
import struct
import sys
import time
import zipfile
import zlib
from concurrent.futures import ProcessPoolExecutor
from importlib.metadata import version
from pathlib import Path

import inflate64
import numpy as np
import pandas as pd

KOK = Path(__file__).resolve().parents[1]
CIKTI = KOK / "R_Data ve Python Data" / "turetilmis"
YILLAR = list(range(2016, 2025))
ALANLAR = {
    "yil1": 9, "yil2": 10, "yil3": 11, "yil4": 12, "ay1": 13, "ay2": 14,
    "yas": 79, "yerlesim": 104, "koken_b": 116, "koken": 117, "egitim": 124, "egitim_b": 126,
    "sira": 179, "bakim1": 224, "bakim2": 225, "bakim_b": 226, "wic": 251, "wic_b": 252,
    "boy_b": 282, "bki": 287, "kilo_b": 295, "gd": 314, "kht": 315, "ght": 316,
    "gd_b": 320, "kht_b": 321, "ght_b": 322, "odeme": 435, "ortak": 436, "odeme_b": 437, "ortak_b": 438,
    "cogul": 454, "cinsiyet": 475,
}
ADLAR = list(ALANLAR)
KONUM = np.array([ALANLAR[a] for a in ADLAR]) - 1
OLCUM = ["n", "gh", "pht", "gd", "male", "ht_n", "at_risk", "gh_noph"]
MARJIN = {
    "age": 3, "order": 3, "bmi": 4, "race": 8, "education": 4, "care": 5, "chronic": 3, "ght": 3, "diabetes": 3,
}
AKIS = ["n", "resident", "med_resident", "med_unknown", "rsingle", "medicaid", "pay_na", "wic_y", "wic_n", "wic_na", "gh_na_knownwic", "known", "full", "full_gh"]


def acilmis(f, z):
    f.seek(z.header_offset)
    baslik = f.read(30)
    if baslik[:4] != b"PK\x03\x04":
        raise IOError("zip başlığı")
    f.seek(sum(struct.unpack_from("<HH", baslik, 26)), 1)
    if z.compress_type == 9:
        ac = inflate64.Inflater().inflate
    elif z.compress_type == 8:
        ac = zlib.decompressobj(-15).decompress
    else:
        raise IOError("sıkıştırma türü")
    kalan, crc, boyut = z.compress_size, 0, 0
    while kalan:
        tampon = f.read(min(kalan, 512 * 1024))
        if not tampon:
            raise IOError("eksik okuma")
        kalan -= len(tampon)
        ham = ac(tampon)
        crc = zlib.crc32(ham, crc)
        boyut += len(ham)
        yield ham
    if boyut != z.file_size or crc != z.CRC:
        raise IOError("boyut ya da CRC tutmadı")


def kayitlar(yol):
    with zipfile.ZipFile(yol) as zf:
        (z,) = zf.infolist()
    artan, adim, yigin = b"", None, []
    with yol.open("rb") as f:
        for ham in acilmis(f, z):
            veri = artan + ham
            if adim is None:
                adim = veri.find(b"\n") + 1
                if not 1330 <= adim <= 1400:
                    raise IOError("satır uzunluğu")
            k = len(veri) // adim
            artan = veri[k * adim:]
            if not k:
                continue
            dizi = np.frombuffer(veri, dtype=np.uint8, count=k * adim).reshape(k, adim)
            if not np.all(dizi[:, -1] == 10):
                raise IOError("satır sonu")
            yigin.append(dizi[:, KONUM].T.copy())
            if len(yigin) >= 14:
                yield np.concatenate(yigin, axis=1)
                yigin = []
    if artan:
        yigin.append(np.frombuffer(artan, dtype=np.uint8)[KONUM, None])
    if yigin:
        yield np.concatenate(yigin, axis=1)


def kodla(blok):
    a = {ad: blok[i].astype(np.int16) for i, ad in enumerate(ADLAR)}
    r = {ad: a[ad] - 48 for ad in a}
    bir = lambda ad: a[ad] == 49
    evet = lambda ad: a[ad] == 89
    hayir = lambda ad: a[ad] == 78
    yil = r["yil1"] * 1000 + r["yil2"] * 100 + r["yil3"] * 10 + r["yil4"]
    ay = r["ay1"] * 10 + r["ay2"] - 1
    if np.any((ay < 0) | (ay > 11)):
        raise ValueError("ay")
    yerlesik = (r["yerlesim"] >= 1) & (r["yerlesim"] <= 3)
    tekil = yerlesik & bir("cogul")
    medicaid = tekil & bir("ortak_b") & bir("ortak")
    wic = np.where(bir("wic_b") & evet("wic"), 1, np.where(bir("wic_b") & hayir("wic"), 0, 2))
    ght = np.where(bir("ght_b") & evet("ght"), 1, np.where(bir("ght_b") & hayir("ght"), 0, 2))
    kht = np.where(bir("kht_b") & evet("kht"), 1, np.where(bir("kht_b") & hayir("kht"), 0, 2))
    yas = np.select([(r["yas"] >= 1) & (r["yas"] <= 3), (r["yas"] >= 4) & (r["yas"] <= 5), (r["yas"] >= 6) & (r["yas"] <= 9)], [0, 1, 2], -1)
    sira = np.where(r["sira"] == 1, 0, np.where((r["sira"] >= 2) & (r["sira"] <= 8), 1, 2))
    bki = np.select([(r["bki"] >= 1) & (r["bki"] <= 2), r["bki"] == 3, (r["bki"] >= 4) & (r["bki"] <= 6)], [0, 1, 2], 3)
    bki = np.where(bir("boy_b") & bir("kilo_b"), bki, 3)
    koken8 = np.where(bir("koken_b") & (r["koken"] >= 1) & (r["koken"] <= 7), r["koken"] - 1, 7)
    koken5 = np.select([koken8 == 0, koken8 == 1, koken8 == 6, koken8 == 7], [0, 1, 2, 4], 3)
    egitim = np.select([(r["egitim"] >= 1) & (r["egitim"] <= 2), r["egitim"] == 3, (r["egitim"] >= 4) & (r["egitim"] <= 8)], [0, 1, 2], 3)
    egitim = np.where(bir("egitim_b"), egitim, 3)
    bakim_ay = r["bakim1"] * 10 + r["bakim2"]
    bakim = np.select([(bakim_ay >= 1) & (bakim_ay <= 3), (bakim_ay >= 4) & (bakim_ay <= 6), (bakim_ay >= 7) & (bakim_ay <= 10), bakim_ay == 0], [0, 1, 2, 3], 4)
    bakim = np.where(bir("bakim_b"), bakim, 4)
    gd = np.where(bir("gd_b") & evet("gd"), 1, np.where(bir("gd_b") & hayir("gd"), 0, 2))
    odeme = np.where(bir("odeme_b"), r["odeme"], 0)
    odeme_yok = ~bir("ortak_b") | (r["ortak"] == 9)
    if np.any(medicaid & (yas < 0)):
        raise ValueError("yaş")
    bayrak = {
        "koken_bayrak_disi": int((medicaid & ~bir("koken_b")).sum()),
        "koken_bayrak_disi_kodlu": int((medicaid & ~bir("koken_b") & (r["koken"] >= 1) & (r["koken"] <= 7)).sum()),
        "egitim_bayrak_disi": int((medicaid & ~bir("egitim_b")).sum()),
        "egitim_bayrak_disi_kodlu": int((medicaid & ~bir("egitim_b") & (r["egitim"] >= 1) & (r["egitim"] <= 8)).sum()),
        "gd_bayrak_disi": int((medicaid & ~bir("gd_b")).sum()),
        "gd_bilinmeyen": int((medicaid & ~(bir("gd_b") & (evet("gd") | hayir("gd")))).sum()),
        "bakim_bayrak_disi": int((medicaid & ~bir("bakim_b")).sum()),
    }
    bilinen = medicaid & (wic < 2) & (ght < 2)
    esas = bilinen & (sira < 2) & (bki < 3)

    x = ((((((ay * 2 + wic) * 3 + yas) * 2 + sira) * 3 + bki) * 5 + koken5) * 4 + egitim)[esas].astype(np.int64)
    boy = 12 * 2 * 3 * 2 * 3 * 5 * 4
    olcum = {
        "n": np.ones_like(ght, dtype=bool), "gh": ght == 1, "pht": kht == 1,
        "gd": bir("gd_b") & evet("gd"), "male": a["cinsiyet"] == 77,
        "ht_n": kht < 2, "at_risk": kht == 0, "gh_noph": (ght == 1) & (kht == 0),
    }
    hucre = np.stack([np.bincount(x[olcum[o][esas]], minlength=boy) for o in OLCUM], axis=1)

    kat = {"age": yas, "order": sira, "bmi": bki, "race": koken8, "education": egitim, "care": bakim, "chronic": kht, "ght": ght, "diabetes": gd}
    marjin = {}
    for taban, maske in (("medicaid", medicaid), ("primary", esas)):
        for ad, m in MARJIN.items():
            i = ((ay * 3 + wic) * m + kat[ad])[maske].astype(np.int64)
            marjin[(taban, ad)] = np.bincount(i, minlength=12 * 3 * m)

    i = ((wic * 3 + kht) * 3 + ght)[medicaid].astype(np.int64)
    w3 = np.bincount(i, minlength=27)
    i = ((wic * 4 + bki) * 2 + ght)[bilinen].astype(np.int64)
    w1 = np.bincount(i, minlength=16)
    i = (np.where(bir("ortak_b"), r["ortak"], 0) * 10 + odeme)[tekil].astype(np.int64)
    w4 = np.bincount(i, minlength=100)

    maske = {
        "n": np.ones_like(yerlesik), "resident": yerlesik, "med_resident": yerlesik & bir("ortak_b") & bir("ortak"), "med_unknown": yerlesik & odeme_yok,
        "rsingle": tekil, "medicaid": medicaid, "pay_na": tekil & odeme_yok, "wic_y": medicaid & (wic == 1), "wic_n": medicaid & (wic == 0), "wic_na": medicaid & (wic == 2),
        "gh_na_knownwic": medicaid & (wic < 2) & (ght == 2), "known": bilinen, "full": esas, "full_gh": esas & (ght == 1),
    }
    akis = np.stack([np.bincount(ay[maske[k]], minlength=12) for k in AKIS], axis=1)
    ayrintili = esas & bir("odeme_b") & (r["odeme"] == 1)
    x = (((ay * 2 + wic) * 3 + yas) * 2 + sira) * 3 + bki
    ayrinti = np.stack([np.bincount(x[m].astype(np.int64), minlength=12 * 2 * 18) for m in (ayrintili, ayrintili & (ght == 1))], axis=1)
    return yil, hucre, marjin, w1, w3, w4, akis, ayrinti, bayrak


def yil_oku(y):
    t0 = time.time()
    (yol,) = [p for p in (KOK / "Girdi" / "CDC").glob("*.zip") if str(y) in p.name]
    toplam = None
    for blok in kayitlar(yol):
        yil, *parca = kodla(blok)
        if not np.all(yil == y):
            raise ValueError("yıl")
        if toplam is None:
            toplam = parca
        else:
            toplam[0] = toplam[0] + parca[0]
            toplam[1] = {k: toplam[1][k] + parca[1][k] for k in toplam[1]}
            for j in (2, 3, 4, 5, 6):
                toplam[j] = toplam[j] + parca[j]
            toplam[7] = {k: toplam[7][k] + parca[7][k] for k in toplam[7]}
    return y, toplam, round(time.time() - t0, 1)


def main():
    t0 = time.time()
    CIKTI.mkdir(parents=True, exist_ok=True)
    with ProcessPoolExecutor(max_workers=9) as havuz:
        sonuc = list(havuz.map(yil_oku, YILLAR))
    h, m, w1, w3, w4, ak, ao, b = [], [], [], [], [], [], [], []
    for y, (hucre, marjin, a1, a3, a4, akis, ayrinti, bayrak), sure in sonuc:
        ay, wic, yas, sira, bki, koken, egitim = np.unravel_index(np.arange(hucre.shape[0]), (12, 2, 3, 2, 3, 5, 4))
        d = pd.DataFrame({"month": [f"{y}-{k + 1:02d}" for k in ay], "wic": wic, "age3": yas, "par2": sira, "bmi3": bki, "race5": koken, "edu4": egitim})
        for j, o in enumerate(OLCUM):
            d[o] = hucre[:, j]
        h.append(d[d.n > 0])
        for (taban, ad), v in marjin.items():
            ay, wic, k = np.unravel_index(np.arange(v.size), (12, 3, MARJIN[ad]))
            m.append(pd.DataFrame({"month": [f"{y}-{i + 1:02d}" for i in ay], "wic": wic, "base": taban, "variable": ad, "category": k, "n": v}))
        wic, kht, ght = np.unravel_index(np.arange(27), (3, 3, 3))
        w3.append(pd.DataFrame({"year": y, "wic": wic, "chronic": kht, "ght": ght, "n": a3}))
        wic, bki, ght = np.unravel_index(np.arange(16), (2, 4, 2))
        w1.append(pd.DataFrame({"year": y, "wic": wic, "bmi": bki, "ght": ght, "n": a1}))
        ortak, odeme = np.unravel_index(np.arange(100), (10, 10))
        w4.append(pd.DataFrame({"year": y, "pay_rec": ortak, "pay": odeme, "n": a4}).query("n > 0"))
        ak.append(pd.DataFrame(akis, columns=AKIS).assign(month=[f"{y}-{k + 1:02d}" for k in range(12)])[["month"] + AKIS])
        ay, wic, yas, sira, bki = np.unravel_index(np.arange(ayrinti.shape[0]), (12, 2, 3, 2, 3))
        ao.append(pd.DataFrame({"month": [f"{y}-{k + 1:02d}" for k in ay], "wic": wic, "age3": yas, "par2": sira, "bmi3": bki, "n": ayrinti[:, 0], "gh": ayrinti[:, 1]}))
        b.append({"year": y, **bayrak})
        print(y, "CRC ve boyut doğrulandı,", int(hucre[:, 0].sum()), "eksiksiz kayıt,", sure, "sn", flush=True)
    for ad, liste in (("hucreler", h), ("marjinler", m), ("w1_kapisi", w1), ("w3_kapisi", w3), ("w4_kapisi", w4), ("akis", ak), ("odeme_hucreleri", ao)):
        pd.concat(liste, ignore_index=True).to_csv(CIKTI / f"{ad}.csv", index=False)
    pd.DataFrame(b).to_csv(CIKTI / "bayraklar.csv", index=False)
    (CIKTI / "hucre_uret_ozet.json").write_text(json.dumps({"yillar": YILLAR, "sure_sn": round(time.time() - t0, 1), "python": sys.version.split()[0], **{k: version(k) for k in ("numpy", "pandas", "matplotlib", "inflate64")}}, ensure_ascii=False, indent=1), "utf8")
    print("Toplam süre", round(time.time() - t0, 1), "sn")


if __name__ == "__main__":
    main()
