#!/usr/bin/env python3
"""Fill in sector, industry and country for holdings in data/holdings.json that lack them.
Run by hand after loading a new holdings list; existing labels are kept.
"""
import http.cookiejar
import json
import time
import urllib.request
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
DATA_FILE = ROOT / "data" / "holdings.json"
FIELDS = ("sector", "industry", "country")
UA = {"User-Agent": "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0 Safari/537.36"}


def yahoo_opener():
    jar = http.cookiejar.CookieJar()
    opener = urllib.request.build_opener(urllib.request.HTTPCookieProcessor(jar))
    try:
        opener.open(urllib.request.Request("https://fc.yahoo.com", headers=UA), timeout=15)
    except urllib.error.HTTPError:
        pass  # fc.yahoo.com answers 404 but still sets the cookie the crumb needs
    crumb = opener.open(urllib.request.Request(
        "https://query2.finance.yahoo.com/v1/test/getcrumb", headers=UA), timeout=15).read().decode()
    return opener, crumb


def profile(opener, crumb, ticker):
    url = f"https://query2.finance.yahoo.com/v10/finance/quoteSummary/{ticker}?modules=assetProfile&crumb={crumb}"
    with opener.open(urllib.request.Request(url, headers=UA), timeout=15) as resp:
        result = json.load(resp)["quoteSummary"]["result"] or [{}]
    p = result[0].get("assetProfile", {})
    return {key: p.get(key) for key in FIELDS}


def main():
    holdings = json.loads(DATA_FILE.read_text())
    todo = [h for h in holdings if not all(h.get(key) for key in FIELDS)]
    if not todo:
        print("all holdings already labelled")
        return
    opener, crumb = yahoo_opener()
    missing = []
    for h in todo:
        try:
            found = profile(opener, crumb, h["ticker"])
        except Exception as exc:
            found = {}
            print(f"failed {h['ticker']}: {exc}")
        for key in FIELDS:
            h[key] = h.get(key) or found.get(key)
        if not all(h.get(key) for key in FIELDS):
            missing.append(h["ticker"])
        time.sleep(0.3)

    lines = []
    for h in holdings:
        fields = [f'"name": {json.dumps(h["name"], ensure_ascii=False)}',
                  f'"ticker": "{h["ticker"]}"', f'"weight": {h["weight"]:.2f}']
        for key in FIELDS:
            if h.get(key):
                fields.append(f'"{key}": {json.dumps(h[key])}')
        lines.append("  { " + ", ".join(fields) + " }")
    DATA_FILE.write_text("[\n" + ",\n".join(lines) + "\n]\n")
    print(f"labelled {len(todo) - len(missing)}/{len(todo)}; set these by hand in data/holdings.json: {missing}")


if __name__ == "__main__":
    main()
