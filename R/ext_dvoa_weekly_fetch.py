#!/usr/bin/env python3
"""Fetch archived weekly DVOA pages (web.archive.org) for DEV seasons.

User request 2026-12-12: a weekly record of DVOA to compare xEPA with.
Sources, per season 2003-2015 (FO began in 2003; DEV ends 2015):
  1. FO weekly articles: footballoutsiders.com/dvoa-ratings/<year>/week-<n>-dvoa-ratings
     (and final-<year>-dvoa-ratings), earliest 200 capture of each article
     (article content is fixed at publication).
  2. FO stats page footballoutsiders.com/stats/teameff(.php), every capture with
     distinct content between Sep 1 and Feb 15 (the page always showed the latest DVOA).
Season and week are NOT taken from URLs or dates: R/ext_dvoa_weekly.R validates
each table's W-L column against nflverse records. Pages from seasons outside DEV
are dropped there.
Output: data/external/dvoa/raw_weekly/<kind>_<folder>_<timestamp>_<slug>.html,
        data/external/dvoa/weekly_fetch.tsv (timestamp, url, file, status)
Polite: one request every ~3 s, backoff on 429/5xx, resumable (skips files on disk).
"""
import os, re, sys, time, urllib.parse, urllib.request

ROOT = os.environ.get("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
OUT = os.path.join(ROOT, "data", "external", "dvoa", "raw_weekly")
LOG = os.path.join(ROOT, "data", "external", "dvoa", "weekly_fetch.tsv")
UA = "Mozilla/5.0 (compatible; research-script)"
SEASONS = range(2003, 2016)
DELAY = 3.0
os.makedirs(OUT, exist_ok=True)


def get(url, tries=6):
    wait = 10
    for _ in range(tries):
        try:
            req = urllib.request.Request(url, headers={"User-Agent": UA})
            with urllib.request.urlopen(req, timeout=90) as r:
                data = r.read()
            time.sleep(DELAY)
            return data
        except urllib.error.HTTPError as e:
            if e.code in (404, 403):
                time.sleep(DELAY)
                return None
            print(f"  HTTP {e.code}, retry in {wait}s", flush=True)
        except Exception as e:  # timeouts, resets
            print(f"  {type(e).__name__}, retry in {wait}s", flush=True)
        time.sleep(wait)
        wait = min(wait * 2, 300)
    return None


def cdx(params):
    q = urllib.parse.urlencode(params)
    data = get("https://web.archive.org/cdx/search/cdx?" + q)
    return [] if data is None else [l.split(" ") for l in data.decode("utf-8", "replace").splitlines() if l.strip()]


def jobs():
    out = []
    art = re.compile(r"/dvoa-ratings/(\d{4})/(week-\d+-dvoa-ratings[a-z0-9-]*|final-\d{4}-(?:dvoa-ratings|team-efficiency-ratings))/?$")
    for y in SEASONS:
        rows = cdx({"url": f"footballoutsiders.com/dvoa-ratings/{y}/", "matchType": "prefix",
                    "filter": "statuscode:200", "fl": "timestamp,original"})
        first = {}
        for ts, orig in rows:
            base = orig.split("?")[0].replace(":80/", "/")
            m = art.search(base)
            if not m:
                continue
            slug = m.group(2)
            if slug not in first or ts < first[slug][0]:
                first[slug] = (ts, orig)
        for slug, (ts, orig) in sorted(first.items()):
            out.append(("art", y, ts, orig, slug))
        print(f"{y}: {len(first)} articles", flush=True)
        for u in ("footballoutsiders.com/stats/teameff", "footballoutsiders.com/stats/teameff.php"):
            rows = cdx({"url": u, "from": f"{y}0901", "to": f"{y + 1}0215", "filter": "statuscode:200",
                        "collapse": "digest", "fl": "timestamp,original"})
            for ts, orig in rows:
                out.append(("page", y, ts, orig, "teameff"))
            print(f"{y}: {len(rows)} captures of {u}", flush=True)
    return out


def main():
    J = jobs()
    print(f"{len(J)} pages to fetch", flush=True)
    new = not os.path.exists(LOG)
    with open(LOG, "a") as log:
        if new:
            log.write("timestamp\turl\tfile\tstatus\n")
        for i, (kind, y, ts, orig, slug) in enumerate(J, 1):
            fn = f"{kind}_{y}_{ts}_{re.sub(r'[^A-Za-z0-9-]', '_', slug)}.html"
            path = os.path.join(OUT, fn)
            if os.path.exists(path):
                continue
            data = get(f"https://web.archive.org/web/{ts}id_/{orig}")
            status = "ok" if data else "fail"
            if data:
                with open(path, "wb") as f:
                    f.write(data)
            log.write(f"{ts}\t{orig}\t{fn}\t{status}\n")
            log.flush()
            if i % 25 == 0:
                print(f"{i}/{len(J)}", flush=True)
    print("done", flush=True)


if __name__ == "__main__":
    sys.exit(main())
