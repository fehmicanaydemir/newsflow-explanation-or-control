"""
fetch_real_articles.py

Fetches real article text from source URLs for all non-Sky News articles
in the IDEA corpus, using requests (not trafilatura's own fetcher, which
does not correctly decode Brotli-compressed responses used by several UK
outlets) for fetching, and trafilatura for extraction.

Resumable: writes each result to the cache file as it goes, and skips
any article already present in the cache on a re-run, so an interrupted
run can simply be restarted without losing progress or re-fetching
already-completed articles.

Sky News is deliberately excluded -- their servers actively block
automated requests (Akamai bot detection, confirmed via a direct test),
and that block is being respected rather than circumvented. Sky News
articles keep using the existing AI-generated text.
"""
import json
import time
import sys
import os
import requests
import trafilatura

sys.path.insert(0, '.')
from api_idea import id2meta

CACHE_FILE = "data/raw/real_article_text.json"
REQUEST_DELAY = 1.0  # seconds between requests, polite pacing
HEADERS = {
    "User-Agent": "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120.0 Safari/537.36",
    "Accept": "text/html,application/xhtml+xml,application/xml;q=0.9,image/webp,*/*;q=0.8",
    "Accept-Language": "en-US,en;q=0.5",
}

os.makedirs("data/raw", exist_ok=True)

# Load existing cache if present, so this run only fetches what's missing
if os.path.exists(CACHE_FILE):
    with open(CACHE_FILE, "r", encoding="utf-8") as f:
        cache = json.load(f)
    print(f"Loaded existing cache with {len(cache)} articles already done")
else:
    cache = {}
    print("No existing cache found, starting fresh")

# Build the list of articles that still need fetching
to_fetch = []
for aid, meta in id2meta.items():
    if meta.get("outlet") == "SkyNews":
        continue  # deliberately excluded, see docstring
    if aid in cache:
        continue  # already done
    if not meta.get("url"):
        continue  # no URL to fetch
    to_fetch.append((aid, meta))

print(f"Articles remaining to fetch: {len(to_fetch)}")
print(f"Estimated time at {REQUEST_DELAY}s/request: {len(to_fetch)*REQUEST_DELAY/60:.0f} minutes\n")

success_count = 0
fail_count = 0
start_time = time.time()

for i, (aid, meta) in enumerate(to_fetch):
    url = meta.get("url")
    result = {"success": False, "text": None, "error": None}

    try:
        resp = requests.get(url, headers=HEADERS, timeout=10)
        if resp.status_code == 200:
            extracted = trafilatura.extract(resp.text, include_comments=False, include_tables=False)
            if extracted:
                result["success"] = True
                result["text"] = extracted
                success_count += 1
            else:
                result["error"] = "extraction_failed"
                fail_count += 1
        else:
            result["error"] = f"http_{resp.status_code}"
            fail_count += 1
    except Exception as e:
        result["error"] = str(e)[:200]
        fail_count += 1

    cache[aid] = result

    # Save progress every 25 articles, so a crash or interruption never
    # loses more than a small amount of work
    if (i + 1) % 25 == 0:
        with open(CACHE_FILE, "w", encoding="utf-8") as f:
            json.dump(cache, f)
        elapsed = time.time() - start_time
        eta_min = (elapsed / (i + 1)) * (len(to_fetch) - (i + 1)) / 60
        print(f"  {i+1}/{len(to_fetch)} done ({success_count} ok, {fail_count} failed), "
              f"{elapsed/60:.1f}min elapsed, ~{eta_min:.0f}min remaining", flush=True)

    time.sleep(REQUEST_DELAY)

# Final save
with open(CACHE_FILE, "w", encoding="utf-8") as f:
    json.dump(cache, f)

print(f"\nDone. Total in cache: {len(cache)}")
print(f"This run: {success_count} succeeded, {fail_count} failed")
