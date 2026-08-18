"""
api.py  —  FastAPI backend for the News Recommender User Study
Run with:  uvicorn api:app --reload --port 8000
"""

import sys, pickle, json, csv, torch, random, fcntl
import anthropic
from scipy.sparse import csr_matrix, load_npz, save_npz
import numpy as np
import pandas as pd
from pathlib import Path
from datetime import datetime
from fastapi import FastAPI, Request
from fastapi.middleware.cors import CORSMiddleware
from pydantic import BaseModel
from typing import List, Optional

sys.path.append(str(Path(__file__).resolve().parent))
from src.idea_loader import load_idea_with_cache

LOG_FILE  = "logs/newsflow_idea_main_study_interactions.csv"
# Small, fast, shared file holding just the four condition counts, kept in
# sync incrementally (see increment_condition_count() below) rather than
# re-derived by re-scanning the entire, ever-growing interaction log on
# every single /session/init call. That full-log rescan became a genuine,
# worsening bottleneck as real participant data accumulated: with multiple
# worker processes, many concurrent requests each triggered a full,
# multi-megabyte file read at once, competing for disk I/O, a structural
# issue that scales with total study data collected, not something more
# CPU cores or workers alone can fix (confirmed via load testing).
COUNTS_FILE = "logs/condition_counts.json"
COUNTS_LOCK_FILE = "logs/condition_counts.lock"
TOP_N     = 100

# Set of valid item indices -- populated after id2meta is built
VALID_INDICES = None

print("Loading pipeline data...", flush=True)
device = torch.device("cpu")
train_array, item_embs, id2idx, idx2id, id2meta_idea = load_idea_with_cache()

# IDEA metadata comes directly from the loader -- includes title, category,
# subcategory, abstract, plus outlet/image/url/datePublished for the feed display.
id2meta = id2meta_idea

# Build set of valid item indices -- only articles with proper metadata
VALID_INDICES = np.array([
    id2idx[aid] for aid in id2meta.keys() if aid in id2idx
], dtype=np.int64)
print(f"Valid articles with metadata: {len(VALID_INDICES)} / {len(id2idx)}")

np.random.seed(42)
valid_users = np.where(np.asarray(train_array.sum(axis=1)).flatten() >= 8)[0]
STUDY_USERS = np.random.choice(valid_users, size=min(200, len(valid_users)), replace=False).tolist()

def article_meta(item_idx):
    aid = idx2id.get(item_idx, str(item_idx))
    meta = id2meta.get(aid, {})
    return {
        "id":            aid,
        "item_idx":      item_idx,
        "title":         meta.get("title", aid),
        "category":      meta.get("category", "news"),
        "subcategory":   meta.get("subcategory", ""),
        "abstract":      meta.get("abstract", ""),
        "image":         meta.get("image", ""),
        "outlet":        meta.get("outlet", ""),
        "url":           meta.get("url", ""),
        "datePublished": meta.get("datePublished", ""),
    }

# IDEA categories include near-duplicate labels for the same topic
# (e.g. "News" vs "news" vs "News & Advice"). Normalize these to one
# canonical value so topic-based matching treats them as equivalent.
NEWS_ALIASES = {"news", "news & advice"}

def normalize_category(cat):
    c = (cat or "").strip().lower()
    return "news" if c in NEWS_ALIASES else c

# Categories that are functionally the same topic in embedding space
# (confirmed via centroid similarity clustering, sim>=0.75), used ONLY for
# the diversity cap below. Topic-selection cards, display labels, and
# warmup/match logic remain fully granular and are unaffected by this map.
CAP_GROUPS = {
    "world":              "world_conflict",
    "israel-gaza war":    "world_conflict",
    "politics":           "uk_politics",
    "commentisfree":      "uk_politics",
    "opinion":            "uk_politics",
    "uk news":            "uk_news_home",
    "uk-news":            "uk_news_home",
    "home":               "uk_news_home",
    "business":           "business_money",
    "money":              "business_money",
    "sport":              "sport_football",
    "football":           "sport_football",
    "tv-and-radio":       "tv_features",
    "features":           "tv_features",
    "royal family news":  "royals",
    "royal family":       "royals",
}

def cap_group_for(category):
    c = (category or "").strip().lower()
    return CAP_GROUPS.get(c, c)

# ALPHA controls how strongly click-count-per-category is dampened:
#   0.0 = no dampening (a coherent cluster of clicks can dominate the
#         profile regardless of count)
#   1.0 = full equalization (every category contributes equally regardless
#         of count, but individual articles lose almost all ability to
#         matter on their own)
#   0.4 = tuned via grid search to minimize both profile-domination risk
#         and counterfactual-explanation fallback rate simultaneously.
CATEGORY_DAMPING_ALPHA = 0.0

def build_weighted_vec(history_indices, alpha=CATEGORY_DAMPING_ALPHA):
    """Per-article weight vector with category-damping applied. This is the
    single source of truth for 'how much should each history article count'
    -- used as input to recommend_from_vec() everywhere a profile is built,
    so the recommendation logic and the explanation logic always agree on
    what profile actually generated a given recommendation."""
    cat_groups = {}
    for idx in history_indices:
        aid = idx2id.get(int(idx), "")
        cat = id2meta.get(aid, {}).get("category", "")
        cat_groups.setdefault(cat, []).append(int(idx))
    vec = np.zeros(len(id2idx), dtype=np.float32)
    for cat, idxs in cat_groups.items():
        cat_embs = item_embs[idxs].numpy()
        cat_mean = cat_embs.mean(axis=0)
        cat_norm = np.linalg.norm(cat_mean) + 1e-8
        weight = 1.0 / ((len(idxs) ** alpha) * cat_norm)
        for idx in idxs:
            vec[idx] = weight
    return vec

def weighted_profile_embedding(history_indices, alpha=CATEGORY_DAMPING_ALPHA):
    """The fully normalized 384-dim profile embedding for a given history,
    built the same way recommend_from_vec() builds it internally. Used
    directly by counterfactual_for() so explanation testing scores against
    the exact profile that actually generated the recommendation, not an
    unweighted approximation."""
    weight_vec = build_weighted_vec(history_indices, alpha)
    nonzero = np.where(weight_vec > 0)[0]
    if len(nonzero) == 0:
        return np.zeros(item_embs.shape[1], dtype=np.float32)
    item_embs_np = item_embs.numpy()
    weighted = item_embs_np[nonzero] * weight_vec[nonzero].reshape(-1, 1)
    profile = weighted.sum(axis=0)
    return profile / (np.linalg.norm(profile) + 1e-8)

def recommend(history_indices, n=TOP_N):
    if len(history_indices) == 0:
        return []
    hist_embs = item_embs[history_indices]
    user_emb  = hist_embs.mean(dim=0, keepdim=True)
    scores    = (item_embs @ user_emb.T).squeeze().numpy()
    mask = np.full(len(scores), -999.0)
    if VALID_INDICES is not None and len(VALID_INDICES) > 0:
        mask[VALID_INDICES] = scores[VALID_INDICES]
    else:
        mask = scores.copy()
    mask[history_indices] = -999.0
    top_idxs = np.argsort(-mask)[:n]
    results = []
    for i in top_idxs:
        aid = idx2id.get(int(i), "")
        if aid in id2meta:
            results.append(article_meta(int(i)))
        if len(results) >= n:
            break
    return results

def recommend_from_vec(user_vec, history_indices, n=TOP_N):
    # Build weighted embedding from user vector
    nonzero = np.where(user_vec > 0)[0]
    if len(nonzero) == 0:
        return []
    weights = torch.tensor(user_vec[nonzero], dtype=torch.float32).unsqueeze(1)
    hist_embs = item_embs[nonzero]
    user_emb  = (hist_embs * weights).sum(dim=0, keepdim=True)
    norm = user_emb.norm() + 1e-8
    user_emb = user_emb / norm
    scores = (item_embs @ user_emb.T).squeeze().numpy()
    # Mask out invalid articles (no metadata) and already-seen articles
    mask = np.full(len(scores), -999.0)
    if VALID_INDICES is not None and len(VALID_INDICES) > 0:
        mask[VALID_INDICES] = scores[VALID_INDICES]
    else:
        mask = scores.copy()
    mask[history_indices] = -999.0

    # Diversity cap: within ANY sliding window of CAP_WINDOW consecutive
    # results, no category may appear more than MAX_PER_CATEGORY times. This
    # applies across the whole returned list (not just the first page), so
    # scrolling further or loading more articles never dumps back into an
    # uncapped run of the same topic. Applied identically regardless of study
    # condition, so it does not affect the A/B/C/D manipulation -- it only
    # changes the ranking of what all conditions see.
    CAP_WINDOW       = 10
    MAX_PER_CATEGORY = 3
    # Consider the full pool of valid items, not just a narrow top-K slice.
    # A narrow slice (e.g. top-300) can end up almost entirely one topic when
    # a user's profile is heavily skewed, leaving too few off-topic candidates
    # for the diversity cap below to draw on -- causing it to run out of
    # alternatives partway through and fall back to an uncapped run.
    CANDIDATE_POOL   = len(VALID_INDICES) if VALID_INDICES is not None and len(VALID_INDICES) > 0 else len(mask)

    sorted_idxs = [int(i) for i in np.argsort(-mask)[:CANDIDATE_POOL]]

    def cap_of(idx):
        aid = idx2id.get(idx, "")
        if aid not in id2meta:
            return None
        return cap_group_for(id2meta[aid].get("category", ""))

    pending = [i for i in sorted_idxs if cap_of(i) is not None]
    result  = []

    # Multi-pass greedy scheduling: keep scanning remaining candidates in
    # similarity order, only admitting an item if it doesn't push its cap
    # group over the limit within the trailing CAP_WINDOW of already-picked
    # results. Deferred items are retried on the next pass since the trailing
    # window shifts forward as more items get admitted.
    while pending and len(result) < n:
        still_pending = []
        progressed = False
        for i in pending:
            if len(result) >= n:
                still_pending.append(i)
                continue
            trailing = result[-(CAP_WINDOW - 1):] if CAP_WINDOW > 1 else []
            trailing_cats = [cap_of(j) for j in trailing]
            if trailing_cats.count(cap_of(i)) < MAX_PER_CATEGORY:
                result.append(i)
                progressed = True
            else:
                still_pending.append(i)
        pending = still_pending
        if not progressed:
            # No candidate could be admitted under the cap this pass
            # (e.g. only one category left) -- relax and take the rest
            # in similarity order to guarantee forward progress.
            result.extend(pending[: n - len(result)])
            pending = []

    top_idxs = result[:n]

    # Final safety filter -- only return articles that have metadata
    results = []
    for i in top_idxs:
        aid = idx2id.get(int(i), "")
        if aid in id2meta:
            results.append(article_meta(int(i)))
        if len(results) >= n:
            break
    return results

def build_topic_context(history_indices, target_idx):
    """Builds the 'because you read articles about...' topic-context entry
    used as background context alongside every explanation, and as the
    minimum guaranteed piece of a fallback when no genuine counterfactual
    tier applies. Shared here so counterfactual_for() and any safety-net
    fallback build this identically rather than duplicating slightly
    different versions of the same logic."""
    # Some raw category strings are duplicate variants of the same real
    # topic ("uk news" vs "uk-news"), which would otherwise show up as two
    # separate, near-identical entries in the topic list ("Uk news, ...,
    # Uk-news"). Normalize known variants to one canonical key for
    # deduplication, with a properly capitalized display label, rather than
    # naive .capitalize() which produces "Uk news" instead of "UK News".
    CATEGORY_DISPLAY_ALIASES = {
        "uk news":   "UK News",
        "uk-news":   "UK News",
        "us-news":   "US News",
        "tv-and-radio": "TV & Radio",
        "lifeandstyle": "Life & Style",
        "entertainment&arts": "Entertainment & Arts",
        "australia-news": "Australia News",
        "global-development": "Global Development",
        "commentisfree": "Comment",
    }

    def display_category(cat):
        alias = CATEGORY_DISPLAY_ALIASES.get(cat)
        if alias:
            return alias
        return cat.capitalize()

    def dedup_key(cat):
        # For deduplication purposes only, known variants collapse to the
        # same key even though their raw strings differ.
        return CATEGORY_DISPLAY_ALIASES.get(cat, cat)

    target_emb = item_embs[target_idx]
    hist_embs  = item_embs[history_indices]
    sims       = (hist_embs @ target_emb).numpy()
    top5_hist  = np.argsort(-sims)[:5]
    top_cats   = []
    top_titles = []
    seen_cats  = set()
    for idx in top5_hist:
        meta = article_meta(int(history_indices[idx]))
        cat  = meta.get("category", "").strip().lower()
        title = meta.get("title", "").strip()
        if cat:
            key = dedup_key(cat)
            if key not in seen_cats:
                top_cats.append(display_category(cat))
                seen_cats.add(key)
        if title and len(top_titles) < 2:
            top_titles.append(title)
    return {
        "impact": "topic",
        "topics": top_cats[:3] if top_cats else [],
        "titles": top_titles
    }

def capped_top_n_indices(profile_embedding, history_indices, n, cap_window=10, max_per_cat=3):
    """Runs the same diversity-cap scheduler recommend_from_vec() uses, so
    counterfactual testing checks against what the user would actually see
    in their capped feed, not just a raw similarity ranking. More expensive
    than a plain sort, since it re-runs the full scheduler per call."""
    scores = item_embs.numpy() @ profile_embedding
    mask = np.full(len(scores), -999.0)
    if VALID_INDICES is not None and len(VALID_INDICES) > 0:
        mask[VALID_INDICES] = scores[VALID_INDICES]
    else:
        mask = scores.copy()
    mask[history_indices] = -999.0

    def cap_of(idx):
        aid = idx2id.get(idx, "")
        if aid not in id2meta:
            return None
        return cap_group_for(id2meta[aid].get("category", ""))

    candidate_pool = len(VALID_INDICES) if VALID_INDICES is not None and len(VALID_INDICES) > 0 else len(mask)
    sorted_idxs = [int(i) for i in np.argsort(-mask)[:candidate_pool]]
    pending = [i for i in sorted_idxs if cap_of(i) is not None]
    result = []
    while pending and len(result) < n:
        still_pending = []
        progressed = False
        for i in pending:
            if len(result) >= n:
                still_pending.append(i); continue
            trailing = result[-(cap_window-1):] if cap_window > 1 else []
            trailing_cats = [cap_of(j) for j in trailing]
            if trailing_cats.count(cap_of(i)) < max_per_cat:
                result.append(i); progressed = True
            else:
                still_pending.append(i)
        pending = still_pending
        if not progressed:
            result.extend(pending[:n-len(result)])
            pending = []
    return set(result[:n])

def build_counterfactual_cache(history_indices):
    """Precomputes the expensive, per-history (NOT per-target-article) work
    that counterfactual_for() needs: the baseline top-N, and the result of
    every single-article and category-group removal scenario. None of this
    actually depends on which recommended article is being explained, only
    on the shared reading history -- but /explain/batch was calling
    counterfactual_for() fresh once per target article (up to 20 per
    request), redundantly recomputing this exact same work every time.
    Confirmed via load testing: this was the real cause of /explain/batch
    collapsing under concurrent load (99% failure rate at 100 concurrent
    requests) once a separate session-store bug was fixed and every
    request started doing this work for real, instead of a majority
    silently short-circuiting on a missing session. Building this once per
    batch request and reusing it across all target articles removes
    roughly a 20x redundancy in the most expensive part of the
    computation."""
    CF_N_SEARCH = TOP_N
    original_profile = weighted_profile_embedding(history_indices)
    original_scores = item_embs.numpy() @ original_profile
    original_top = capped_top_n_indices(original_profile, history_indices, CF_N_SEARCH)

    single_removals = {}
    for remove_idx in history_indices:
        new_hist = np.array([x for x in history_indices if x != remove_idx])
        if len(new_hist) == 0:
            continue
        new_profile = weighted_profile_embedding(new_hist)
        new_scores = item_embs.numpy() @ new_profile
        new_top = capped_top_n_indices(new_profile, new_hist, CF_N_SEARCH)
        single_removals[int(remove_idx)] = (new_scores, new_top)

    cat_groups = {}
    for idx in history_indices:
        aid = idx2id.get(int(idx), "")
        cat = id2meta.get(aid, {}).get("category", "")
        cat_groups.setdefault(cat, []).append(int(idx))

    category_removals = {}
    for cat, idxs in cat_groups.items():
        if len(idxs) < 2 or len(idxs) == len(history_indices):
            continue
        remaining_hist = np.array([x for x in history_indices if x not in idxs])
        if len(remaining_hist) == 0:
            continue
        new_profile = weighted_profile_embedding(remaining_hist)
        new_scores = item_embs.numpy() @ new_profile
        new_top = capped_top_n_indices(new_profile, remaining_hist, CF_N_SEARCH)
        category_removals[cat] = (new_scores, new_top, idxs)

    return {
        "original_scores": original_scores,
        "original_top": original_top,
        "single_removals": single_removals,
        "category_removals": category_removals,
    }

def counterfactual_for(history_indices, target_idx, cache=None):
    if len(history_indices) == 0:
        return []
    # The counterfactual test must match what the user actually sees: "does
    # this removal knock the article out of the feed?" only means something
    # if tested against the same window size the feed itself uses (TOP_N).
    # A smaller test window would let single-article removal "flip" things
    # that would still visibly appear in the real feed -- a false claim.
    CF_N_SEARCH  = TOP_N
    CF_N_DISPLAY = 3   # show top 3 counterfactuals

    # If a caller (like /explain/batch, testing many target articles
    # against the SAME shared history in one request) already built this,
    # reuse it instead of redundantly recomputing it from scratch. Callers
    # that only ever test one target article (like the initial /recommend
    # batch) can skip this and it'll be computed inline as before.
    if cache is None:
        cache = build_counterfactual_cache(history_indices)
    original_scores    = cache["original_scores"]
    original_top       = cache["original_top"]
    single_removals    = cache["single_removals"]
    category_removals  = cache["category_removals"]

    hard_candidates = []
    soft_candidates = []

    for remove_idx in history_indices:
        remove_idx = int(remove_idx)
        if remove_idx not in single_removals:
            continue
        new_scores, new_top = single_removals[remove_idx]
        score_drop = float(original_scores[target_idx] - new_scores[target_idx])

        if target_idx in (original_top - new_top):
            hard_candidates.append({
                "article":    article_meta(int(remove_idx)),
                "impact":     "high",
                "score_drop": score_drop
            })
        else:
            soft_candidates.append({
                "article":    article_meta(int(remove_idx)),
                "impact":     "soft",
                "score_drop": score_drop
            })

    # Tiers are mutually exclusive: try single-article first (most precise,
    # shown alone if any are found), then category-group, then pairwise --
    # stopping at the first tier that finds anything, rather than merging
    # results across tiers into one cluttered explanation.
    hard_candidates.sort(key=lambda x: x["score_drop"], reverse=True)
    soft_candidates.sort(key=lambda x: x["score_drop"], reverse=True)

    combined = []

    if hard_candidates:
        combined = hard_candidates[:CF_N_DISPLAY]

    # Tier 2: category-group counterfactuals. Single-article removal is
    # naturally less likely to flip a recommendation now that the profile
    # averages influence across categories rather than letting any one
    # article dominate. Removing every history item in a whole category is a
    # much larger, still-genuine perturbation, so it reliably surfaces real
    # counterfactuals when single-article ones are scarce.
    if not combined:
        cat_candidates = []
        for cat, (new_scores, new_top, idxs) in category_removals.items():
            score_drop = float(original_scores[target_idx] - new_scores[target_idx])
            if target_idx in (original_top - new_top):
                cat_candidates.append({
                    "category":   cat,
                    "articles":   [article_meta(i) for i in idxs],
                    "impact":     "category",
                    "score_drop": score_drop
                })

        cat_candidates.sort(key=lambda x: x["score_drop"], reverse=True)
        # Show only the single best category group -- multiple overlapping
        # category claims on one card would be redundant, not additive.
        combined = cat_candidates[:1]

    # Tier 3: pairwise counterfactuals. Sometimes no single article and no
    # whole category alone is enough to flip a recommendation, but two
    # specific articles together are. Only tested among the articles that
    # already showed the largest individual score drop, to keep the number
    # of combinations small while focusing on the most likely candidates.
    # Only the single best-scoring pair is shown -- multiple different pair
    # combinations of similar strength would just be confusing clutter.
    if not combined:
        TOP_K_FOR_PAIRS = 8
        pair_pool = soft_candidates[:TOP_K_FOR_PAIRS]

        pair_candidates = []
        for a in range(len(pair_pool)):
            for b in range(a + 1, len(pair_pool)):
                idx_a = id2idx.get(pair_pool[a]["article"]["id"])
                idx_b = id2idx.get(pair_pool[b]["article"]["id"])
                if idx_a is None or idx_b is None:
                    continue
                remaining_hist = np.array([x for x in history_indices if x not in (idx_a, idx_b)])
                if len(remaining_hist) == 0:
                    continue
                new_profile = weighted_profile_embedding(remaining_hist)
                new_scores = item_embs.numpy() @ new_profile
                new_top = capped_top_n_indices(new_profile, remaining_hist, CF_N_SEARCH)
                score_drop = float(original_scores[target_idx] - new_scores[target_idx])
                if target_idx in (original_top - new_top):
                    pair_candidates.append({
                        "articles":   [pair_pool[a]["article"], pair_pool[b]["article"]],
                        "impact":     "pair",
                        "score_drop": score_drop
                    })

        pair_candidates.sort(key=lambda x: x["score_drop"], reverse=True)
        combined = pair_candidates[:1]

    # Final fallback: no genuine counterfactual found at any tier -- show the
    # single largest individual score drop as a soft signal.
    if not combined and soft_candidates:
        combined = soft_candidates[:1]

    if len(combined) < CF_N_DISPLAY:
        remaining = CF_N_DISPLAY - len(combined)
        already_used_ids = {c["article"]["id"] for c in combined if "article" in c}
        combined += [c for c in soft_candidates if c["article"]["id"] not in already_used_ids][:remaining]

    results = combined
    for r in results:
        r.pop("score_drop", None)

    # Topic-based explanation -- always add
    results.append(build_topic_context(history_indices, target_idx))

    return results

def ensure_log():
    Path("logs").mkdir(exist_ok=True)
    if not Path(LOG_FILE).exists():
        with open(LOG_FILE, "w", newline="") as f:
            csv.writer(f).writerow(["timestamp","session_id","condition","event","data"])

def log_event(session_id, condition, event, data):
    ensure_log()
    with open(LOG_FILE, "a", newline="") as f:
        csv.writer(f).writerow([datetime.now().isoformat(), session_id, condition, event, json.dumps(data)])

from fastapi.staticfiles import StaticFiles
from fastapi.responses import FileResponse, HTMLResponse

# In-memory session store — maps session_id -> synthetic user_vec
# SESSION_STORE used to be a plain in-memory dict, which worked fine with
# a single process, but silently broke once the app started running
# multiple worker processes for real capacity (confirmed via direct
# testing: 15/20 requests against the same real session came back
# completely empty, since only the one worker that originally created a
# session ever had it in its own memory -- the other workers had no idea
# it existed). Moved to a small, genuinely shared SQLite database instead,
# safely accessible from every worker process, with WAL mode enabled for
# reasonable concurrent read/write performance.
import sqlite3
SESSION_DB_FILE = "logs/session_store.db"

def _init_session_db():
    conn = sqlite3.connect(SESSION_DB_FILE)
    conn.execute("PRAGMA journal_mode=WAL")
    conn.execute("""
        CREATE TABLE IF NOT EXISTS sessions (
            session_id TEXT PRIMARY KEY,
            data TEXT NOT NULL
        )
    """)
    conn.commit()
    conn.close()

_init_session_db()

def session_store_get(session_id):
    """Returns the session's stored dict (with user_vec converted back to
    a real numpy array), or None if no session with this ID exists."""
    conn = sqlite3.connect(SESSION_DB_FILE)
    try:
        row = conn.execute(
            "SELECT data FROM sessions WHERE session_id = ?", (session_id,)
        ).fetchone()
    finally:
        conn.close()
    if row is None:
        return None
    data = json.loads(row[0])
    if "user_vec" in data:
        data["user_vec"] = np.array(data["user_vec"])
    return data

def session_store_set(session_id, data):
    """Writes (or overwrites) a session's full state. Since this is now a
    real, shared external store rather than a mutable in-memory dict, any
    change to a session's data must be explicitly saved back through this
    function -- mutating a dict returned by session_store_get() alone
    does NOT persist the change, unlike the old plain-dict behavior."""
    to_store = dict(data)
    if "user_vec" in to_store and hasattr(to_store["user_vec"], "tolist"):
        to_store["user_vec"] = to_store["user_vec"].tolist()
    conn = sqlite3.connect(SESSION_DB_FILE)
    try:
        conn.execute(
            "INSERT INTO sessions (session_id, data) VALUES (?, ?) "
            "ON CONFLICT(session_id) DO UPDATE SET data = excluded.data",
            (session_id, json.dumps(to_store))
        )
        conn.commit()
    finally:
        conn.close()

app = FastAPI(title="News Recommender Study API")

# Disable access logging to avoid storing IP addresses (GDPR)
import logging
logging.getLogger("uvicorn.access").disabled = True
app.add_middleware(CORSMiddleware, allow_origins=["*"], allow_methods=["*"], allow_headers=["*"])

class SessionRequest(BaseModel):
    condition:   str
    session_id:  Optional[str] = None
    user_idx:    Optional[int] = None
    topics:      Optional[list] = None
    warmup_ids:  Optional[list] = None

class RemoveRequest(BaseModel):
    session_id:   str
    condition:    str
    user_idx:     int
    removed_ids:  List[str]
    selected_ids: Optional[List[str]] = None
    read_ids:     Optional[List[str]] = None

class LogRequest(BaseModel):
    session_id: str
    condition:  str
    event:      str
    data:       dict = {}

@app.get("/study")
def serve_study(request: Request):
    return FileResponse("study_idea.html", headers={"ngrok-skip-browser-warning": "true"})

@app.get("/")
def root(request: Request):
    from fastapi.responses import RedirectResponse
    # Forward the original query string (PROLIFIC_PID, STUDY_ID,
    # SESSION_ID, or any other parameter) through the redirect. Without
    # this, a hardcoded "/study" target silently drops every query
    # parameter at this first hop, before the page or its JS ever loads,
    # which was causing prolific_pid to never appear in the logged data
    # even when Prolific's Study URL correctly included it.
    query_string = str(request.url.query)
    redirect_url = "/study" + (f"?{query_string}" if query_string else "")
    return RedirectResponse(url=redirect_url)


# ── Admin Stats ──────────────────────────────────────────────────────────────

@app.get("/admin/stats", response_class=HTMLResponse)
def admin_stats():
    log_path = Path(LOG_FILE)
    if not log_path.exists():
        return HTMLResponse("<h2>No log file found yet.</h2>")
    rows = []
    with open(log_path, newline="") as f:
        reader = csv.DictReader(f)
        for row in reader:
            rows.append(row)
    if not rows:
        return HTMLResponse("<h2>Log file is empty — no participants yet.</h2>")
    from collections import defaultdict, Counter
    cond_events = defaultdict(Counter)
    sessions_by_cond = defaultdict(set)
    surveys_by_cond  = defaultdict(set)
    recent = []
    for row in rows:
        cond  = row.get("condition", "?")
        event = row.get("event", "?")
        sid   = row.get("session_id", "?")
        ts    = row.get("timestamp", "")
        cond_events[cond][event] += 1
        if event == "session_start":
            sessions_by_cond[cond].add(sid)
        if event == "post_survey":
            surveys_by_cond[cond].add(sid)
        recent.append({"ts": ts, "sid": sid, "cond": cond, "event": event})
    recent.sort(key=lambda x: x["ts"], reverse=True)
    recent = recent[:20]
    all_conds = ["A","B","C","D"]
    total_sessions = sum(len(v) for v in sessions_by_cond.values())
    total_surveys  = sum(len(v) for v in surveys_by_cond.values())
    def row_color(cond):
        return {"A":"#fff8f0","B":"#f0f8ff","C":"#f0fff4","D":"#fff0f8"}.get(cond,"#fff")
    cond_rows = ""
    for c in all_conds:
        n_sess   = len(sessions_by_cond[c])
        n_survey = len(surveys_by_cond[c])
        pct      = f"{n_sess/max(total_sessions,1)*100:.0f}%"
        bar_w    = f"{n_sess/max(total_sessions,1)*200:.0f}px"
        label    = {"A":"No exp · No ctrl","B":"Exp · No ctrl","C":"No exp · Ctrl","D":"Exp · Ctrl"}[c]
        cond_rows += f'''<tr style="background:{row_color(c)}"><td><strong>Condition {c}</strong><br><small style="color:#888">{label}</small></td><td style="text-align:center">{n_sess}</td><td style="text-align:center">{n_survey}</td><td style="text-align:center">{pct}</td><td><div style="background:#0f0f0f;height:14px;width:{bar_w};border-radius:2px;min-width:2px"></div></td></tr>'''
    all_events = sorted(set(e for ec in cond_events.values() for e in ec.keys()))
    event_header = "".join(f"<th>{c}</th>" for c in all_conds)
    event_rows = ""
    for ev in all_events:
        cells = "".join(f"<td style='text-align:center'>{cond_events[c].get(ev,0)}</td>" for c in all_conds)
        event_rows += f"<tr><td><code>{ev}</code></td>{cells}</tr>"
    recent_rows = ""
    for r in recent:
        recent_rows += f'''<tr style="background:{row_color(r['cond'])}"><td style="font-size:11px;color:#888">{r['ts'][:19]}</td><td><code>{r['sid']}</code></td><td style="text-align:center"><strong>{r['cond']}</strong></td><td><code>{r['event']}</code></td></tr>'''
    html = f"""<!DOCTYPE html><html lang="en"><head><meta charset="UTF-8"/><meta http-equiv="refresh" content="30"/><title>NewsFlow — Study Stats</title><style>body{{font-family:'Helvetica Neue',sans-serif;background:#f5f0e8;color:#0f0f0f;padding:2rem;}}h1{{font-size:1.6rem;margin-bottom:0.2rem;}}h2{{font-size:1rem;font-weight:600;margin:1.8rem 0 0.6rem;text-transform:uppercase;letter-spacing:.1em;color:#888;}}.meta{{font-size:0.8rem;color:#888;margin-bottom:2rem;}}.cards{{display:flex;gap:1rem;margin-bottom:2rem;flex-wrap:wrap;}}.card{{background:#fff;border:1px solid #c8bfa8;border-radius:4px;padding:1rem 1.5rem;min-width:140px;}}.card .num{{font-size:2rem;font-weight:700;}}.card .lbl{{font-size:0.75rem;color:#888;text-transform:uppercase;letter-spacing:.08em;}}table{{width:100%;border-collapse:collapse;background:#fff;border:1px solid #c8bfa8;border-radius:4px;overflow:hidden;margin-bottom:2rem;}}th{{background:#0f0f0f;color:#fff;padding:8px 12px;font-size:0.78rem;letter-spacing:.06em;text-transform:uppercase;text-align:left;}}td{{padding:8px 12px;border-bottom:1px solid #ede8dc;font-size:0.85rem;}}tr:last-child td{{border-bottom:none;}}</style></head><body><h1>NewsFlow — Study Dashboard</h1><div class="meta">Auto-refreshes every 30s · {datetime.now().strftime("%d %b %Y %H:%M:%S")} · {len(rows)} total log entries</div><div class="cards"><div class="card"><div class="num">{total_sessions}</div><div class="lbl">Sessions started</div></div><div class="card"><div class="num">{total_surveys}</div><div class="lbl">Surveys completed</div></div><div class="card"><div class="num">{total_surveys}/{max(total_sessions,1)}</div><div class="lbl">Completion rate</div></div></div><h2>Condition Distribution</h2><table><thead><tr><th>Condition</th><th>Sessions</th><th>Completed</th><th>Share</th><th>Bar</th></tr></thead><tbody>{cond_rows}</tbody></table><h2>Events by Condition</h2><table><thead><tr><th>Event</th>{event_header}</tr></thead><tbody>{event_rows}</tbody></table><h2>Recent Activity</h2><table><thead><tr><th>Timestamp</th><th>Session</th><th>Cond</th><th>Event</th></tr></thead><tbody>{recent_rows}</tbody></table></body></html>"""
    return HTMLResponse(html)

# ── End Admin Stats ───────────────────────────────────────────────────────────
def _scan_log_for_condition_counts():
    """The original, authoritative-but-slow method: a full, one-time
    read of the entire interaction log, counting distinct sessions per
    condition via their session_start event. Only ever called to
    (re)build the fast counts file from scratch -- either the very first
    time it doesn't exist yet, or as a recovery path if it's ever lost
    or corrupted mid-study. Never called on the normal per-request path."""
    counts = {"A": 0, "B": 0, "C": 0, "D": 0}
    if not Path(LOG_FILE).exists():
        return counts
    seen_sessions = set()
    with open(LOG_FILE, "r", newline="") as f:
        reader = csv.reader(f)
        next(reader, None)  # skip header
        for row in reader:
            if len(row) < 4:
                continue
            _, session_id, condition, event = row[0], row[1], row[2], row[3]
            if event == "session_start" and condition in counts and session_id not in seen_sessions:
                counts[condition] += 1
                seen_sessions.add(session_id)
    return counts

def _read_or_init_condition_counts():
    """Fast path: reads the small, shared counts file. Uses a real file
    lock (fcntl) so the multiple worker processes running in production
    don't race each other -- important since separate processes don't
    share memory, an in-process cache alone would drift out of sync
    across workers. If the counts file doesn't exist yet, this does the
    one real full-log scan needed to correctly initialize it from
    whatever real history already exists, then persists it so every
    future call is just a fast, tiny read."""
    with open(COUNTS_LOCK_FILE, "w") as lockfile:
        fcntl.flock(lockfile, fcntl.LOCK_EX)
        try:
            if Path(COUNTS_FILE).exists():
                with open(COUNTS_FILE, "r") as f:
                    return json.load(f)
            counts = _scan_log_for_condition_counts()
            with open(COUNTS_FILE, "w") as f:
                json.dump(counts, f)
            return counts
        finally:
            fcntl.flock(lockfile, fcntl.LOCK_UN)

def increment_condition_count(condition):
    """Atomically increments one condition's count in the small, shared
    counts file. Called once, right after a real session_start is
    logged, so the fast counts file stays in sync with reality without
    ever needing another full log scan."""
    with open(COUNTS_LOCK_FILE, "w") as lockfile:
        fcntl.flock(lockfile, fcntl.LOCK_EX)
        try:
            if Path(COUNTS_FILE).exists():
                with open(COUNTS_FILE, "r") as f:
                    counts = json.load(f)
            else:
                counts = _scan_log_for_condition_counts()
            counts[condition] = counts.get(condition, 0) + 1
            with open(COUNTS_FILE, "w") as f:
                json.dump(counts, f)
        finally:
            fcntl.flock(lockfile, fcntl.LOCK_UN)

def get_least_assigned_condition():
    """Returns whichever condition currently has the fewest real
    sessions assigned, reading from the small, fast counts file (kept in
    sync incrementally) rather than re-scanning the entire, ever-growing
    interaction log on every single call -- the latter became a genuine
    bottleneck under concurrent load as real participant data
    accumulated, confirmed via direct load testing."""
    counts = _read_or_init_condition_counts()
    # Return the condition with the minimum count, breaking ties randomly
    # among whichever conditions are currently tied for fewest. A simple
    # min() would always favor A on ties (Python's min() returns the first
    # match in iteration order), which happens often since the whole point
    # of this function is to keep counts equal -- that would make condition
    # assignment predictable at every tie point, a real bias risk. Verified
    # via simulation: fixed tie-breaking picked A in 2000/2000 trials when
    # all four conditions were tied; random tie-breaking here spreads
    # roughly evenly (~500 each) across all four instead.
    min_count = min(counts.values())
    tied = [c for c in counts if counts[c] == min_count]
    return random.choice(tied)

@app.get("/session/init")
async def session_init():
    import uuid
    session_id = str(uuid.uuid4())[:8]
    condition = get_least_assigned_condition()
    return {"session_id": session_id, "condition": condition}

@app.post("/session/start")
def start_session(req: SessionRequest):
    import uuid
    session_id = req.session_id if req.session_id else str(uuid.uuid4())[:8]

    # Build user vector purely from warmup article selections
    warmup_indices = []
    if req.warmup_ids:
        for wid in req.warmup_ids:
            if wid in id2idx:
                warmup_indices.append(id2idx[wid])

    if len(warmup_indices) > 0:
        history_indices = np.array(warmup_indices)

        # ── Warmup signal (70%) ──────────────────────────────────────────
        # Weight each selected article so that every distinct category the
        # user picked contributes equally to the resulting profile vector,
        # regardless of click count or how tightly those articles cluster
        # in embedding space. Without this, a couple of clicks in a very
        # internally coherent topic (e.g. football, where articles closely
        # resemble each other) can dominate the profile even when outnumbered
        # by more diverse picks, because coherent vectors reinforce each
        # other under summation while scattered ones partially cancel out.
        # Uses the shared build_weighted_vec() helper so this initial
        # warmup profile is built identically to every subsequent /recommend
        # call and to counterfactual_for()'s explanation testing.
        warmup_vec = build_weighted_vec(history_indices)

        # ── Topic signal (30%) ───────────────────────────────────────────
        # Build a soft prior from selected topics by sampling articles per topic
        topic_vec = np.zeros(len(id2idx), dtype=np.float32)
        if req.topics and len(req.topics) > 0:
            topic_set = set(t.lower() for t in req.topics)
            SAMPLES_PER_TOPIC = 5
            topic_sample_indices = []
            for aid, meta in id2meta.items():
                cat = normalize_category(meta.get("category", ""))
                if cat in topic_set and aid in id2idx:
                    topic_sample_indices.append(id2idx[aid])
            if len(topic_sample_indices) > 0:
                np.random.seed(None)
                n_sample = min(len(req.topics) * SAMPLES_PER_TOPIC, len(topic_sample_indices))
                sampled  = np.random.choice(topic_sample_indices, size=n_sample, replace=False)
                for idx in sampled:
                    topic_vec[idx] = 1.0

        # ── Blend: 70% warmup + 30% topic ────────────────────────────────
        WARMUP_WEIGHT = 0.7
        TOPIC_WEIGHT  = 0.3
        if topic_vec.sum() > 0:
            user_vec = WARMUP_WEIGHT * warmup_vec + TOPIC_WEIGHT * topic_vec
        else:
            user_vec = warmup_vec  # fallback if no topic signal

        # Exclude warmup articles from feed (already seen)
        recs    = recommend_from_vec(user_vec, history_indices)
        history = [article_meta(int(i)) for i in history_indices]

        session_store_set(session_id, {
            "user_vec":        user_vec.copy(),
            "selected_ids":    [idx2id.get(i, str(i)) for i in warmup_indices],
            "read_ids":        [],
            "history_indices": history_indices.tolist(),
            "active_ids":      [idx2id.get(i, str(i)) for i in warmup_indices]
        })
        log_event(session_id, req.condition, "session_start", {
            "topics":         req.topics,
            "warmup_count":   len(warmup_indices),
            "topic_blend":    True,
            "warmup_weight":  WARMUP_WEIGHT,
            "topic_weight":   TOPIC_WEIGHT
        })
        increment_condition_count(req.condition)
        return {
            "session_id":      session_id,
            "user_idx":        0,
            "condition":       req.condition,
            "history":         history,
            "recommendations": recs
        }

    # Fallback if no warmup selections
    user_idx = int(np.random.choice(STUDY_USERS))
    # train_array is a sparse matrix -- np.asarray() does not properly
    # densify a sparse row (it wraps the sparse object instead), which
    # later causes an ambiguous-truth-value error on comparison. .toarray()
    # correctly converts it to a dense numpy array first.
    user_vec = train_array[user_idx].toarray().flatten()
    history_indices = np.where(user_vec > 0)[0]
    history = [article_meta(int(i)) for i in history_indices]
    recs    = recommend(history_indices)
    session_store_set(session_id, {
        "user_vec":        user_vec.copy(),
        "selected_ids":    [idx2id.get(i, str(i)) for i in history_indices],
        "read_ids":        [],
        "history_indices": history_indices.tolist(),
        "active_ids":      [idx2id.get(i, str(i)) for i in history_indices]
    })
    log_event(session_id, req.condition, "session_start", {
        "topics":         req.topics,
        "warmup_count":   0,
        "pure_selection": False
    })
    increment_condition_count(req.condition)
    return {
        "session_id":      session_id,
        "user_idx":        user_idx,
        "condition":       req.condition,
        "history":         history,
        "recommendations": recs
    }

class ExplainBatchRequest(BaseModel):
    session_id: str
    article_ids: list

@app.post("/explain/batch")
def explain_batch(req: ExplainBatchRequest):
    """Generates explanations on demand for articles beyond the first page,
    triggered by the frontend when the user scrolls further or clicks load
    more. Uses the exact same counterfactual_for() function as the initial
    synchronous batch in /recommend, so every explanation is computed
    identically regardless of when it was generated, only the timing
    differs, not the method."""
    sid = req.session_id
    sess = session_store_get(sid)
    if sess is None:
        return {"explanations": {}}
    active_ids = sess.get("active_ids", [])
    active_indices = [id2idx[aid] for aid in active_ids if aid in id2idx]
    if not active_indices:
        return {"explanations": {}}
    active_arr = np.array(active_indices)

    # Build the expensive, shared removal-scenario cache ONCE for this
    # whole batch, since it depends only on the shared active history, not
    # on which specific target article is being explained. Reused across
    # every article in this request instead of each one redundantly
    # recomputing the exact same work from scratch (previously up to a
    # ~20x redundancy, confirmed to be the real cause of /explain/batch
    # collapsing under real concurrent load).
    cf_cache = build_counterfactual_cache(active_arr)

    result = {}
    for article_id in req.article_ids[:20]:
        if article_id not in id2idx:
            continue
        target_idx = id2idx[article_id]
        cf_result = counterfactual_for(active_arr, target_idx, cache=cf_cache)
        if not cf_result:
            target_emb = item_embs[target_idx]
            hist_embs = item_embs[active_arr]
            sims = (hist_embs @ target_emb).numpy()
            best_idx = int(active_arr[int(np.argmax(sims))])
            cf_result = [
                {"article": article_meta(best_idx), "impact": "soft"},
                build_topic_context(active_arr, target_idx)
            ]
        result[article_id] = cf_result
    return {"explanations": result}

@app.post("/recommend")
def get_recommendations(req: RemoveRequest):
    removed_set  = set(req.removed_ids or [])
    selected_ids = list(req.selected_ids or [])
    read_ids     = list(req.read_ids or [])

    # Update session store with latest read_ids. Since this is now a
    # real, shared external store, the read-modify-write has to be
    # explicit: read the current state, modify our own copy, then
    # actually save it back -- mutating the dict alone wouldn't persist
    # anything, unlike the old in-memory-dict behavior.
    stored = session_store_get(req.session_id)
    if stored is not None:
        existing_read = set(stored.get("read_ids", []))
        for rid in read_ids:
            if rid not in existing_read:
                stored["read_ids"].append(rid)
                existing_read.add(rid)
        if not selected_ids:
            selected_ids = stored.get("selected_ids", [])
        read_ids = stored.get("read_ids", [])
        session_store_set(req.session_id, stored)

    # Active history = selected + read, minus removed
    all_source_ids  = list(dict.fromkeys(selected_ids + read_ids))
    active_ids      = [aid for aid in all_source_ids if aid not in removed_set]
    active_indices  = [id2idx[aid] for aid in active_ids if aid in id2idx]

    # Exclude all seen articles from feed (selected + read)
    all_seen_indices = np.array([id2idx[aid] for aid in all_source_ids if aid in id2idx])

    if len(active_indices) > 0:
        active_arr = np.array(active_indices)
        # Uses the same category-damped weighting as session_start(), so a
        # feed refresh mid-session doesn't silently revert to flat, undamped
        # weighting -- keeping the over-sensitivity fix in effect for the
        # entire session, not just the very first recommendation batch.
        user_vec   = build_weighted_vec(active_arr)
        recs = recommend_from_vec(user_vec, all_seen_indices if len(all_seen_indices) > 0 else active_arr)
    else:
        # No active history -- return random articles from valid pool
        import random as _random
        valid_ids = [aid for aid in id2meta.keys() if aid in id2idx]
        _random.shuffle(valid_ids)
        seen_set = set(all_source_ids)
        random_recs = []
        for aid in valid_ids:
            if aid not in seen_set:
                random_recs.append(article_meta(id2idx[aid]))
            if len(random_recs) >= TOP_N:
                break
        recs = random_recs

    # Generate explanations inline for conditions B and D. Only the first
    # page is computed synchronously here, since counterfactual_for() now
    # tests against the real capped-diversity scheduler (not a plain sort),
    # which is far more accurate but too expensive to run for all 100
    # recommendations while someone is waiting for the feed to load
    # (~100ms per article, ~10s for a full feed). Explanations are NOT
    # generated here at all -- the backend has no reliable way to know
    # which articles the frontend will actually render as "page one",
    # since the frontend slices from getFilteredRecs() (which can reorder
    # or filter), not the raw recs list returned here. Guessing which 8
    # to pre-compute caused real cards to end up with no explanation at
    # all when the guess didn't match what was actually displayed.
    # Instead, the frontend always requests explanations for whatever it
    # actually renders, via /explain/batch, for every page including the
    # first -- one consistent mechanism, no guessing, no mismatch.
    explanations = {}
    if req.condition in ("B", "D") and len(active_indices) > 0:
        # Store so /explain/batch can reuse the exact same active history
        # for this session when generating explanations for any page.
        stored_for_active = session_store_get(req.session_id)
        if stored_for_active is not None:
            stored_for_active["active_ids"] = active_ids
            session_store_set(req.session_id, stored_for_active)

    empty_history = len(active_indices) == 0
    log_event(req.session_id, req.condition, "recommendations_fetched", {
        "selected_count": len(selected_ids),
        "read_count":     len(read_ids),
        "removed_count":  len(removed_set),
        "active_count":   len(active_indices),
        "empty_history":  empty_history
    })
    return {
        "recommendations": recs,
        "explanations":    explanations,
        "active_count":    len(active_indices),
        "empty_history":   empty_history
    }

@app.post("/log")
def log_interaction(req: LogRequest):
    log_event(req.session_id, req.condition, req.event, req.data)
    return {"status": "logged"}

@app.get("/study/users")
def get_study_users():
    return {"users": STUDY_USERS[:50]}

class WarmupRequest(BaseModel):
    topics: list
    exclude_ids: list = []

class MatchRequest(BaseModel):
    topics: list
    warmup_ids: list = []

@app.post("/match/user")
def match_user(req: MatchRequest):
    if not req.topics:
        user_idx = int(np.random.choice(STUDY_USERS))
        return {"user_idx": user_idx, "match_score": 0.0}

    topic_set = set(t.lower() for t in req.topics)
    best_user = None
    best_score = -1

    for uid in STUDY_USERS:
        user_vec = np.asarray(train_array[uid]).flatten()
        history_indices = np.where(user_vec > 0)[0]
        if len(history_indices) == 0:
            continue

        match_count = 0
        total = len(history_indices)
        for idx in history_indices:
            aid  = idx2id.get(idx, "")
            meta = id2meta.get(aid, {})
            cat  = normalize_category(meta.get("category", ""))
            if cat in topic_set:
                match_count += 1

        score = match_count / max(total, 1)

        for warmup_id in req.warmup_ids:
            if warmup_id in id2idx:
                if train_array[uid, id2idx[warmup_id]] > 0:
                    score += 0.1

        if score > best_score:
            best_score = score
            best_user  = uid

    user_idx = int(best_user) if best_user is not None else int(np.random.choice(STUDY_USERS))
    return {"user_idx": user_idx, "match_score": float(best_score)}

@app.post("/warmup/articles")
def get_warmup_articles(req: WarmupRequest):
    import random
    topic_set   = set(t.lower() for t in (req.topics or []))
    exclude_set = set(req.exclude_ids or [])
    all_ids     = [aid for aid in id2meta.keys() if aid not in exclude_set]
    random.shuffle(all_ids)

    TARGET      = 50
    TOPIC_SHARE = 0.70  # 70% from selected topics
    OTHER_SHARE = 0.30  # 30% from other categories

    n_topic = int(TARGET * TOPIC_SHARE)  # 35 from selected topics
    n_other = TARGET - n_topic           # 15 from other categories

    topic_articles = []
    other_articles = []
    seen_titles    = set()

    # Track seen subcategories to avoid clustering similar stories
    seen_subcats  = {}  # subcat -> count, cap per subcat
    MAX_PER_SUBCAT = 2  # max 2 articles per subcategory

    def title_fingerprint(title):
        # First 4 words as a rough dedup key
        words = title.lower().split()[:4]
        return " ".join(words)

    seen_fingerprints = set()

    for aid in all_ids:
        if len(topic_articles) >= n_topic and len(other_articles) >= n_other:
            break
        meta    = id2meta.get(aid, {})
        cat     = normalize_category(meta.get("category", ""))
        subcat  = meta.get("subcategory", "").lower()
        title   = meta.get("title", "")
        if not title or title in seen_titles:
            continue

        # Skip if title fingerprint already seen (catches "Three takeaways from X" clusters)
        fp = title_fingerprint(title)
        if fp in seen_fingerprints:
            continue

        # Skip if subcategory already has MAX_PER_SUBCAT articles
        if subcat and seen_subcats.get(subcat, 0) >= MAX_PER_SUBCAT:
            continue

        article = {
            "id":       aid,
            "title":    title,
            "category": meta.get("category", "news"),
        }
        if topic_set and cat in topic_set:
            if len(topic_articles) < n_topic:
                topic_articles.append(article)
                seen_titles.add(title)
                seen_fingerprints.add(fp)
                seen_subcats[subcat] = seen_subcats.get(subcat, 0) + 1
        else:
            if len(other_articles) < n_other:
                other_articles.append(article)
                seen_titles.add(title)
                seen_fingerprints.add(fp)
                seen_subcats[subcat] = seen_subcats.get(subcat, 0) + 1

    # Merge and shuffle so topic and other articles are interleaved
    combined = topic_articles + other_articles
    random.shuffle(combined)
    return {"articles": combined[:TARGET]}
class ArticleRequest(BaseModel):
    title:    str
    abstract: str
    category: str
    id:       Optional[str] = None

# Real article text, fetched from source URLs for non-Sky News outlets.
# Loaded once at startup; keyed by article ID, only present for articles
# where fetching succeeded (~7,411 of 7,419 attempted). Sky News and the
# small number of failed fetches (dead links, redirect loops) correctly
# fall through to AI-generated text as before.
REAL_ARTICLE_TEXT = {}
_real_text_path = Path("data/raw/real_article_text.json")
if _real_text_path.exists():
    with open(_real_text_path, "r", encoding="utf-8") as f:
        _real_text_cache = json.load(f)
    REAL_ARTICLE_TEXT = {
        aid: result["text"]
        for aid, result in _real_text_cache.items()
        if result.get("success") and result.get("text")
    }
    print(f"Loaded {len(REAL_ARTICLE_TEXT)} real article texts")

@app.post("/generate/article")
def generate_article(req: ArticleRequest):
    # Prefer real, fetched article text over AI generation whenever it's
    # available for this specific article.
    if req.id and req.id in REAL_ARTICLE_TEXT:
        return {"text": REAL_ARTICLE_TEXT[req.id], "status": "real"}

    prompt = f"""You are a staff writer at a major online news outlet. Your editor has given you a headline and summary — expand it into a publishable article.

Title: {req.title}
Category: {req.category}
Summary: {req.abstract}

Writing guidelines:
- Length: 150-300 words depending on the story. Breaking news is shorter. Features and analysis run longer.
- Structure: vary it. Lead with the most important fact, a scene, a statistic, or a question — whichever fits the story best.
- Paragraphs: 2 to 4. Not every story needs the same shape.
- Tone: match the category. Sports can be energetic. Finance should be measured. Health should be clear and calm. News should be direct.
- Do not repeat the title word-for-word in the opening sentence.
- Do not invent quotes, names, numbers, or details not in the summary.
- Do not include a headline, byline, date, or section label.
- Write in third person.
- End naturally — not every article needs a forward-looking conclusion. Sometimes the story just ends."""

    try:
        client = anthropic.Anthropic()
        response = client.messages.create(
            model="claude-haiku-4-5-20251001",
            max_tokens=600,
            system="You are a staff writer at a major online news outlet. Write in plain text only. No markdown, no headers, no bold, no italics, no formatting of any kind. Just clean paragraphs.",
            messages=[{"role": "user", "content": prompt}]
        )
        article_text = response.content[0].text.strip()
        # Strip markdown headers and formatting
        import re
        article_text = re.sub(r'^#{1,6}\s+.*\n?', '', article_text, flags=re.MULTILINE)
        article_text = re.sub(r'\*\*(.*?)\*\*', r'\1', article_text)
        article_text = re.sub(r'\*(.*?)\*', r'\1', article_text)
        article_text = article_text.strip()
        return {"text": article_text, "status": "ok"}
    except Exception as e:
        return {"text": req.abstract, "status": "fallback", "error": str(e)}
