"""
idea_loader.py — IDEA data loader for the News Recommender API
Mirrors load_with_cache() from api.py, but sources from IDEA's articles.json / views.json
instead of MIND's news.tsv / mind_views.csv.
"""

import json
import hashlib
import os
import pickle
import ast
import numpy as np
import pandas as pd
import torch
from scipy.sparse import csr_matrix

# Relative path, so this works identically on any machine (local dev or
# server), as long as the dataset folder sits alongside this repo's parent
# directory in the same layout used during development.
import os
_THIS_DIR = os.path.dirname(os.path.abspath(__file__))
_REPO_ROOT = os.path.dirname(_THIS_DIR)
ARTICLES_JSON = os.path.join(_REPO_ROOT, "idea-dataset", "articles.json")
VIEWS_JSON    = os.path.join(_REPO_ROOT, "idea-dataset", "views.json")
EMB_CSV       = "data/raw/idea_embeddings_384.csv"
CACHE_FILE    = "data/processed/idea_api_cache.pkl"


def _cache_key():
    h = hashlib.md5()
    for f in [EMB_CSV, VIEWS_JSON, ARTICLES_JSON]:
        if os.path.exists(f):
            h.update(str(os.path.getmtime(f)).encode())
            h.update(str(os.path.getsize(f)).encode())
    return h.hexdigest()


def _load_articles_dedup():
    with open(ARTICLES_JSON, encoding="utf-8", errors="replace") as f:
        articles_raw = json.load(f)
    df = pd.DataFrame(articles_raw)
    df["flag_priority"] = (df["flag"] != "none").astype(int)

    # Dedup pass 1: same articleId appearing twice (once flagged, once "none").
    df = df.sort_values(["flag_priority", "datePublished"], ascending=[False, True])
    df = df.drop_duplicates(subset="articleId", keep="first")

    # Dedup pass 2: same story re-scraped under a different articleId,
    # identified by exact normalized title match.
    df["title_norm"] = df["title"].str.strip().str.lower()
    df = df.sort_values(["flag_priority", "datePublished"], ascending=[False, True])
    df = df.drop_duplicates(subset="title_norm", keep="first")

    return df


def load_idea_with_cache():
    key = _cache_key()
    if os.path.exists(CACHE_FILE):
        print("Checking IDEA cache...", flush=True)
        with open(CACHE_FILE, "rb") as f:
            cached = pickle.load(f)
        if cached.get("key") == key:
            print("Cache hit -- loading from disk (fast startup)", flush=True)
            return (cached["train_array"], cached["item_embs"],
                    cached["id2idx"], cached["idx2id"], cached["id2meta"])
        print("Cache stale -- reloading", flush=True)
    else:
        print("No cache -- building from source files (one-time)", flush=True)

    print("  Step 1/3: Reading embeddings CSV...", flush=True)
    emb_df = pd.read_csv(EMB_CSV)
    emb_df.columns = [c.strip() for c in emb_df.columns]

    print("  Step 2/3: Parsing embeddings...", flush=True)
    id2idx, idx2id, emb_list = {}, {}, []
    for i, row in enumerate(emb_df.itertuples(index=False)):
        aid = str(row.SOURCE_SHORT_ARTICLE_ID)
        emb = np.array(ast.literal_eval(str(row.embedding)), dtype=np.float32)
        id2idx[aid] = i
        idx2id[i] = aid
        emb_list.append(emb)
    item_embs = torch.tensor(np.stack(emb_list), dtype=torch.float32)
    n_items = len(id2idx)
    print(f"  Loaded {n_items} article embeddings, dim={item_embs.shape[1]}", flush=True)

    print("  Building article metadata...", flush=True)
    articles_df = _load_articles_dedup()
    id2meta = {}
    for row in articles_df.itertuples(index=False):
        aid = str(row.articleId)
        title = (row.title or "").strip()
        lead = (row.lead or "").strip()
        if not title:
            continue
        subcats = row.subCategories if isinstance(row.subCategories, list) else []
        id2meta[aid] = {
            "title": title,
            "category": (row.primaryCategory or "").strip(),
            "subcategory": ", ".join(
                s for s in subcats
                if s and s.strip().lower() not in ("none", "test")
            ),
            "abstract": lead[:200],
            "outlet": (row.outlet or "").strip(),
            "image": row.image if pd.notna(row.image) else "",
            "url": row.url if pd.notna(row.url) else "",
            "datePublished": row.datePublished if pd.notna(row.datePublished) else "",
        }
    print(f"  Articles with metadata: {len(id2meta)}", flush=True)

    print("  Step 3/3: Building interaction matrix from views.json...", flush=True)
    with open(VIEWS_JSON, encoding="utf-8", errors="replace") as f:
        views_raw = json.load(f)
    article_views = [v for v in views_raw if v.get("page") == "Article" and v.get("articleId")]
    users = sorted(set(v["informfully_id"] for v in article_views))
    u2idx = {u: i for i, u in enumerate(users)}
    n_users = len(u2idx)

    rows, cols = [], []
    for v in article_views:
        uid = v["informfully_id"]
        aid = v["articleId"]
        if uid in u2idx and aid in id2idx:
            rows.append(u2idx[uid])
            cols.append(id2idx[aid])
    print(f"  Interaction matrix: {n_users} users x {n_items} items, {len(rows)} interactions", flush=True)

    data = np.ones(len(rows), dtype=np.float32)
    train_array = csr_matrix((data, (rows, cols)), shape=(n_users, n_items), dtype=np.float32)

    print("Saving cache...", flush=True)
    os.makedirs("data/processed", exist_ok=True)
    with open(CACHE_FILE, "wb") as f:
        pickle.dump({
            "key": key, "train_array": train_array, "item_embs": item_embs,
            "id2idx": id2idx, "idx2id": idx2id, "id2meta": id2meta
        }, f, protocol=4)
    print("Cache saved.", flush=True)

    return train_array, item_embs, id2idx, idx2id, id2meta
