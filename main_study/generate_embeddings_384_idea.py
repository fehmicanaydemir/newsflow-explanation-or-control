import json
import pandas as pd
from sentence_transformers import SentenceTransformer

OUT_CSV       = "data/raw/idea_embeddings_384.csv"
ARTICLES_JSON = "/Users/Fehmican/Desktop/JADS/Research in Action/informfully-datasets/IDEA/dataset/articles.json"
BATCH_SIZE    = 512

print("Loading articles.json...")
with open(ARTICLES_JSON, encoding="utf-8", errors="replace") as f:
    articles_raw = json.load(f)

news = pd.DataFrame(articles_raw)

# Dedup pass 1: same articleId appearing twice (once flagged, once "none").
news["flag_priority"] = (news["flag"] != "none").astype(int)
news = news.sort_values(["flag_priority", "datePublished"], ascending=[False, True])
news = news.drop_duplicates(subset="articleId", keep="first")
print(f"After articleId dedup: {len(news)} unique articles")

# Dedup pass 2: same story re-scraped under a different articleId, identified
# by exact normalized title match. Keeps the flagged version if one exists,
# otherwise the earliest-published copy.
news["title_norm"] = news["title"].str.strip().str.lower()
news = news.sort_values(["flag_priority", "datePublished"], ascending=[False, True])
news = news.drop_duplicates(subset="title_norm", keep="first")
print(f"After title dedup: {len(news)} unique articles")

news = news[["articleId", "title", "lead"]].copy()
news["lead"] = news["lead"].fillna("")
news["text"] = news["title"].fillna("") + " " + news["lead"]

all_articles = news[
    news.title.notna() &
    (news.title.str.strip().str.len() > 10) &
    news.lead.notna() &
    (news.lead.str.strip().str.len() > 5)
].copy()
print(f"Articles to embed: {len(all_articles)}")

print("Loading model: all-MiniLM-L6-v2 (384d)...")
model = SentenceTransformer("sentence-transformers/all-MiniLM-L6-v2")

with open(OUT_CSV, "w") as f:
    f.write("SOURCE_SHORT_ARTICLE_ID,embedding\n")

texts  = all_articles["text"].tolist()
ids    = all_articles["articleId"].tolist()
written = 0

with open(OUT_CSV, "a") as f:
    for i in range(0, len(texts), BATCH_SIZE):
        batch_texts = texts[i:i+BATCH_SIZE]
        batch_ids   = ids[i:i+BATCH_SIZE]
        embeddings  = model.encode(batch_texts, batch_size=128,
                                   show_progress_bar=False, convert_to_numpy=True)
        for aid, emb in zip(batch_ids, embeddings):
            f.write(f'{aid},"{emb.tolist()}"\n')
        written += len(batch_ids)
        print(f"  {written}/{len(texts)} ({100*written//len(texts)}%)", flush=True)

print(f"Done. {written} articles written to {OUT_CSV}")
