"""Compare embedding models on the held-out questions from eval/finetune/pairs.R.

    .venv/bin/python eval/finetune/compare.py [extra model dirs...]

Each of the 900 held-out questions searches all 3,000 pilot passages, its
own passage among them; none of those 300 passages was trained on. The two
models the app searches with today are asked through Ollama with the
prefixes the app uses, so they score as they search; local model folders
are run with sentence-transformers. Reported: the question's own passage
first, in the first ten, MRR@10, and the right letter first (any page of the
letter the passage is from).
"""
import json, pathlib, sys, time, urllib.request
import numpy as np

ROOT = pathlib.Path(__file__).resolve().parents[2]
DATA = ROOT / "data" / "experiments" / "finetune"
read = lambda f: [json.loads(l) for l in open(DATA / f)]
val, corpus = read("val.jsonl"), read("val_corpus.jsonl")
ids = [r["chunk_id"] for r in corpus]
letters = np.array([r["letter"] for r in corpus])
want = np.array([ids.index(r["chunk_id"]) for r in val])
want_letter = np.array([r["letter"] for r in val])

GEMMA = ("task: search result | query: ", "title: none | text: ")
MODELS = [("nomic-embed-text (main lane)", "ollama", "nomic-embed-text", ("", "")),
          ("EmbeddingGemma (second lane)", "ollama", "embeddinggemma-2:270m-nvfp4-text", GEMMA),
          ("all-MiniLM-L6-v2", "st", str(ROOT / "data/models/minilm-base"), ("", "")),
          ("all-MiniLM-L6-v2, tuned", "st", str(ROOT / "data/models/all-minilm-l6-v2-apl/final"), ("", ""))]
MODELS += [(pathlib.Path(p).name, "st", p, ("", "")) for p in sys.argv[1:]]


def ollama(model, texts, batch=32):
    out = []
    for i in range(0, len(texts), batch):
        body = json.dumps({"model": model, "input": texts[i:i + batch], "truncate": True, "keep_alive": "10m"}).encode()
        req = urllib.request.Request("http://localhost:11434/api/embed", body, {"Content-Type": "application/json"})
        out += json.load(urllib.request.urlopen(req, timeout=600))["embeddings"]
    return np.array(out, dtype=np.float32)


def vectors(kind, model, qp, dp):
    cache = DATA / f"vec_{model.replace('/', '_').replace(':', '_')}.npz"
    if kind == "ollama" and cache.exists():
        z = np.load(cache)
        return z["q"], z["d"]
    q_txt, d_txt = [qp + r["query"] for r in val], [dp + r["positive"] for r in corpus]
    if kind == "ollama":
        q, d = ollama(model, q_txt), ollama(model, d_txt)
        np.savez(cache, q=q, d=d)
    else:
        from sentence_transformers import SentenceTransformer
        m = SentenceTransformer(model, device="mps")
        m.max_seq_length = 512
        q = m.encode(q_txt, batch_size=64, convert_to_numpy=True)
        d = m.encode(d_txt, batch_size=32, convert_to_numpy=True)
    return q, d


unit = lambda x: x / np.linalg.norm(x, axis=1, keepdims=True)
print(f"{len(val)} held-out questions, {len(corpus)} passages to search\n")
print(f"{'model':32} {'passage first':>13} {'in top 10':>9} {'MRR@10':>7} {'letter first':>12} {'secs':>5}")
for name, kind, model, (qp, dp) in MODELS:
    if kind == "st" and not pathlib.Path(model).exists():
        continue
    t0 = time.time()
    q, d = vectors(kind, model, qp, dp)
    s = unit(q) @ unit(d).T
    order = np.argsort(-s, axis=1)[:, :10]
    hit = order == want[:, None]
    rank = np.where(hit.any(1), hit.argmax(1) + 1, 0)
    mrr = np.where(rank > 0, 1 / np.maximum(rank, 1), 0).mean()
    print(f"{name:32} {np.mean(rank == 1):13.3f} {np.mean(rank > 0):9.3f} {mrr:7.3f} "
          f"{np.mean(letters[order[:, 0]] == want_letter):12.3f} {time.time() - t0:5.0f}", flush=True)
