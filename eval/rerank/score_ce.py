"""Score candidate passages with a cross-encoder reranker.

    python eval/rerank/score_ce.py <candidates.csv> <model> <out.csv> [max_len]

<model> is a Hugging Face model id already in the local cache, or a local
folder (a fine-tuned model). Nothing is downloaded: the model is loaded with
local_files_only. Writes qid, doc_id, chunk_id, score (the model's logit for
"relevant"), one row per candidate, and prints the time taken per question.
"""
import csv
import sys
import time

# Make scipy and sklearn look absent: transformers imports them when present,
# and a broken binary build of either stops it loading, though a reranker
# needs neither. A None entry makes importlib.util.find_spec return None.
for _m in ("scipy", "sklearn"):
    sys.modules.setdefault(_m, None)

import torch  # noqa: E402
from transformers import AutoModelForSequenceClassification, AutoTokenizer  # noqa: E402

csv.field_size_limit(10**8)
src, model_id, out = sys.argv[1], sys.argv[2], sys.argv[3]
max_len = int(sys.argv[4]) if len(sys.argv) > 4 else 512

tok = AutoTokenizer.from_pretrained(model_id, local_files_only=True)
model = AutoModelForSequenceClassification.from_pretrained(model_id, local_files_only=True).eval()
torch.set_num_threads(4)

rows = list(csv.DictReader(open(src, newline="", encoding="utf-8")))
by_q = {}
for r in rows:
    by_q.setdefault(r["qid"], []).append(r)

t0 = time.time()
with open(out, "w", newline="", encoding="utf-8") as f, torch.inference_mode():
    w = csv.writer(f)
    w.writerow(["qid", "doc_id", "chunk_id", "score"])
    for qid, rs in by_q.items():
        q = rs[0]["question"]
        for i in range(0, len(rs), 32):
            batch = rs[i:i + 32]
            enc = tok([q] * len(batch), [r["text"] or "" for r in batch], truncation="only_second",
                      max_length=max_len, padding=True, return_tensors="pt")
            logits = model(**enc).logits
            s = logits[:, 0] if logits.shape[1] == 1 else logits[:, 1] - logits[:, 0]
            for r, v in zip(batch, s.tolist()):
                w.writerow([qid, r["doc_id"], r["chunk_id"], f"{v:.5f}"])
elapsed = time.time() - t0
print(f"{len(rows)} pairs, {len(by_q)} questions, {elapsed:.1f} s "
      f"({1000 * elapsed / len(by_q):.0f} ms per question of ~{len(rows) // len(by_q)} passages)")
