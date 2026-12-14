"""Fine-tune an embedding model on (question -> passage) pairs from eval/finetune/pairs.R.

    .venv/bin/python eval/finetune/train.py [--base MODEL] [--epochs 3] [--batch 128] [--lr 5e-5]

The default is all-MiniLM-L6-v2 (22M parameters). Questions and passages
get the prefixes the model is searched with in the app (none for MiniLM;
EmbeddingGemma's are in PREFIXES), and the model's own prompts are off. Each passage has three questions, so batches
never hold the same passage twice: otherwise a question's own passage would
also count as a wrong answer. Validation searches all 3,000 pilot passages
with the 900 held-out questions before training, during it, and at the end;
the best checkpoint is kept in data/models/<model>-apl/final.
"""
import argparse, json, os, pathlib, time

os.environ.setdefault("PYTORCH_ENABLE_MPS_FALLBACK", "1")
import torch
from datasets import Dataset
from sentence_transformers import (SentenceTransformer, SentenceTransformerTrainer,
                                   SentenceTransformerTrainingArguments)
from sentence_transformers.evaluation import InformationRetrievalEvaluator
from sentence_transformers.losses import CachedMultipleNegativesRankingLoss
from sentence_transformers.training_args import BatchSamplers

ROOT = pathlib.Path(__file__).resolve().parents[2]
DATA = ROOT / "data" / "experiments" / "finetune"
# The prefixes each model is searched with (LANE_SPECS in R/lanes.R).
PREFIXES = {"google/embeddinggemma-300m": ("task: search result | query: ", "title: none | text: ")}

p = argparse.ArgumentParser()
p.add_argument("--base", default="sentence-transformers/all-MiniLM-L6-v2")
p.add_argument("--epochs", type=float, default=3)
p.add_argument("--batch", type=int, default=128)
p.add_argument("--mini", type=int, default=32)
p.add_argument("--lr", type=float, default=5e-5)
p.add_argument("--max-len", type=int, default=512)
p.add_argument("--out", default=None, help="default data/models/<model>-apl")
p.add_argument("--limit", type=int, default=0, help="train on this many pairs only (a smoke test)")
a = p.parse_args()

OUT = pathlib.Path(a.out) if a.out else ROOT / "data" / "models" / (a.base.rstrip("/").split("/")[-1].lower() + "-apl")
qp, dp = PREFIXES.get(a.base, ("", ""))
read = lambda f: [json.loads(l) for l in open(DATA / f)]
train, val, corpus = read("train.jsonl"), read("val.jsonl"), read("val_corpus.jsonl")
for r in train + val:
    r["query"], r["positive"] = qp + r["query"], dp + r["positive"]
for r in corpus:
    r["positive"] = dp + r["positive"]
if a.limit:
    train = train[: a.limit]

device = "mps" if torch.backends.mps.is_available() else "cpu"
model = SentenceTransformer(a.base, device=device, model_kwargs={"torch_dtype": torch.float32, "attn_implementation": "eager"})
model.default_prompt_name = None
model.max_seq_length = a.max_len

evaluator = InformationRetrievalEvaluator(
    queries={str(i): r["query"] for i, r in enumerate(val)},
    corpus={str(r["chunk_id"]): r["positive"] for r in corpus},
    relevant_docs={str(i): {str(r["chunk_id"])} for i, r in enumerate(val)},
    name="val", accuracy_at_k=[1, 3, 10], precision_recall_at_k=[10], mrr_at_k=[10],
    ndcg_at_k=[10], map_at_k=[10], batch_size=16, show_progress_bar=False)

t0 = time.time()
before = evaluator(model)
print(f"before: acc@1 {before['val_cosine_accuracy@1']:.3f}  acc@10 {before['val_cosine_accuracy@10']:.3f}  "
      f"mrr@10 {before['val_cosine_mrr@10']:.3f}  ({time.time() - t0:.0f} s)", flush=True)

ds = Dataset.from_list([{"anchor": r["query"], "positive": r["positive"]} for r in train])
steps = max(1, int(len(ds) / a.batch * a.epochs))
args = SentenceTransformerTrainingArguments(
    output_dir=str(OUT / "checkpoints"), num_train_epochs=a.epochs,
    per_device_train_batch_size=a.batch, learning_rate=a.lr, warmup_ratio=0.1,
    batch_sampler=BatchSamplers.NO_DUPLICATES, seed=20261214,
    eval_strategy="steps", eval_steps=max(1, steps // 6), save_strategy="steps",
    save_steps=max(1, steps // 6), save_total_limit=2, load_best_model_at_end=True,
    metric_for_best_model="eval_val_cosine_mrr@10", greater_is_better=True,
    logging_steps=max(1, steps // 20), report_to=[], dataloader_pin_memory=False)
loss = CachedMultipleNegativesRankingLoss(model, mini_batch_size=a.mini)
SentenceTransformerTrainer(model=model, args=args, train_dataset=ds, loss=loss, evaluator=evaluator).train()

after = evaluator(model)
print(f"after:  acc@1 {after['val_cosine_accuracy@1']:.3f}  acc@10 {after['val_cosine_accuracy@10']:.3f}  "
      f"mrr@10 {after['val_cosine_mrr@10']:.3f}  ({(time.time() - t0) / 60:.1f} min in all)", flush=True)
if not a.limit:
    model.save(str(OUT / "final"))
    json.dump({"base": a.base, "query_prefix": qp, "doc_prefix": dp, "pairs": len(train), "epochs": a.epochs, "batch": a.batch, "lr": a.lr,
               "max_len": a.max_len, "before": before, "after": after},
              open(OUT / "final" / "training.json", "w"), indent=1)
    print("saved", OUT / "final")
