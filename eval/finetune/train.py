"""Fine-tune EmbeddingGemma on (question -> passage) pairs from eval/finetune/pairs.R.

    .venv/bin/python eval/finetune/train.py [--epochs 2] [--batch 64] [--lr 2e-5]

The texts already carry the prefixes the app embeds with, so the model's
own prompts are switched off. Each passage has three questions, so batches
never hold the same passage twice: otherwise a question's own passage would
also count as a wrong answer. Validation searches all 3,000 pilot passages
with the 900 held-out questions before training, during it, and at the end;
the best checkpoint is kept in data/models/embeddinggemma-apl.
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
OUT = ROOT / "data" / "models" / "embeddinggemma-apl"

p = argparse.ArgumentParser()
p.add_argument("--base", default="google/embeddinggemma-300m")
p.add_argument("--epochs", type=float, default=2)
p.add_argument("--batch", type=int, default=64)
p.add_argument("--mini", type=int, default=8)
p.add_argument("--lr", type=float, default=2e-5)
p.add_argument("--max-len", type=int, default=640)
p.add_argument("--limit", type=int, default=0, help="train on this many pairs only (a smoke test)")
a = p.parse_args()

read = lambda f: [json.loads(l) for l in open(DATA / f)]
train, val, corpus = read("train.jsonl"), read("val.jsonl"), read("val_corpus.jsonl")
if a.limit:
    train = train[: a.limit]

device = "mps" if torch.backends.mps.is_available() else "cpu"
model = SentenceTransformer(a.base, device=device, model_kwargs={"torch_dtype": torch.float32})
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
    json.dump({"base": a.base, "pairs": len(train), "epochs": a.epochs, "batch": a.batch, "lr": a.lr,
               "max_len": a.max_len, "before": before, "after": after},
              open(OUT / "final" / "training.json", "w"), indent=1)
    print("saved", OUT / "final")
