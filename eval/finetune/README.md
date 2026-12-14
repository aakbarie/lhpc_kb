# Fine-tuning a tiny embedding model on generated questions

The generated questions (`eval/expansion`) are used here as training pairs: each question with the passage it was written from. They tune all-MiniLM-L6-v2, a 22M-parameter embedder, to how staff ask about these letters. Search keeps its speed because the tuned model is as small as before; only its vectors know the domain better.

| Step | Command |
|---|---|
| Pairs: 8,100 to train on, 900 held-out questions on 300 other passages | `Rscript eval/finetune/pairs.R` |
| Train: 3 epochs, in-batch negatives, never one passage twice in a batch, about 25 min on an M4 | `.venv/bin/python eval/finetune/train.py --mini 8` |
| Compare with the models search uses, on the held-out questions | `.venv/bin/python eval/finetune/compare.py` |
| Convert to GGUF (llama.cpp's converter, in `data/tools/llama.cpp`) | `.venv/bin/python data/tools/llama.cpp/convert_hf_to_gguf.py data/models/all-minilm-l6-v2-apl/final --outfile data/models/apl-minilm.gguf --outtype f16` |
| Load into Ollama (46 MB; a Modelfile of `FROM ./apl-minilm.gguf` and `PARAMETER num_ctx 512`) | `cd data/models && ollama create apl-minilm -f Modelfile.apl-minilm` |
| Build lanes over all 12,118 passages, 1.4 min each | `Rscript scripts/embed_experiment.R minilm-apl apl-minilm` |
| Score the app's own search | `Rscript eval/run_eval.R --set hard` |

The pairs come from the Fable pilot: 3,000 passages with three questions each. None of these passages is on a page the harder set's questions were written from. Python tools live in `.venv/` (`torch`, `sentence-transformers`); models and lanes live in `data/models/` and `data/experiments/`, which git does not track.

Ollama's vectors for the converted models match the training library's (cosine 1.0000 on 50 questions and 50 whole passages each), and the eval gives the same numbers through Ollama as through `serve.py`, a stand-in that answers Ollama's `/api/embed` straight from the model folders. `serve.py` is kept for scoring a model before it is converted.

`--mini 8` matters on a 16 GB Mac. With mini-batches of 32 at 512 tokens, attention needs several GB and the machine swaps (9 GB of swap, minutes per step). The mini-batch size changes memory use only, not the loss. MPS also needs eager attention, because PyTorch's fused attention on MPS cannot apply dropout.

## Results, 2026-12-14

**Held-out questions.** 900 questions searched against all 3,000 pilot passages. Their own 300 passages were never trained on. These questions come from the same writer as the training pairs, so this table favours the tuned model.

| Model | Size | Own passage first | In first 10 | MRR@10 | Right letter first |
|---|---|---|---|---|---|
| nomic-embed-text (main lane) | 137M | 0.202 | 0.598 | 0.317 | 0.440 |
| EmbeddingGemma (second lane) | 300M | 0.289 | 0.710 | 0.419 | 0.504 |
| all-MiniLM-L6-v2 | 22M | 0.150 | 0.488 | 0.248 | 0.358 |
| all-MiniLM-L6-v2, tuned | 22M | **0.394** | **0.843** | **0.536** | **0.624** |

**The app's search on the harder set.** 102 questions, every search stage on, nothing from these questions' pages in training.

| Configuration | First | Top 3 | Top 8 | MRR |
|---|---|---|---|---|
| Shipped (nomic + EmbeddingGemma + words) | 0.63 | 0.80 | 0.88 | 0.73 |
| + MiniLM, untouched | 0.59 | 0.79 | 0.88 | 0.70 |
| MiniLM, untouched, in place of EmbeddingGemma | 0.56 | 0.75 | 0.85 | 0.66 |
| + MiniLM tuned | **0.68** | **0.83** | **0.92** | **0.77** |
| MiniLM tuned in place of EmbeddingGemma | 0.66 | 0.81 | 0.92 | 0.76 |
| MiniLM tuned alone, no other model (a host with no model server) | 0.57 | 0.82 | 0.92 | 0.70 |
| Words only, no embeddings | 0.44 | 0.60 | 0.72 | 0.54 |

With the tuned MiniLM alone, the best passage's cosine distance runs higher (median 0.50 against 0.33 with nomic first), so the 0.42 "nothing matched well" threshold, set for nomic, would flag 85 of 110 questions. A host that uses it alone needs its own threshold.

Question by question against the shipped search:

- **MiniLM tuned as a third lane:** 8 more questions found first and 3 fewer; 4 more in the first eight and none lost.
- **MiniLM tuned in place of EmbeddingGemma:** 12 more first and 9 fewer; 5 more in the first eight and 1 lost.

The standard set stays at 0.95 / 0.96 / 0.96 / 0.97 in every configuration except the untouched MiniLM in place of EmbeddingGemma, which falls to 0.93.

**Caveat.** The harder set was also written by Claude subagents, from other pages, so a shared writing style may account for part of the gain. On 102 questions, 8 gained against 3 lost is consistent but not yet conclusive. Reviewed questions from real users (`eval/reviewed`) are the test that settles it.

**Speed.** Timed on the harder set with quotes on, the question-vector cache cleared before every question, and models warm:

| Setup | Median | p90 | Max |
|---|---|---|---|
| Shipped | 73 ms | 81 ms | 89 ms |
| + MiniLM tuned | 79 ms | 88 ms | 104 ms |
| MiniLM tuned in place of EmbeddingGemma | **59 ms** | **65 ms** | **71 ms** |

Embedding one question takes a median 5.6 ms with the tuned MiniLM, against 19.3 ms for EmbeddingGemma and 14.2 ms for nomic-embed-text. The tuned lane is 384 dimensions, half of EmbeddingGemma's 768, and its model is 46 MB against 378 MB.

This Ollama imports safetensors only through MLX, which does not take BERT models; that is why the model goes through GGUF.
