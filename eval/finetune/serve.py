"""Serve local sentence-transformers models on Ollama's /api/embed, for evaluation.

    .venv/bin/python eval/finetune/serve.py [--port 11435]
    KB_OLLAMA_URL=http://localhost:11435 Rscript eval/run_eval.R hard

Answers /api/embed for the names in MODELS from the model folders on disk,
normalized as Ollama returns them, and passes every other request through
to Ollama unchanged, so the main lane and EmbeddingGemma still come from
Ollama. This lets the app's own search and eval use a tuned model before it
is converted for Ollama; it is not meant for serving the app.
"""
import argparse, json, pathlib, urllib.request
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

from sentence_transformers import SentenceTransformer

ROOT = pathlib.Path(__file__).resolve().parents[2]
MODELS = {"apl-minilm-base": ROOT / "data/models/minilm-base",
          "apl-minilm": ROOT / "data/models/all-minilm-l6-v2-apl/final"}
UPSTREAM = "http://localhost:11434"
loaded = {}


def model(name):
    if name not in loaded:
        m = SentenceTransformer(str(MODELS[name]), device="cpu")
        m.max_seq_length = 512
        loaded[name] = m
    return loaded[name]


class H(BaseHTTPRequestHandler):
    def log_message(self, *a):
        pass

    def reply(self, code, body, ctype="application/json"):
        self.send_response(code)
        self.send_header("Content-Type", ctype)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def proxy(self, body=None):
        req = urllib.request.Request(UPSTREAM + self.path, body, {"Content-Type": "application/json"},
                                     method=self.command)
        try:
            with urllib.request.urlopen(req, timeout=600) as r:
                self.reply(r.status, r.read(), r.headers.get("Content-Type", "application/json"))
        except urllib.error.HTTPError as e:
            self.reply(e.code, e.read())

    def do_GET(self):
        self.proxy()

    def do_POST(self):
        body = self.rfile.read(int(self.headers.get("Content-Length", 0)))
        if self.path == "/api/embed":
            req = json.loads(body)
            if req.get("model") in MODELS:
                x = req["input"] if isinstance(req["input"], list) else [req["input"]]
                v = model(req["model"]).encode(x, batch_size=32, normalize_embeddings=True)
                return self.reply(200, json.dumps({"model": req["model"], "embeddings": v.tolist()}).encode())
        self.proxy(body)


p = argparse.ArgumentParser()
p.add_argument("--port", type=int, default=11435)
a = p.parse_args()
print(f"embedding {', '.join(MODELS)} here, everything else from {UPSTREAM}; port {a.port}", flush=True)
ThreadingHTTPServer(("127.0.0.1", a.port), H).serve_forever()
