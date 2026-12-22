"""BERTimbau com ajuste fino, nos MESMOS 5 folds dos demais metodos (requer GPU; ex.: Google Colab).
Uso:  python python/bertimbau_cv.py --corpus RePro
Le    dados/processados/<corpus>_folds.csv   (gerado por R/02_preparar_corpora.R)
Grava resultados/predicoes/<corpus>_bertimbau.csv -> depois rode R/06_inferencia.R e R/07_figuras_tabelas.R
"""
import argparse, os, random
import numpy as np, pandas as pd, torch
from sklearn.metrics import f1_score
from transformers import AutoModelForSequenceClassification, AutoTokenizer, get_linear_schedule_with_warmup

p = argparse.ArgumentParser()
p.add_argument("--corpus", required=True, choices=["RePro", "Olist", "TweetSentBR"])
p.add_argument("--modelo", default="neuralmind/bert-base-portuguese-cased")
p.add_argument("--epocas", type=int, default=3); p.add_argument("--lr", type=float, default=2e-5)
p.add_argument("--lote", type=int, default=32);  p.add_argument("--max_len", type=int, default=128)
p.add_argument("--semente", type=int, default=20260807)
a = p.parse_args()
dev = "cuda" if torch.cuda.is_available() else "cpu"
if dev == "cpu": print("AVISO: sem GPU o treino e muito lento.")

d = pd.read_csv(f"dados/processados/{a.corpus}_folds.csv"); d["y"] = d.rotulo + 1
tok = AutoTokenizer.from_pretrained(a.modelo, do_lower_case=False)

def lotes(ix, embaralhar):
    ix = np.random.permutation(ix) if embaralhar else ix
    for i in range(0, len(ix), a.lote):
        j = ix[i:i + a.lote]
        e = tok(d.texto.iloc[j].astype(str).tolist(), padding=True, truncation=True, max_length=a.max_len, return_tensors="pt")
        yield j, {k: v.to(dev) for k, v in e.items()}

pred = np.full(len(d), -9)
for f in sorted(d.fold.unique()):
    for s in (random.seed, np.random.seed, torch.manual_seed): s(a.semente + int(f))
    tr, te = np.where(d.fold != f)[0], np.where(d.fold == f)[0]
    m = AutoModelForSequenceClassification.from_pretrained(a.modelo, num_labels=3).to(dev)
    opt = torch.optim.AdamW(m.parameters(), lr=a.lr, weight_decay=0.01)
    n = a.epocas * int(np.ceil(len(tr) / a.lote)); sch = get_linear_schedule_with_warmup(opt, n // 10, n)
    m.train()
    for ep in range(a.epocas):
        for j, e in lotes(tr, True):
            perda = m(**e, labels=torch.tensor(d.y.values[j]).to(dev)).loss
            perda.backward(); torch.nn.utils.clip_grad_norm_(m.parameters(), 1.0)
            opt.step(); sch.step(); opt.zero_grad()
    m.eval()
    with torch.no_grad():
        for j, e in lotes(te, False): pred[j] = m(**e).logits.argmax(-1).cpu().numpy()
    print(a.corpus, "fold", f, "macro-F1", round(f1_score(d.y.values[te], pred[te], average="macro"), 3), flush=True)
    del m; torch.cuda.empty_cache()
assert (pred >= 0).all()
os.makedirs("resultados/predicoes", exist_ok=True)
pd.DataFrame({"id": d.id, "pred": pred - 1}).to_csv(f"resultados/predicoes/{a.corpus}_bertimbau.csv", index=False)
print("macro-F1 geral:", f1_score(d.y, pred, average="macro"))
