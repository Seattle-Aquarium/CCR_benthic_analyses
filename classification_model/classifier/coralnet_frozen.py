"""
Frozen CoralNet efficientnet-b0 + a small trainable head.

An alternative to stage 3 for one question: do features CoralNet learned from
millions of reef annotations, left untouched, beat a YOLO fine-tuned on our
own patches? The backbone never updates. Only the head -- the last step, from
1,280 numbers describing a patch to one of our labels -- is trained.

Because the backbone is frozen, each patch only has to go through it once per
augmented view. The features are kept and heads are trained on those, which
takes seconds rather than hours.

Everything is chosen on ``val/``. The held-out set is scored once, by the
chosen head, and written through stage 4's own report code, so stage 5 reads
the run like any other.

    python -m classifier.coralnet_frozen --weights efficientnet_b0_ver1.pt \
        --data <dataset> --holdout <held-out> --out <models root>/<run name>
"""

from __future__ import annotations

import argparse
import json
import time
from concurrent.futures import ThreadPoolExecutor
from datetime import datetime
from pathlib import Path

import cv2
import numpy as np
import pandas as pd
import torch
import torch.nn as nn
import torch.nn.functional as F

from . import imaging
from .fsutil import list_class_images

SIZE = 224          # CoralNet's own patch size, and ours
IMAGENET_MEAN = (0.485, 0.456, 0.406)
IMAGENET_STD = (0.229, 0.224, 0.225)

#: How to run the same weights: (network, normalise input). ``coralnet`` is the
#: network CoralNet trained, with its TensorFlow-style padding. ``toolbox`` is
#: the torchvision network converted.pt uses. Neither normalises: with ImageNet
#: normalisation this checkpoint's features blow up (from under 10 to over
#: 20,000), so the ``_norm`` variants are here only to show that.
VARIANTS = {"coralnet": ("timm", False), "toolbox": ("tv", False),
            "coralnet_norm": ("timm", True), "toolbox_norm": ("tv", True)}


# --------------------------------------------------------------------------
#  Backbone
# --------------------------------------------------------------------------

def load_checkpoint(path: str | Path) -> dict:
    """The CoralNet state dict, without letting the file run arbitrary code."""
    scalar = np._core.multiarray.scalar
    allow = [(scalar, "numpy.core.multiarray.scalar"), np.dtype]
    allow += [type(np.dtype(t)) for t in ("f8", "f4", "i8", "i4")]
    with torch.serialization.safe_globals(allow):
        return torch.load(path, map_location="cpu", weights_only=True)["net"]


def build_backbone(path: str | Path, variant: str = "coralnet") -> nn.Module:
    """Frozen network returning 1,280 features per patch."""
    state = load_checkpoint(path)
    n = state["module._fc.weight"].shape[0]
    if VARIANTS[variant][0] == "timm":
        import timm
        net = timm.create_model("tf_efficientnet_b0", num_classes=n)
    else:
        import torchvision
        net = torchvision.models.efficientnet_b0(num_classes=n)

    # Same layers in the same order under different names. Shapes are checked
    # one by one so a mismatch cannot pass silently.
    own = net.state_dict()
    if len(own) != len(state):
        raise ValueError(f"{len(state)} tensors in checkpoint, {len(own)} in network")
    for (a, x), (b, y) in zip(own.items(), state.items()):
        if x.shape != y.shape:
            raise ValueError(f"{b} {tuple(y.shape)} does not fit {a} {tuple(x.shape)}")
    net.load_state_dict(dict(zip(own, state.values())))
    net.classifier = nn.Identity()
    return net.eval().requires_grad_(False)


# --------------------------------------------------------------------------
#  Images and features
# --------------------------------------------------------------------------

def _read(path: str) -> np.ndarray:
    img = imaging.imread(path)
    if img is None:
        raise OSError(f"Could not read {path}")
    if img.shape[:2] != (SIZE, SIZE):
        img = cv2.resize(img, (SIZE, SIZE), interpolation=cv2.INTER_LINEAR)
    return cv2.cvtColor(img, cv2.COLOR_BGR2RGB)


def load_images(paths: list[str]) -> torch.Tensor:
    out = np.empty((len(paths), SIZE, SIZE, 3), np.uint8)

    def put(i):
        out[i] = _read(paths[i])

    with ThreadPoolExecutor(12) as pool:
        list(pool.map(put, range(len(paths))))
    return torch.from_numpy(out)


def augment_batch(x: torch.Tensor) -> torch.Tensor:
    """The ``stronger`` preset, per image, on the GPU. *x* is NCHW in [0, 1].

    Flips, 90-degree turns, centre zoom, colour jitter, mild blur. Nothing
    moves the annotated point off centre.
    """
    n, dev = len(x), x.device

    def u(lo, hi):
        return torch.empty(n, 1, 1, 1, device=dev).uniform_(lo, hi)

    x = torch.where(u(0, 1) < 0.5, x.flip(3), x)
    x = torch.where(u(0, 1) < 0.5, x.flip(2), x)
    turns = torch.randint(0, 4, (n,), device=dev)
    x = torch.stack([torch.rot90(im, int(k), (1, 2)) for im, k in zip(x, turns.tolist())])

    zoom = torch.where(u(0, 1) < 0.5, u(1, 1.15), torch.ones_like(u(0, 1))).view(n)
    theta = torch.zeros(n, 2, 3, device=dev)
    theta[:, 0, 0] = theta[:, 1, 1] = 1 / zoom
    x = F.grid_sample(x, F.affine_grid(theta, x.shape, align_corners=False),
                      align_corners=False, padding_mode="reflection")

    grey_w = torch.tensor([0.299, 0.587, 0.114], device=dev).view(1, 3, 1, 1)
    x = (x * u(0.5, 1.5)).clamp(0, 1)                              # brightness
    mean = (x * grey_w).sum(1, keepdim=True).mean((2, 3), keepdim=True)
    x = (mean + (x - mean) * u(0.5, 1.5)).clamp(0, 1)              # contrast
    grey = (x * grey_w).sum(1, keepdim=True)
    x = (grey + (x - grey) * u(0.2, 1.8)).clamp(0, 1)              # saturation

    # Hue: a rotation about the grey axis, up to 0.03 of a full turn.
    a = u(-0.03, 0.03).view(n) * 2 * torch.pi
    c, s = a.cos(), a.sin()
    k = 1 / 3 ** 0.5
    skew = torch.tensor([[0, -k, k], [k, 0, -k], [-k, k, 0]], device=dev)
    rot = (c.view(n, 1, 1) * torch.eye(3, device=dev)
           + (1 - c).view(n, 1, 1) / 3 + s.view(n, 1, 1) * skew)
    x = torch.einsum("nij,njhw->nihw", rot, x).clamp(0, 1)

    axis = torch.arange(-2, 3, device=dev).float()
    g = torch.exp(-axis ** 2 / (2 * u(0.1, 1.5).view(n, 1) ** 2))
    g = (g / g.sum(1, keepdim=True)).repeat_interleave(3, 0)
    flat = F.pad(x, (2, 2, 2, 2), mode="reflect").reshape(1, 3 * n, SIZE + 4, SIZE + 4)
    flat = F.conv2d(flat, g.view(3 * n, 1, 1, 5), groups=3 * n)
    flat = F.conv2d(flat, g.view(3 * n, 1, 5, 1), groups=3 * n)
    return torch.where(u(0, 1) < 0.25, flat.view(n, 3, SIZE, SIZE), x)


@torch.no_grad()
def features(net: nn.Module, images: torch.Tensor, *, normalise: bool = False,
             augment: bool = False, batch: int = 256, amp: bool = True) -> torch.Tensor:
    """Half-precision (N, 1280) features, on the CPU."""
    dev = next(net.parameters()).device
    mean = torch.tensor(IMAGENET_MEAN, device=dev).view(1, 3, 1, 1)
    std = torch.tensor(IMAGENET_STD, device=dev).view(1, 3, 1, 1)
    out = []
    for chunk in images.split(batch):
        x = chunk.to(dev).permute(0, 3, 1, 2).float() / 255
        if augment:
            x = augment_batch(x)
        if normalise:
            x = (x - mean) / std
        with torch.autocast(dev.type, enabled=amp and dev.type == "cuda"):
            y = net(x.contiguous(memory_format=torch.channels_last))
        y = y.half()
        if not y.isfinite().all():
            # Overflow would otherwise surface only as a head that learns nothing.
            raise FloatingPointError("Backbone produced non-finite features")
        out.append(y.cpu())
    return torch.cat(out)


# --------------------------------------------------------------------------
#  Head
# --------------------------------------------------------------------------

def make_head(hidden: tuple, n_classes: int, dropout: float) -> nn.Sequential:
    layers, width = [nn.BatchNorm1d(1280, affine=False)], 1280
    for h in hidden:
        layers += [nn.Dropout(dropout), nn.Linear(width, h), nn.ReLU()]
        width = h
    return nn.Sequential(*layers, nn.Dropout(dropout), nn.Linear(width, n_classes))


def macro_f1(truth: torch.Tensor, pred: torch.Tensor, n: int) -> float:
    """Averaged over the classes that have examples, as stage 5 does."""
    cm = torch.bincount(truth * n + pred, minlength=n * n).view(n, n).float()
    f1 = 2 * cm.diag() / (cm.sum(0) + cm.sum(1)).clamp_min(1)
    return float(f1[cm.sum(1) > 0].mean())


def train_head(views: torch.Tensor, y: torch.Tensor, xv: torch.Tensor,
               yv: torch.Tensor, n: int, *, hidden=(), dropout=0.2,
               balance=0.0, lr=1e-3, weight_decay=1e-2, epochs=120,
               patience=20, batch=512, seed=42):
    """Train one head; return the best-epoch weights, its scores, the curve.

    *views* is (V, N, 1280): each epoch draws one view per patch at random,
    which is what online augmentation would have shown it. *balance* is the
    power of inverse class frequency in the loss: 0 is off, 0.5 is halfway.
    """
    torch.manual_seed(seed)
    dev = views.device
    head = make_head(hidden, n, dropout).to(dev)
    weight = torch.bincount(y, minlength=n).float().clamp_min(1) ** -balance
    weight = weight / weight[y].mean()
    opt = torch.optim.AdamW(head.parameters(), lr=lr, weight_decay=weight_decay)
    sched = torch.optim.lr_scheduler.CosineAnnealingLR(opt, epochs)

    best, curve, state = {"macro_f1": -1.0}, [], None
    for epoch in range(1, epochs + 1):
        head.train()
        order = torch.randperm(len(y), device=dev)
        pick = torch.randint(0, len(views), (len(y),), device=dev)
        total = 0.0
        for idx in order.split(batch):
            if len(idx) < 2:
                continue
            loss = F.cross_entropy(head(views[pick[idx], idx].float()), y[idx],
                                   weight=weight)
            opt.zero_grad(set_to_none=True)
            loss.backward()
            opt.step()
            total += loss.detach() * len(idx)
        sched.step()

        head.eval()
        with torch.no_grad():
            logits = head(xv.float())
        pred = logits.argmax(1)
        row = {"epoch": epoch, "train/loss": float(total) / len(y),
               "metrics/accuracy_top1": float((pred == yv).float().mean()),
               "metrics/accuracy_top5": float(
                   (logits.topk(5).indices == yv[:, None]).any(1).float().mean()),
               "val/loss": float(F.cross_entropy(logits, yv)),
               "macro_f1": macro_f1(yv, pred, n)}
        curve.append(row)
        if row["macro_f1"] > best["macro_f1"]:
            best = row
            state = {k: v.clone() for k, v in head.state_dict().items()}
        elif epoch - best["epoch"] >= patience:
            break
    head.load_state_dict(state)
    return head.eval(), best, curve


#: Tried on val/, best macro F1 kept. (200, 100) is CoralNet's own head.
HEADS = {"linear": (), "coralnet_mlp": (200, 100), "wide_mlp": (1024,)}
GRID = [dict(head=h, augmented=a, balance=b)
        for h in HEADS for a in (False, True) for b in (0.0, 0.5)]


# --------------------------------------------------------------------------
#  Command line
# --------------------------------------------------------------------------

def read_split(root: str, split: str | None, classes: list | None = None):
    found = list_class_images(root, split)
    names = classes or sorted(found)
    paths = [p for c in names for p in found.get(c, [])]
    y = [i for i, c in enumerate(names) for _ in found.get(c, [])]
    return paths, torch.tensor(y)


def main(argv=None) -> None:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    for flag in ("--weights", "--data", "--holdout", "--out"):
        ap.add_argument(flag, required=True)
    ap.add_argument("--variant", choices=VARIANTS, default="coralnet")
    ap.add_argument("--views", type=int, default=8, help="augmented views per patch")
    ap.add_argument("--label", default="holdout_eval")
    ap.add_argument("--seed", type=int, default=42)
    a = ap.parse_args(argv)

    out = Path(a.out)
    if out.exists() and any(out.iterdir()):
        ap.error(f"{out} already has files in it; choose a new run name")
    if not torch.cuda.is_available():
        ap.error("No CUDA GPU available")
    torch.manual_seed(a.seed)
    t0 = time.time()

    def say(msg):
        print(f"[{time.time() - t0:5.0f}s] {msg}", flush=True)

    # As in stage 3: a class must be in both train/ and val/ to be learned.
    tr, va = (list_class_images(a.data, s) for s in ("train", "val"))
    classes = sorted(c for c in tr if tr[c] and va.get(c))
    say(f"{len(classes)} classes; left out (no val images): "
        f"{sorted(set(tr) - set(classes)) or 'none'}")

    net = build_backbone(a.weights, a.variant).cuda().to(memory_format=torch.channels_last)
    norm = VARIANTS[a.variant][1]
    ptr, ytr = read_split(a.data, "train", classes)
    pva, yva = read_split(a.data, "val", classes)
    images = load_images(ptr)
    say(f"read {len(ptr):,} training patches")
    views = [features(net, images, normalise=norm)]
    for v in range(a.views):
        views.append(features(net, images, normalise=norm, augment=True))
        say(f"augmented view {v + 1}/{a.views}")
    del images
    views = torch.stack(views).cuda()
    xva = features(net, load_images(pva), normalise=norm).cuda()
    ytr, yva = ytr.cuda(), yva.cuda()

    rows, best = [], None
    for g in GRID:
        head, score, curve = train_head(
            views if g["augmented"] else views[:1], ytr, xva, yva, len(classes),
            hidden=HEADS[g["head"]], balance=g["balance"], seed=a.seed)
        rows.append({**g, "best_epoch": score["epoch"],
                     "val_top1": score["metrics/accuracy_top1"],
                     "val_macro_f1": score["macro_f1"]})
        say(f"{g} -> val macro F1 {score['macro_f1']:.3f}")
        if best is None or score["macro_f1"] > best[2]["macro_f1"]:
            best = (g, head, score, curve)
    g, head, score, curve = best
    say(f"chosen on val: {g}")

    # ---- held-out, once --------------------------------------------
    from .stages import StageResult, evaluate

    found = list_class_images(a.holdout, None)
    pho = [p for c in sorted(found) for p in found[c]]
    truth = [c for c in sorted(found) for _ in found[c]]
    xho = features(net, load_images(pho), normalise=norm).cuda()
    with torch.no_grad():
        conf, idx = head(xho.float()).softmax(1).max(1)
    df = pd.DataFrame({"filepath": pho, "true_label": truth,
                       "pred_label": [classes[i] for i in idx.tolist()],
                       "confidence": conf.tolist()})
    df["correct"] = df["true_label"] == df["pred_label"]

    run = out / "train"
    (run / "weights").mkdir(parents=True)
    res = StageResult()
    known = df["true_label"].isin(classes)
    if (~known).any():
        evaluate._report_untrained(df[~known], out, a.label, res)
    df = df[known].reset_index(drop=True)
    evaluate._write_reports(df, classes, out, a.label, res)

    pd.DataFrame(rows).to_csv(run / "head_search_on_val.csv", index=False)
    pd.DataFrame(curve).to_csv(run / "results.csv", index=False)
    torch.save({"head": {k: v.cpu() for k, v in head.state_dict().items()},
                "classes": classes, "hidden": HEADS[g["head"]],
                "variant": a.variant, "backbone": str(a.weights)},
               run / "weights" / "coralnet_head.pt")
    # JSON is valid YAML, so stage 5 reads this as it reads Ultralytics' own.
    (run / "args.yaml").write_text(json.dumps(
        {"model": f"{Path(a.weights).name} (frozen)", "data": a.data,
         "imgsz": SIZE, "batch": 512, "optimizer": "AdamW", "lr0": 1e-3,
         "weight_decay": 1e-2, "dropout": 0.2, "seed": a.seed, "freeze": 1.0,
         "variant": a.variant, "views": a.views, **g}, indent=2), encoding="utf-8")
    (run / "run_notes.md").write_text("\n".join([
        f"# {out.name} / train", "",
        f"- **Trained:** {datetime.now():%Y-%m-%d %H:%M}",
        f"- **Base model:** `{Path(a.weights).name}` (backbone fully frozen)",
        f"- **Dataset:** `{a.data}`",
        f"- **Head:** {g['head']}, augmented={g['augmented']}, "
        f"class balancing={g['balance']}  (best of {len(GRID)} tried on val/)",
        "", "## What changed in this run, and why", "",
        "CoralNet's efficientnet-b0 with every backbone layer frozen and only a "
        "small head trained on our patches, to compare against the fine-tuned "
        "YOLO on the same data and held-out set.", ""]), encoding="utf-8")
    say(f"held-out top-1 {df['correct'].mean():.2%} on {len(df):,} images")
    say(f"written to {out}")


if __name__ == "__main__":
    main()
