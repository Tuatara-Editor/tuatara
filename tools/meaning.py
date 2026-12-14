#!/usr/bin/env python3
# tools/meaning.py --- Rank text by meaning with a local embedding model.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
"""A development aid for tools/possible-copies.sh; nothing of it goes into the
editor or a release. It reads JSON on standard input and writes JSON:

  {"corpus": [line, ...], "queries": [text, ...], "top": 5}
  -> {"nearest": [[[score, index into corpus], ...], ...]}   one list per query

  {"corpus": [line, ...], "pairs": 0.8, "limit": 20000}
  -> {"pairs": [[score, index, index], ...]}   every two corpus lines alike by
     at least the cosine given, best first, at most LIMIT of them; the lines
     are compared with no task sentence, after the mean vector is taken off

Each corpus line becomes a vector, once: the vectors are kept in the cache
directory, in a file for each model file, by the hash of the line, so a later
run embeds only the lines that changed. A query is embedded in the form the
model was trained on, with a task sentence before it, and the corpus lines
are ranked by cosine likeness to it. The result is a list to read, never a
verdict.

Run it where llama-server and numpy are. Set-up, once:

  toolbox create tuatara-ai
  toolbox run -c tuatara-ai sudo dnf install llama-cpp python3-numpy
  mkdir -p ~/.cache/tuatara-ai/models
  curl -L -o ~/.cache/tuatara-ai/models/Qwen3-Embedding-0.6B-Q8_0.gguf \
    https://huggingface.co/Qwen/Qwen3-Embedding-0.6B-GGUF/resolve/main/Qwen3-Embedding-0.6B-Q8_0.gguf
  echo '06507c7b42688469c4e7298b0a1e16deff06caf291cf0a5b278c308249c3e439  Qwen3-Embedding-0.6B-Q8_0.gguf' |
    (cd ~/.cache/tuatara-ai/models && sha256sum -c)

Settings, taken from the environment when set:

  TUATARA_AI_MODEL      path of the model file
  TUATARA_AI_CACHE      directory of the cached vectors
  TUATARA_AI_TOOLBOX    name of the toolbox that has llama-server
  TUATARA_AI_THREADS    threads the server uses (default: all processors)
  TUATARA_AI_SERVER     path of llama-server (default: the Vulkan build below
                        when it is there, else llama-server from the path)

A graphics processor makes a first run much quicker. Fedora's llama-cpp is
processor only, so build llama.cpp with Vulkan in the same toolbox:

  toolbox run -c tuatara-ai sudo dnf install cmake gcc-c++ git \
    vulkan-loader-devel vulkan-headers spirv-headers-devel glslc
  # the next commands run inside the toolbox (toolbox enter tuatara-ai), where cmake and the server run
  cd ~/.local/share/tuatara-ai
  git clone --depth 1 --branch b11819 https://github.com/ggml-org/llama.cpp llama.cpp-b11819
  git -C llama.cpp-b11819 rev-parse HEAD
  # must be 0693dbfb915f33233818373b5f6969396658d02c
  cmake -S llama.cpp-b11819 -B llama.cpp-b11819/build \
    -DGGML_VULKAN=ON -DCMAKE_BUILD_TYPE=Release -DLLAMA_BUILD_UI=OFF -DLLAMA_USE_PREBUILT_UI=OFF \
    -DLLAMA_UI_GZIP=OFF
  cmake --build llama.cpp-b11819/build --target llama-server -j "$(nproc)"
  llama-server --list-devices   # the card should be listed as Vulkan0

Dependency: ggml-org/llama.cpp, MIT licence, release b11819, commit
0693dbfb915f33233818373b5f6969396658d02c (an old enough release, pinned). The
module uses that build, with every layer on the card (-ngl 99), when it is
there. Check that the card's vectors match the processor's (cosine above
0.999) before trusting it; if not, set TUATARA_AI_SERVER to Fedora's.

Embedding the whole tree (9364 definitions) took 82 minutes on the processor;
a second run only embeds changed definitions.
"""
import functools
import hashlib
import json
import os
import shutil
import socket
import subprocess
import sys
import time
import urllib.request

CACHE = os.environ.get("TUATARA_AI_CACHE", os.path.expanduser("~/.cache/tuatara-ai"))
MODEL = os.environ.get("TUATARA_AI_MODEL", os.path.join(os.path.expanduser("~/.cache/tuatara-ai"),
                                                         "models/Qwen3-Embedding-0.6B-Q8_0.gguf"))
TOOLBOX = os.environ.get("TUATARA_AI_TOOLBOX", "tuatara-ai")
THREADS = os.environ.get("TUATARA_AI_THREADS", str(os.cpu_count() or 4))
GPU_SERVER = os.path.expanduser("~/.local/share/tuatara-ai/llama.cpp-b11819/build/bin/llama-server")
SERVER = os.environ.get("TUATARA_AI_SERVER", GPU_SERVER if os.path.isfile(GPU_SERVER) else "llama-server")
INSIDE = os.path.join(os.path.dirname(os.path.abspath(__file__)), "inside.sh")
# the server is on this machine: never asked through a proxy the environment names
LOCAL = urllib.request.build_opener(urllib.request.ProxyHandler({}))
TASK = "Given a description of what a piece of code does, find the existing function that does it"
BATCH = 64
STALE_RUNS = 20


@functools.cache
def command():
    """The command that runs this file where llama-server and numpy are, as a list, or None with a one-line reason
    in the second place of the pair (COMMAND, REASON): the model file must be there, and llama-server on the path or
    in the toolbox TOOLBOX. A server named by its path (the Vulkan build, TUATARA_AI_SERVER) is run here when there
    is no toolbox to run it in, as inside the toolbox itself. Toolbox is asked only when the environment is the
    account's own (own_environment_p of tools/inside.sh). Worked out once in a run."""
    if not os.path.isfile(MODEL):
        return None, f"the model file {MODEL} is not there (set-up: see the header of tools/meaning.py)"
    me = [os.path.abspath(__file__)]
    if shutil.which(SERVER) and (SERVER == "llama-server" or not shutil.which("toolbox")):
        return ["python3", "-I"] + me, None
    if shutil.which("toolbox"):
        own = subprocess.run(["bash", "-c", '. "$1"; own_environment_p', "bash", INSIDE], capture_output=True,
                             text=True)
        if own.returncode != 0:
            return None, (own.stderr.strip().splitlines() or ["the environment is not the account's own"])[0]
        probe = subprocess.run(["toolbox", "run", "-c", TOOLBOX, "sh", "-c", 'command -v "$1"', "sh", SERVER],
                               capture_output=True)
        if probe.returncode == 0:
            settings = [f"{k}={v}" for k, v in os.environ.items() if k.startswith("TUATARA_AI_")]
            return ["toolbox", "run", "-c", TOOLBOX, "env"] + settings + ["python3", "-I"] + me, None
    return None, f"{SERVER} is not on the path and not in a toolbox called {TOOLBOX}"


def nearest(corpus, queries, top):
    """For each of QUERIES, the TOP pairs (score, index into CORPUS) of the corpus lines nearest by meaning, best
    first. Needs llama-server, the model and numpy."""
    import numpy as np
    embedder = Embedder(np)
    try:
        matrix = corpus_vectors(embedder, np, corpus)
        found = []
        for vector in embedder.vectors([f"Instruct: {TASK}\nQuery: {q}" for q in queries]):
            scores = matrix @ vector
            found.append([[float(scores[i]), int(i)] for i in np.argsort(-scores)[:top]])
        return found
    finally:
        embedder.close()


def pairs(corpus, threshold, limit):
    """Every pair (score, i, j), i below j, of CORPUS lines whose cosine likeness is THRESHOLD or more, best first,
    at most LIMIT of them. The matrix is multiplied in blocks of rows, so memory stays small."""
    import numpy as np
    embedder = Embedder(np)
    try:
        matrix = corpus_vectors(embedder, np, corpus)
    finally:
        embedder.close()
    return pairs_of(np, matrix, threshold, limit)


def pairs_of(np, matrix, threshold, limit, block=1024):
    """The pairs of pairs() for the unit vectors in the rows of MATRIX. The mean vector is taken off first and the
    rows made unit again: the model puts all texts of one kind close together, and without this the cosines of
    unrelated definitions of one code base are all high."""
    centred = matrix - matrix.mean(axis=0)
    matrix = centred / np.linalg.norm(centred, axis=1, keepdims=True).clip(1e-9)
    found = []
    for start in range(0, len(matrix), block):
        scores = matrix[start:start + block] @ matrix.T
        rows, columns = np.nonzero(scores >= threshold)
        for r, c in zip(rows.tolist(), columns.tolist()):
            if start + r < c:
                found.append((float(scores[r, c]), start + r, c))
    found.sort(key=lambda f: (-f[0], f[1], f[2]))
    return [list(f) for f in found[:limit]]


class Embedder:
    """A llama-server running the embedding model on 127.0.0.1, ended when the object is closed."""

    def __init__(self, np):
        """Start the server and wait until it answers; NP is the numpy module."""
        self.np = np
        with socket.socket() as s:
            s.bind(("127.0.0.1", 0))
            self.port = s.getsockname()[1]
        self.process = subprocess.Popen(
            [SERVER, "-m", MODEL, "--embeddings", "--pooling", "last", "--host", "127.0.0.1",
             "--port", str(self.port), "-c", "16384", "-b", "4096", "-ub", "4096", "-t", THREADS,
             "--parallel", "4", "--log-disable"]
            + (["-ngl", "99"] if SERVER != "llama-server" else []),
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        deadline = time.time() + 120
        while time.time() < deadline:
            # another process that took the port first makes the server end: nothing is asked of it then
            if self.process.poll() is not None:
                sys.exit("llama-server ended at its start: its port may have been taken")
            try:
                with LOCAL.open(f"http://127.0.0.1:{self.port}/health", timeout=2) as r:
                    if r.status == 200:
                        return
            except OSError:
                time.sleep(0.3)
        self.close()
        sys.exit("llama-server did not start")

    def vectors(self, texts):
        """Unit vectors for TEXTS, one row each, in order."""
        body = json.dumps({"input": texts}).encode()
        request = urllib.request.Request(f"http://127.0.0.1:{self.port}/v1/embeddings", body,
                                         {"Content-Type": "application/json"})
        with LOCAL.open(request, timeout=600) as r:
            data = sorted(json.load(r)["data"], key=lambda d: d["index"])
        m = self.np.array([d["embedding"] for d in data], dtype=self.np.float32)
        return m / self.np.linalg.norm(m, axis=1, keepdims=True)

    def close(self):
        """End the server."""
        self.process.terminate()
        try:
            self.process.wait(10)
        except subprocess.TimeoutExpired:
            self.process.kill()


def cache_path():
    """The file that keeps the vectors of the model file MODEL: one for each model file (by name and size), so that
    vectors of another model, another size, are never mixed in."""
    return os.path.join(CACHE, f"definition-vectors-{os.path.basename(MODEL)}-{os.path.getsize(MODEL)}.npz")


def corpus_vectors(embedder, np, lines):
    """A matrix with one unit vector per line of LINES, read from the cache where the line is known and embedded
    (and then cached) where it is not. Vectors of lines no run asked for in the last STALE_RUNS runs that wrote the
    cache are dropped from it. Progress goes to standard error."""
    os.makedirs(CACHE, exist_ok=True)
    path = cache_path()
    known, used, run = {}, {}, 1
    if os.path.exists(path):
        saved = np.load(path)
        known = dict(zip(saved["keys"].tolist(), saved["vectors"]))
        # a cache written before the runs were counted counts all its vectors as asked for in run 0
        used = dict(zip(saved["keys"].tolist(), saved["used"].tolist())) if "used" in saved.files else {}
        run = int(saved["run"]) + 1 if "run" in saved.files else 1
    keys = [hashlib.sha256(l.encode()).hexdigest()[:24] for l in lines]
    missing = [i for i, k in enumerate(keys) if k not in known]
    wanted = set(keys)
    stale = [k for k in known if k not in wanted and run - used.get(k, 0) > STALE_RUNS]
    for k in keys:
        used[k] = run
    for start in range(0, len(missing), BATCH):
        part = missing[start:start + BATCH]
        for i, v in zip(part, embedder.vectors([lines[i] for i in part])):
            known[keys[i]] = v
        print(f"\rembedded {min(start + BATCH, len(missing))}/{len(missing)} new definitions", end="",
              file=sys.stderr, flush=True)
        if (start // BATCH) % 50 == 49:
            save(np, path, known, used, run)
    if missing:
        print(file=sys.stderr)
    for k in stale:
        del known[k]
        del used[k]
    if missing or stale:
        save(np, path, known, used, run)
    return np.array([known[k] for k in keys])


def save(np, path, known, used, run):
    """Write the vectors KNOWN, a dict of key to vector, to the cache file PATH, whole or not at all, with the run
    (the number RUN) each was last asked for in USED, a dict of key to run."""
    temporary = path + ".part"
    with open(temporary, "wb") as f:
        np.savez(f, keys=np.array(list(known)), vectors=np.array(list(known.values())),
                 used=np.array([used.get(k, 0) for k in known]), run=np.array(run))
    os.replace(temporary, path)


def main():
    """Read the request on standard input (the header says what it holds) and write the answer to standard output."""
    request = json.load(sys.stdin)
    if "pairs" in request:
        json.dump({"pairs": pairs(request["corpus"], request["pairs"], request.get("limit", 20000))}, sys.stdout)
        return
    json.dump({"nearest": nearest(request["corpus"], request["queries"], request.get("top", 5))}, sys.stdout)


if __name__ == "__main__":
    main()
