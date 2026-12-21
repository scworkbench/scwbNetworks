"""Run with the scratch directory created by graph-columns.R."""
import json
import sys
from pathlib import Path

import numpy as np
import pybench

root = Path(sys.argv[1])
b = pybench.open_bundle(root / "bundle")
try:
    x = pybench.artifact_graph_columns(b, (root / "artifact.txt").read_text().strip())
    assert len(x.content["nodes"]) == 12 and len(x.content["src"]) == 23
    parts = next(root.glob("session*/stage/operation_calls/*/outputs/result/graph.h5"))
    seal = json.loads(parts.with_name("payload.json").read_text())["observation"]
    y = pybench.staged_graph_columns(parts, seal)
    assert x.identities == y.identities
finally:
    pybench.close_bundle(b)
print("PASS graph columns in PyBench")
