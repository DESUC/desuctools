#!/usr/bin/env python3
"""Build per-node packets for the describe step, and merge/check descriptions.

  python3 analysis/desuctools/describe_nodes.py packets <out_dir>
      writes one <out_dir>/<safe id>.txt packet per leaf node of topology.json

  python3 analysis/desuctools/describe_nodes.py merge <descriptions.json> <packet_dir>
      descriptions.json = {"<node id>": "<paragraph>", ...}
      checks word count (55-90) and that every number and identifier-like
      token in each paragraph occurs in that node's packet; merges the ones
      that pass into topology.json and prints the ones that fail.
"""
import json
import re
import sys
from pathlib import Path

ROOT = Path("legacy/desuctools")
TOPO = Path("analysis/desuctools/topology.json")


def leaves(n, out):
    if "children" in n:
        for c in n["children"]:
            leaves(c, out)
    elif n.get("kind") != "system":
        out.append(n)
    return out


def safe(i):
    return re.sub(r"[^A-Za-z0-9_.-]", "_", i)


def exports_by_file():
    ns = (ROOT / "NAMESPACE").read_text(encoding="utf-8")
    names = re.findall(r"^export\(([^)]+)\)", ns, re.M)
    names += [f"{g}.{c}" for g, c in re.findall(r"^S3method\(([^,]+),([^)]+)\)", ns, re.M)]
    out = {}
    for f in (ROOT / "R").glob("*.R"):
        txt = f.read_text(encoding="utf-8")
        out[f.stem] = [n for n in names
                       if re.search(r"^`?" + re.escape(n) + r"`?\s*(<-|=)\s*function", txt, re.M)]
    return out


def packet(node, topo, exp):
    i = node["id"]
    lines = [f"NODE: {i}", f"KIND: {node['kind']}"]
    if node.get("file"):
        lines.append(f"FILE: {node['file']}")
    if node.get("loc"):
        lines.append(f"LOC (non-blank, non-comment): {node['loc']}")
    if exp.get(i):
        lines.append("EXPORTED FUNCTIONS: " + ", ".join(exp[i]))
    lines.append("ENTRY POINT: " + ("yes" if i in topo["entryPoints"] else "no"))
    lines.append("CONNECTIONS:")
    n_conn = len(lines)
    for e in topo["edges"]:
        if e["source"] == i:
            lines.append(f"  -> {e['target']} ({e['kind']})")
        if e["target"] == i:
            lines.append(f"  <- {e['source']} ({e['kind']})")
    if len(lines) == n_conn:
        lines.append("  (none: no other node of the package calls or is called by this one; "
                     "exported functions are used directly by package users)")
    src_file = None
    if node["kind"] in ("module", "job"):
        src_file = ROOT / node["file"]
    elif i.startswith("ds:") and (ROOT / "R" / f"data-{i[3:]}.R").exists():
        src_file = ROOT / "R" / f"data-{i[3:]}.R"
    if src_file:
        text = src_file.read_text(encoding="utf-8").splitlines()
        lines.append(f"SOURCE EXCERPT ({src_file.relative_to(ROOT)}, first {min(150, len(text))} of {len(text)} lines):")
        lines.extend(text[:150])
    return "\n".join(lines) + "\n"


TOKEN_RE = re.compile(r"`([^`]+)`|\b(\d+(?:[.,]\d+)?)\b|\b([A-Za-z][A-Za-z0-9]*(?:[._:][A-Za-z0-9]+)+)\b")


def check(par, pkt):
    words = len(par.split())
    problems = []
    if not 55 <= words <= 90:
        problems.append(f"{words} words")
    for m in TOKEN_RE.finditer(par):
        tok = next(g for g in m.groups() if g)
        tok = tok.rstrip("()")
        if tok.replace(",", ".") not in pkt.replace(",", ".") and tok not in pkt:
            problems.append(f"token not in packet: {tok}")
    return problems


def main():
    topo = json.loads(TOPO.read_text(encoding="utf-8"))
    cmd = sys.argv[1]
    if cmd == "packets":
        out = Path(sys.argv[2])
        out.mkdir(parents=True, exist_ok=True)
        exp = exports_by_file()
        for n in leaves(topo["root"], []):
            (out / f"{safe(n['id'])}.txt").write_text(packet(n, topo, exp), encoding="utf-8")
        print(f"{len(leaves(topo['root'], []))} packets in {out}")
    elif cmd == "merge":
        desc = json.loads(Path(sys.argv[2]).read_text(encoding="utf-8"))
        pdir = Path(sys.argv[3])
        ok, bad = 0, {}
        for n in leaves(topo["root"], []):
            if n["id"] not in desc:
                continue
            pkt = (pdir / f"{safe(n['id'])}.txt").read_text(encoding="utf-8")
            probs = check(desc[n["id"]], pkt)
            if probs:
                bad[n["id"]] = probs
                n.pop("description", None)
            else:
                n["description"] = desc[n["id"]]
                ok += 1
        TOPO.write_text(json.dumps(topo, ensure_ascii=False, indent=1), encoding="utf-8")
        print(f"merged {ok}; failed {len(bad)}")
        for k, v in bad.items():
            print(f"  {k}: {v}")


if __name__ == "__main__":
    main()
