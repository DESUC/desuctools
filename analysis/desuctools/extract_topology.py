#!/usr/bin/env python3
"""Extract the dependency topology of the desuctools R package.

Run from the workspace root:  python3 analysis/desuctools/extract_topology.py

Reads legacy/desuctools (R/, data-raw/, NAMESPACE) without following any
symlink inside it, and writes analysis/desuctools/topology.json.

Nodes
  module     one per R/*.R file (id = file stem)
  job        one per data-raw/*.R build script (id = job:<stem>)
  datastore  packaged datasets (ds:<name>) and external HTTP hosts (ds:<host>)

Edges
  call       a function defined in file A is called (or passed by name) in file B
  dispatch   UseMethod() generic in file A -> S3 method generic.class in file B
  read       file references a packaged dataset or calls an external host
  write      data-raw script writes a dataset with usethis::use_data()
"""
import json
import re
import sys
from collections import defaultdict
from pathlib import Path

ROOT = Path("legacy/desuctools")
OUT = Path("analysis/desuctools/topology.json")

DOMAINS = {
    "Tabulación": ["tablas_output", "tablas_survey", "helpers_moe"],
    "Recodificación": ["rec_variables", "rec_labelled", "rec_codigos_aapor", "rec_nse_aim2023",
                       "rec_ortografia", "fct_case_when", "rev_niveles", "varnames_to_label",
                       "data-corpus_rae"],
    "Helpers de variables": ["helpers_variables"],
    "Educación MINEDUC": ["fct_educacion", "data-codigos_ensenanza"],
    "Geografía Chile": ["region_orden", "comuna_orden", "data-regiones_y_comunas"],
    "RUT": ["edad_rut", "rut_informacion"],
    "Clientes API encuestas": ["alchemer_functions", "sg_get", "sg_get_data", "sg_date"],
    "Salida y gráficos": ["output_print", "format_print", "graficos_output", "include_graphics2"],
    "Infraestructura": ["globals"],
}
DATASETS = ["regiones_y_comunas", "corpus_rae", "codigos_ensenanza"]

DEF_RE = re.compile(r"^`?([A-Za-z.][A-Za-z0-9._]*)`?\s*(?:<-|=)\s*function\b", re.M)
URL_RE = re.compile(r"https?://([A-Za-z0-9.-]+)")
DYN_RE = re.compile(r"\b(do\.call|match\.fun|get|exec|eval)\s*\(")


def strip_code(text):
    """Drop comment lines and trailing comments (naively, outside quotes)."""
    out = []
    for line in text.splitlines():
        s = line.lstrip()
        if s.startswith("#"):
            out.append("")  # keep line numbers aligned with the source
            continue
        quote = None
        cut = len(line)
        for i, ch in enumerate(line):
            if quote:
                if ch == quote and line[i - 1] != "\\":
                    quote = None
            elif ch in "'\"`":
                quote = ch
            elif ch == "#":
                cut = i
                break
        out.append(line[:cut])
    return "\n".join(out)


def strings_removed(code):
    return re.sub(r"(['\"])(?:\\.|(?!\1).)*\1", '""', code)


def main():
    if not ROOT.exists():
        sys.exit(f"{ROOT} not found")
    r_files = sorted((ROOT / "R").glob("*.R"))
    raw_files = sorted((ROOT / "data-raw").glob("*.R"))

    src = {}       # id -> raw text
    code = {}      # id -> code without comments
    meta = {}      # id -> (kind, file)
    for f in r_files:
        i = f.stem
        src[i] = f.read_text(encoding="utf-8")
        code[i] = strip_code(src[i])
        meta[i] = ("module", f"R/{f.name}")
    for f in raw_files:
        i = f"job:{f.stem}"
        src[i] = f.read_text(encoding="utf-8")
        code[i] = strip_code(src[i])
        meta[i] = ("job", f"data-raw/{f.name}")

    # Function definitions per file
    defs = {}
    for i, c in code.items():
        if meta[i][0] != "module":
            continue
        for name in DEF_RE.findall(c):
            defs.setdefault(name, i)

    # Exports from NAMESPACE -> entry points
    ns = (ROOT / "NAMESPACE").read_text(encoding="utf-8")
    exports = re.findall(r"^export\(([^)]+)\)", ns, re.M)
    s3 = re.findall(r"^S3method\(([^,]+),([^)]+)\)", ns, re.M)
    entry = set()
    for e in exports:
        if e in defs:
            entry.add(defs[e])
    for g, cls in s3:
        m = f"{g}.{cls}"
        if m in defs:
            entry.add(defs[m])
    entry.add("globals")  # runs at package load (utils::globalVariables)
    entry.update(i for i in meta if meta[i][0] == "job")  # run by hand at build time

    edges = set()
    edge_examples = defaultdict(list)
    dynamic = defaultdict(int)
    dyn_examples = []

    names_sorted = sorted(defs, key=len, reverse=True)
    for i, c in code.items():
        body = strings_removed(c)
        # own definitions are not calls
        own = {n for n, f in defs.items() if f == i}
        for name in names_sorted:
            tgt = defs[name]
            if tgt == i or name in own:
                continue
            pat = r"(?<![A-Za-z0-9._$@])" + re.escape(name) + r"(?![A-Za-z0-9._])"
            m = re.search(pat, body)
            if m:
                edges.add((i, tgt, "call"))
                ln = body[:m.start()].count("\n") + 1
                edge_examples[(i, tgt)].append(f"{meta[i][1]}:{ln} {name}")
        # S3 dispatch
        for g in re.findall(r"UseMethod\(\s*['\"]([^'\"]+)['\"]", c):
            for n, f in defs.items():
                if n.startswith(g + ".") and f != i:
                    edges.add((i, f, "dispatch"))
        # dataset reads / writes
        for d in DATASETS:
            if re.search(r"(?<![A-Za-z0-9._])" + d + r"(?![A-Za-z0-9._])", body):
                if meta[i][0] == "job" and re.search(r"use_data\(\s*" + d, body):
                    edges.add((i, f"ds:{d}", "write"))
                elif meta[i][0] == "module" and not i.startswith("data-") and i != "globals":
                    edges.add((i, f"ds:{d}", "read"))
        # external hosts (from code strings, comments excluded)
        for host in set(URL_RE.findall(c)):
            edges.add((i, f"ds:{host}", "read"))
        # downloads from a caller-supplied URL (no literal host in the code)
        if meta[i][0] == "module" and re.search(r"\bdownload\.file\s*\(", body):
            edges.add((i, "ds:url-remota", "read"))
        # dynamic calls
        for m in DYN_RE.finditer(body):
            dynamic[i] += 1
            if len(dyn_examples) < 8:
                ln = body[:m.start()].count("\n") + 1
                dyn_examples.append(f"{meta[i][1]}:{ln} {m.group(1)}()")

    # data-raw jobs also read their CSV (kept inside the job node)
    hosts = sorted({t for _, t, _ in edges if t.startswith("ds:") and t[3:] not in DATASETS})

    # Tree
    children = []
    assigned = set()
    for dname, mods in DOMAINS.items():
        kids = []
        for m in mods:
            if m in meta:
                kids.append(leaf(m, meta, src))
                assigned.add(m)
        if dname == "Infraestructura":
            for j in sorted(i for i in meta if meta[i][0] == "job"):
                kids.append(leaf(j, meta, src))
                assigned.add(j)
        children.append({"id": f"dom:{slug(dname)}", "name": dname, "kind": "domain", "children": kids})
    missing = [m for m in meta if m not in assigned]
    if missing:
        children.append({"id": "dom:otros", "name": "Otros", "kind": "domain",
                         "children": [leaf(m, meta, src) for m in missing]})
    children.append({"id": "dom:datos", "name": "Datos empaquetados", "kind": "domain",
                     "children": [{"id": f"ds:{d}", "name": d, "kind": "datastore",
                                   "file": f"data/{d}.rda"} for d in DATASETS]})
    children.append({"id": "dom:externos", "name": "Servicios externos", "kind": "domain",
                     "children": [{"id": h, "name": h[3:], "kind": "datastore"} for h in hosts]})

    leaf_ids = {i for i in meta} | {f"ds:{d}" for d in DATASETS} | set(hosts)
    bad = [e for e in edges if e[0] not in leaf_ids or e[1] not in leaf_ids]
    assert not bad, bad

    inbound = defaultdict(int)
    for s, t, _ in edges:
        inbound[t] += 1
    dead = sorted(i for i in meta if inbound[i] == 0 and i not in entry and dynamic[i] == 0
                  and not i.startswith("data-"))

    topo = {
        "system": "desuctools",
        "root": {"id": "sys", "name": "desuctools", "kind": "system", "children": children},
        "edges": [{"source": s, "target": t, "kind": k} for s, t, k in sorted(edges)],
        "entryPoints": sorted(entry),
        "deadEnds": dead,
        "observations": [],
        "flows": [],
        "_dynamic_calls": {"counts": dict(dynamic), "examples": dyn_examples},
        "_edge_examples": {f"{s}->{t}": v[:3] for (s, t), v in edge_examples.items()},
    }
    # keep hand-written observations/flows/descriptions on rerun
    if OUT.exists():
        old = json.loads(OUT.read_text(encoding="utf-8"))
        topo["observations"] = old.get("observations", [])
        topo["flows"] = old.get("flows", [])
        desc = {}
        walk(old["root"], lambda n: n.get("description") and desc.__setitem__(n["id"], n["description"]))
        walk(topo["root"], lambda n: n["id"] in desc and n.__setitem__("description", desc[n["id"]]))
    OUT.write_text(json.dumps(topo, ensure_ascii=False, indent=1), encoding="utf-8")

    # Summary
    kinds = defaultdict(int)
    for _, _, k in edges:
        kinds[k] += 1
    print(f"leaves: {len(leaf_ids)} ({len(meta)} code, {len(DATASETS)} datasets, {len(hosts)} hosts)")
    print(f"functions defined: {len(defs)}; exports: {len(exports)}; S3 methods: {len(s3)}")
    print("edges:", dict(kinds))
    print("entry points:", len(entry))
    print("dead ends:", dead)
    print("dynamic call sites:", dict(dynamic))
    for e in dyn_examples:
        print("   ", e)
    print("edges (source -> target [kind]):")
    for s, t, k in sorted(edges):
        ex = edge_examples.get((s, t), [""])[0]
        print(f"  {s} -> {t} [{k}] {ex}")
    print(f"wrote {OUT}")


def leaf(i, meta, src):
    kind, f = meta[i]
    loc = sum(1 for l in src[i].splitlines() if l.strip() and not l.lstrip().startswith("#"))
    return {"id": i, "name": f.split("/")[-1], "kind": kind, "language": "r", "loc": loc, "file": f}


def slug(s):
    return re.sub(r"[^a-z0-9]+", "-", s.lower().encode("ascii", "ignore").decode()).strip("-")


def walk(n, fn):
    fn(n)
    for c in n.get("children", []):
        walk(c, fn)


if __name__ == "__main__":
    main()
