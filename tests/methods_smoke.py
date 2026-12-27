"""Runs every calculation type once through the real worker and prints the key figures."""
import json, subprocess, sys, tempfile, os, glob, time, csv
root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
R = sorted(glob.glob(os.path.expandvars(r"%LOCALAPPDATA%\Programs\R\R-*\bin\Rscript.exe")) + glob.glob(r"C:\Program Files\R\R-*\bin\Rscript.exe"))[-1]
rows = list(csv.reader(open(os.path.join(root, "samples", "corporate_reputation.csv"), encoding="utf8")))
cols, data = rows[0], [["" if v in ("NA", "-99") else v for v in r] for r in rows[1:]]
tmp = tempfile.mkdtemp(); csvp = os.path.join(tmp, "d.csv").replace("\\", "/")
csv.writer(open(csvp, "w", newline="")).writerows(data)
con = lambda n, p, k, mode="A": dict(name=n, mode=mode, indicators=[f"{p}{i}" for i in range(1, k + 1)] if k > 1 else [p])
simple = dict(constructs=[con("COMP", "comp_", 3), con("LIKE", "like_", 3), con("CUSA", "cusa", 1), con("CUSL", "cusl_", 3)],
              paths=[["COMP", "CUSA"], ["COMP", "CUSL"], ["LIKE", "CUSA"], ["LIKE", "CUSL"], ["CUSA", "CUSL"]], interactions=[], copulas=[["CUSA", "CUSL"], ["LIKE", "CUSL"]])
full = dict(constructs=[con("QUAL", "qual_", 8, "B"), con("PERF", "perf_", 5, "B")] + simple["constructs"], paths=[["QUAL", "COMP"], ["PERF", "COMP"], ["QUAL", "LIKE"], ["PERF", "LIKE"]] + simple["paths"], interactions=[])
mod = dict(simple, constructs=simple["constructs"] + [con("SC", "switch_", 4)], interactions=[dict(name="SC x CUSA", factors=["CUSA", "SC"], target="CUSL")])
quad = dict(simple, interactions=[dict(name="QE (LIKE)", factors=["LIKE", "LIKE"], target="CUSL")])
g = dict(group="servicetype", valuesA=[1], valuesB=[2])
cases = [("pls", full, {}), ("pls", simple, dict(consistent=True)), ("pls", mod, {}), ("pls", quad, {}), ("pls", simple, dict(scheme="pca")), ("pls", simple, dict(missing="casewise")),
  ("bootstrap", simple, dict(subsamples=1000, complete=True)), ("bootstrap", mod, dict(subsamples=500, ci="bca")), ("bootstrap", simple, dict(subsamples=300, ci="studentized", tails="one", consistent=True)),
  ("predict", full, {}), ("predict", mod, dict(reps=2)), ("blindfolding", simple, {}), ("ipma", simple, dict(target="CUSL")), ("mga", simple, dict(subsamples=500, **g)), ("permutation", simple, dict(permutations=300, **g)),
  ("fimix", simple, dict(segments=2, upto=3)), ("pos", simple, dict(segments=2)), ("cta", full, dict(subsamples=500)), ("nca", simple, dict(target="CUSL", permutations=300)), ("copula", simple, dict(subsamples=300)),
  ("process", mod, dict(subsamples=500, center="mean")), ("gsca", simple, dict(subsamples=200)), ("cbsem", simple, {}), ("cbsem", simple, dict(bootstrap=True, subsamples=200)), ("cbsem", simple, dict(cfa=True)), ("cbsem_mga", simple, g),
  ("regression", None, dict(dependent="cusl_1", independent=["comp_1", "like_1"], bootstrap=True, subsamples=300)), ("regression", None, dict(dependent="bin", independent=["comp_1", "like_1"], logistic=True)),
  ("pca", None, dict(variables=[f"comp_{i}" for i in (1, 2, 3)] + [f"like_{i}" for i in (1, 2, 3)])), ("power", None, {}), ("describe", None, {})]
ci = cols.index("cusa"); cols2 = cols + ["bin"]
csv.writer(open(csvp, "w", newline="")).writerows([r + ["1" if float(r[ci] or 0) >= 6 else "0"] for r in data])
only = sys.argv[1:]; bad = 0
for calc, model, st in cases:
    if only and calc not in only: continue
    a, b = os.path.join(tmp, "q.json"), os.path.join(tmp, "r.json")
    json.dump(dict(calc=calc, model=model, settings=st, columns=cols2, csv=csvp), open(a, "w", encoding="utf8")); t = time.time()
    p = subprocess.run([R, os.path.join(root, "engine", "worker.R"), os.path.join(root, "engine"), a, b], capture_output=True, text=True, encoding="utf8", errors="replace")
    try: r = json.load(open(b, encoding="utf8"))
    except Exception: r = dict(ok=False, error="no response: " + p.stderr[-600:])
    if os.path.exists(b): os.remove(b)
    if not r["ok"]: bad += 1; print("FAIL", calc, st, r["error"]); continue
    print(f"ok   {calc:12} {time.time()-t:5.1f}s sections={len(r['sections'])}", r.get("warning") or "")
    if "-v" in os.environ.get("V", ""):
        for s in r["sections"][:4]:
            for k in s["blocks"][:2]:
                if k["kind"] == "table" and len(k["rows"]) < 40:
                    print("   ", s["name"], "|", k["name"], k["columns"])
                    for i, rn in enumerate(k["rows"][:8]): print("       ", rn[:44], [round(c[i], 3) if isinstance(c[i], (int, float)) else c[i] for c in k["cells"]])
print("failures:", bad); sys.exit(bad > 0)
