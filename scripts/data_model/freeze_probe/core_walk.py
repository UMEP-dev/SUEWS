import json, sys, inspect, hashlib
try:
    from supy.data_model.core import SUEWSConfig
except Exception:
    from supy.data_model import SUEWSConfig
cs = SUEWSConfig.__pydantic_core_schema__
found = {}
SRC = {}
seen = set()
def fn_id(f):
    f0 = getattr(f, "__func__", f)
    mod = getattr(f0, "__module__", "?"); qn = getattr(f0, "__qualname__", repr(f0))
    try: src = inspect.getsource(f0)
    except Exception: src = ""
    SRC[(mod, qn)] = src
    return mod, qn, hashlib.sha256(src.encode()).hexdigest()[:12]
def walk(node, owner):
    if isinstance(node, dict):
        if id(node) in seen: return
        seen.add(id(node))
        t = node.get("type")
        if t == "model": owner = getattr(node.get("cls"), "__name__", owner)
        if t in ("function-before", "function-wrap", "function-plain"):
            fd = node.get("function")
            f = fd.get("function") if isinstance(fd, dict) else fd
            if f is not None:
                k = fn_id(f) + (t,)
                found.setdefault(k, set()).add(owner)
        for k2, v in node.items():
            if k2 in ("serialization", "serialization_schema"): continue
            walk(v, owner)
        if t == "enum" and node.get("missing") is not None:
            found.setdefault(fn_id(node["missing"]) + ("enum-missing",), set()).add(owner)
    elif isinstance(node, (list, tuple)):
        for v in node: walk(v, owner)
walk(cs, "SUEWSConfig")
out = [dict(module=k[0], qualname=k[1], sha=k[2], kind=k[3], owners=sorted(v)) for k, v in sorted(found.items())]
json.dump(out, open(sys.argv[1], "w"), indent=1)
print(len(out), "distinct functions;", len({(o['module'],o['qualname']) for o in out}), "distinct names")

if len(sys.argv) > 2:
    with open(sys.argv[2], "w") as fh:
        for (m, q), src in sorted(SRC.items()):
            fh.write(f"##### {m}.{q} {hashlib.sha256(src.encode()).hexdigest()[:12]}\n{src}\n")
