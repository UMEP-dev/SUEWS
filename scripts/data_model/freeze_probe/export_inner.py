import json, sys, inspect, hashlib, typing
import pydantic
from pydantic import BaseModel
try:
    from supy.data_model.core import SUEWSConfig
except Exception:
    from supy.data_model import SUEWSConfig

schema = SUEWSConfig.model_json_schema()
opened=[]
def close(node, name):
    if isinstance(node, dict):
        if node.get("type")=="object" and "properties" in node:
            ap=node.get("additionalProperties")
            if ap is None or ap is True:
                if ap is True: opened.append(name)
                node["additionalProperties"]=False
        for k,v in node.items(): close(v, name)
    elif isinstance(node, list):
        for v in node: close(v, name)
close({k:v for k,v in schema.items() if k!="$defs"}, "<root>")
for n,d in schema.get("$defs",{}).items(): close(d,n)

seen={}
def types(a):
    out=[a]
    for x in typing.get_args(a): out+=types(x)
    return out
def walk(cls):
    if cls in seen: return
    seen[cls]=1
    for f in cls.model_fields.values():
        for t in types(f.annotation):
            if isinstance(t,type) and issubclass(t,BaseModel): walk(t)
walk(SUEWSConfig)
vals=[]
for cls in seen:
    d=cls.__pydantic_decorators__
    for kind, group in (("field",d.field_validators),("model",d.model_validators)):
        for n,v in group.items():
            if v.info.mode in ("before","wrap","plain"):
                try: src=inspect.getsource(v.func)
                except Exception: src=""
                vals.append({"model":cls.__name__,"validator":n,"kind":kind,"mode":v.info.mode,
                  "fields":list(getattr(v.info,"fields",()) or ()),"sha256":hashlib.sha256(src.encode()).hexdigest()})
json.dump({"schema":schema,"opened":opened,"validators":vals,"pydantic":pydantic.VERSION}, open(sys.argv[1],"w"), indent=1, sort_keys=True)
print(len(schema.get("$defs",{})), "defs;", len(opened),"opened;", len(vals),"before/wrap validators")
