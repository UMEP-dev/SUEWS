import json, sys, yaml, re, collections
from jsonschema import Draft202012Validator
art=json.load(open(sys.argv[1])); doc=yaml.safe_load(open(sys.argv[2]))
v=Draft202012Validator(art["schema"])
c=collections.Counter(); ex={}
for e in v.iter_errors(doc):
    p=re.sub(r"\.\d+", "[]", ".".join(map(str,e.absolute_path)))
    key=(p, e.validator, e.message[:90])
    c[key]+=1
for k,n in c.most_common(): print(n, k)
print("TOTAL", sum(c.values()))
