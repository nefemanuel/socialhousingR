"""Build the small real-data samples shipped in inst/extdata/samples.

Every figure is copied unchanged from the published files (Open Government
Licence v3.0) for London: all 33 authorities for the Local Authority
Housing Statistics, the 14 Inner London boroughs for the larger files. They let the help-page
examples run without a download. Run from the package root:

    python3 data-raw/build_samples.py <folder holding the published files>
"""
import csv, json, sys, os, zipfile, gzip
import openpyxl

src = sys.argv[1]
out = "inst/extdata/samples"
lk = list(csv.DictReader(open("inst/extdata/la_lookup.csv")))
inner = {r["current_code"] for r in lk if r["county_name"] == "Inner London"}
names = {r["la_name"] for r in lk if r["current_code"] in inner}
# The LAHS sample covers all 33 London authorities, so that published London
# figures can be reproduced from it; the larger files keep to Inner London.
london = {r["current_code"] for r in lk if r["region_name"] == "London"}

# Local Authority Housing Statistics: chosen variables, every year.
keep = ("a1a a2ia a4c a4d b2aa b2ab b2ac b2fa b2faaa cc1a cc1aa cc1ab cc1aab cc1ac cc1ad cc5a "
        "d10a e1a e2aa e2ab e2ac e2ad e2ae e2bc e2cc e2da e2db e2dc e2dd e2de g2a h5a h6a h9a h11a").split()
rows = list(csv.reader(open(os.path.join(src, "lahs.csv"), encoding="utf-8-sig")))
head = rows[0]
ids = [i for i, h in enumerate(head) if not (h[:1].islower() and any(c.isdigit() for c in h)) or h in ("local_authority", "local_authority_code", "status", "region_name", "region_code", "metropolitan_county_name", "metropolitan_county_code", "county_name", "county_code")]
ids = [i for i in range(len(head)) if i < head.index("status") + 1]
cols = ids + [head.index(k) for k in keep if k in head]
code_i = head.index("LAD24CD")
with open(os.path.join(out, "lahs_london.csv"), "w", newline="", encoding="utf-8") as f:
    w = csv.writer(f); w.writerow([head[i] for i in cols])
    n = 0
    for r in rows[1:]:
        if r[code_i] in london: w.writerow([r[i] for i in cols]); n += 1
print("lahs rows", n, "cols", len(cols))

# Affordable housing supply: from 2010-11.
rows = list(csv.reader(open(os.path.join(src, "AHS_199192_to_202425_open_data.csv"), encoding="latin-1")))
head = rows[0]; ci = head.index("LA code 202425"); yi = head.index("Year")
with open(os.path.join(out, "supply_inner_london.csv"), "w", newline="", encoding="utf-8") as f:
    w = csv.writer(f); w.writerow(head); n = 0
    for r in rows[1:]:
        if r[ci] in inner and int(r[yi][:4]) >= 2010: w.writerow(r); n += 1
print("supply rows", n)

# Sales and demolitions.
rows = list(csv.reader(open(os.path.join(src, "sales.csv"), encoding="utf-8-sig")))
head = rows[0]; ci = head.index("LAD24CD") if "LAD24CD" in head else head.index("LA_Code")
with open(os.path.join(out, "sales_inner_london.csv"), "w", newline="", encoding="utf-8") as f:
    w = csv.writer(f); w.writerow(head); n = 0
    for r in rows[1:]:
        if r[ci] in inner: w.writerow(r); n += 1
print("sales rows", n)

# Regulator of Social Housing trend workbook: England, London and the boroughs.
wb = openpyxl.load_workbook(os.path.join(src, "PRP_LA_TREND_TOOL_2017-26_FINAL_V1.0.xlsx"), read_only=True, data_only=True)
visible = [s for s in wb.sheetnames if "trend tool" in s][0]
new = openpyxl.Workbook(); ws = new.active; ws.title = visible
ws["A1"] = "Sample of the Regulator of Social Housing PRP local authority trend tool: England, London and the Inner London boroughs. Figures unchanged."
for name in [s for s in wb.sheetnames if s.startswith("Y_")]:
    s = new.create_sheet(name); s.sheet_state = "veryHidden"
    for i, r in enumerate(wb[name].iter_rows(values_only=True)):
        if i == 0 or r[0] in inner or r[1] in ("England", "London"): s.append(list(r[:33]))
new.save(os.path.join(out, "rsh_inner_london.xlsx"))

# Boundaries.
g = json.load(open(os.path.join(src, "boundaries_la.geojson")))
g["features"] = [f for f in g["features"] if f["properties"]["LAD24CD"] in inner]
def rnd(x): return [rnd(v) for v in x] if isinstance(x, list) else round(x, 4)
for f in g["features"]: f["geometry"]["coordinates"] = rnd(f["geometry"]["coordinates"])
json.dump(g, open(os.path.join(out, "boundaries_inner_london.geojson"), "w"), separators=(",", ":"))
print("boundaries", len(g["features"]))
