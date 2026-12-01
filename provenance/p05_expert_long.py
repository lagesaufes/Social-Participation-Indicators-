"""Reshape the expert-panel workbook (planilha_dados_GF.xlsx, sheet 'outros') to a long CSV with anonymised evaluator IDs.
Also checks that the sheet 'IPS' (item means used for the former Fig. 1) equals the mean of the individual ratings."""
import csv, re, sys, openpyxl

src, out = sys.argv[1], sys.argv[2]
wb = openpyxl.load_workbook(src, data_only=True)
raw = wb['outros']
ips = wb['IPS']
hdr = [str(c.value).replace(' ', '') for c in raw[1]]
rows = [[c for c in r] for r in raw.iter_rows(min_row=2, values_only=True)]
rows = [r for r in rows if any(v is not None for v in r)]
stmts = ['CC1', 'CC2', 'CC3', 'OC1', 'OC2', 'OC3', 'OC4', 'UT1', 'UT2', 'UT3', 'UT4']
assert len(rows) == 11, len(rows)
long = []
na = 0
for j, h in enumerate(hdr):
    m = re.match(r'^A(\d+)_(\w+)$', h)
    if not m:
        continue
    ev, ind = int(m.group(1)), m.group(2)
    for i, r in enumerate(rows):
        v = r[j]
        if v is None or str(v).strip() == '':
            na += 1
            v = ''
        long.append([f'E{ev:02d}', stmts[i], stmts[i][:2], ind, v])
with open(out, 'w', newline='', encoding='utf-8') as f:
    w = csv.writer(f)
    w.writerow(['evaluator', 'statement', 'domain', 'indicator', 'rating'])
    w.writerows(long)
print('rows', len(long), 'missing', na)
# consistency with the 'IPS' sheet
ih = [c.value for c in ips[1]]
ir = [r for r in ips.iter_rows(min_row=2, values_only=True) if any(v is not None for v in r)]
bad = 0
for k, ind in enumerate(ih):
    if ind is None:
        continue
    for i, r in enumerate(ir[:11]):
        vals = [x[4] for x in long if x[3] == str(ind).strip() and x[1] == stmts[i] and x[4] != '']
        if not vals:
            continue
        mean = sum(float(v) for v in vals) / len(vals)
        if r[k] is not None and abs(mean - float(r[k])) > 0.051:
            bad += 1
            print('mismatch', ind, stmts[i], round(mean, 2), r[k])
print('IPS sheet mismatches:', bad)
