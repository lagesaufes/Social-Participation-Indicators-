"""How attendees learned about the meeting (second-wave diagnosis forms only; 11 municipalities)."""
import openpyxl, csv, sys, unicodedata

src, out = sys.argv[1], sys.argv[2]


def norm(s):
    return unicodedata.normalize('NFKD', str(s)).encode('ascii', 'ignore').decode().lower().strip(' :')


sheetmap = {'alegre': 'Alegre', 'iuna': 'Iúna', 'm.f': 'Muniz Freire', 'sooretama': 'Sooretama', 'nova venecia': 'Nova Venécia',
            'marataizes': 'Marataízes', 'pinheiros': 'Pinheiros', 'd.m': 'Domingos Martins', 'jaguare': 'Jaguaré',
            'castelo': 'Castelo', 'c.b': 'Conceição da Barra'}
chan = {'cartazes': 'posters', 'e-mail': 'e-mail', 'carro de som': 'sound car', 'flyers': 'flyers', 'telefonemas': 'phone calls',
        'amigos': 'friends', 'outros': 'other', 'nao declarou': 'not declared'}
wb = openpyxl.load_workbook(src, data_only=True)
rows = []
for ws in wb.worksheets:
    k = norm(ws.title)
    if k not in sheetmap:
        continue
    att = None
    for r in ws.iter_rows(values_only=True):
        a = r[0]
        if a is None:
            continue
        t = norm(a)
        if t.startswith('diagnostico'):
            digits = ''.join(ch for ch in str(a).split('-')[-1] if ch.isdigit())
            att = int(digits) if digits else None
        if t in chan and r[1] is not None:
            try:
                rows.append([sheetmap[k], att, chan[t], int(r[1])])
            except Exception:
                pass
with open(out, 'w', newline='', encoding='utf-8') as f:
    w = csv.writer(f)
    w.writerow(['municipality', 'attendees', 'channel', 'respondents'])
    w.writerows(rows)
tot = {}
for m, a, c, n in rows:
    tot[c] = tot.get(c, 0) + n
sys.stdout.reconfigure(encoding='utf-8')
print(len(rows), 'rows; municipalities:', len({r[0] for r in rows}))
print(tot, 'sum', sum(tot.values()))
