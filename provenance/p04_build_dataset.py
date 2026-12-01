"""Build the reconciled municipality x stage dataset from primary/secondary sources.
Provenance script (Python). The statistical analysis (R) starts from the CSV files written here.
Source hierarchy (documented in decision_log.csv):
  attendance       : dissertation tables 8-1/8-2/8-3 (== S2 TotalPresentes for PD; official RI3 numerators for PPA/PH; Venda Nova PPA = 31)
  MI/CCI numerators: evaluation-form tallies > official calculation sheets > S2
  RI1/RI2/TRI counts, CEI numerator/denominator: official calculation sheets; S2 values kept as an alternative
  population       : IBGE estimate for the reference year (2014 first wave, 2016 second wave)
Indicators are always recomputed from counts (cached result cells are ignored).
"""
import csv, json, sys, unicodedata, collections, openpyxl

W = sys.argv[1]      # work folder
S2P = sys.argv[2]    # planilha_dados.xlsx (source of S2)
OVP = sys.argv[3]    # public hearing representativeness workbook


def norm(s):
    return unicodedata.normalize('NFKD', str(s)).encode('ascii', 'ignore').decode().lower().strip()


CANON = [
    ('afonso claudio', 'Afonso Cláudio', 1), ('aguia branca', 'Águia Branca', 1), ('alegre', 'Alegre', 2),
    ('alto rio novo', 'Alto Rio Novo', 1), ('baixo guandu', 'Baixo Guandu', 1), ('castelo', 'Castelo', 2),
    ('colatina', 'Colatina', 1), ('conceicao da barra', 'Conceição da Barra', 2), ('domingos martins', 'Domingos Martins', 2),
    ('governador lindemberg', 'Governador Lindenberg', 1), ('itaguacu', 'Itaguaçu', 1), ('itarana', 'Itarana', 1),
    ('iuna', 'Iúna', 2), ('jaguare', 'Jaguaré', 2), ('laranja da terra', 'Laranja da Terra', 1),
    ('mantenopolis', 'Mantenópolis', 1), ('marataizes', 'Marataízes', 2), ('marilandia', 'Marilândia', 1),
    ('muniz freire', 'Muniz Freire', 2), ('nova venecia', 'Nova Venécia', 2), ('pancas', 'Pancas', 1),
    ('pinheiros', 'Pinheiros', 2), ('sao domingos do norte', 'São Domingos do Norte', 1),
    ('sao gabriel da palha', 'São Gabriel da Palha', 1), ('sao roque do canaa', 'São Roque do Canaã', 1),
    ('sooretama', 'Sooretama', 2), ('venda nova do imigrante', 'Venda Nova do Imigrante', 1),
    ('viana', 'Viana', 1), ('vila valerio', 'Vila Valério', 1)]
KEYS = [c[0] for c in CANON]
DISP = {c[0]: c[1] for c in CANON}
WAVE = {c[0]: c[2] for c in CANON}
ALIAS = {'afonso': 'afonso claudio', 'governador': 'governador lindemberg', 'laranja': 'laranja da terra',
         'laranja daterra': 'laranja da terra', 'sao domingos': 'sao domingos do norte',
         'sao gabriel': 'sao gabriel da palha', 'sao roque': 'sao roque do canaa',
         'venda nova': 'venda nova do imigrante', 'governador lindenberg': 'governador lindemberg'}


def key(n):
    k = norm(n)
    k = ALIAS.get(k, k)
    if k in KEYS:
        return k
    for kk in KEYS:
        if kk.startswith(k):
            return kk
    raise KeyError(n)


STG = ['PD', 'PPA', 'PH']
SF = {'PD': '_D', 'PPA': '_PPA', 'PH': '_PH'}
log = []


def L(m, st, var, used, alts, rule, confirm='N'):
    log.append(dict(municipality=DISP[m], stage=st, variable=var, value_used=used, alternatives=alts,
                    rule=rule, author_confirmation_needed=confirm))


def fnum(x):
    try:
        if x in (None, ''):
            return None
        return float(x)
    except Exception:
        return None


# ---------------- load sources
off = collections.defaultdict(dict)
for r in csv.DictReader(open(W + '/data/official_indicators_parsed.csv', encoding='utf-8')):
    off[(key(r['sheet']), r['stage'])][r['ind']] = r
wb = openpyxl.load_workbook(S2P, data_only=True)
ws = wb.worksheets[0]
hdr = [c.value for c in ws[1]]
s2 = {key(r[0]): dict(zip(hdr, r)) for r in ws.iter_rows(min_row=2, values_only=True) if r[0]}
forms = collections.defaultdict(dict)
for r in csv.DictReader(open(W + '/data/forms_parsed.csv', encoding='utf-8')):
    forms[(key(r['municipality']), r['stage'])][r['item']] = r
ibge = {norm(v['name']): v for v in json.load(open(W + '/data/ibge_population_ES.json', encoding='utf-8')).values()}


def ibge_pop(k, yr):
    nm = {'governador lindemberg': 'governador lindenberg'}.get(k, k)
    return int(ibge[nm][str(yr)])


def onum(k, st, ind, field):
    return fnum(off.get((k, st), {}).get(ind, {}).get(field))


# ---------------- PH overlap workbook
# Each sheet holds, for the hearing of the municipality, the number of attendees who had also attended the diagnosis (PD), the planning
# stage (PPA), both, or neither. Only the FIRST block of a sheet is used (the hearing of the municipality); a later block headed
# "REUNIAO EM COLATINA" (Afonso Claudio, Sao Domingos do Norte) refers to the small delegation at the joint hearing and is ignored.
# Attendees with an earlier stage = PD + PPA - both; sheet total = earlier + none (the total cell is absent in some sheets).
ovl = {}
wbo = openpyxl.load_workbook(OVP, data_only=True)
for wsx in wbo.worksheets:
    t = norm(wsx.title)
    if t in ('regional', 'abertura conferencia', 'graficos regional'):
        continue
    k = key(wsx.title.strip())          # raises KeyError for an unmatched sheet: no silent drops
    rows = [r for r in wsx.iter_rows(values_only=True) if any(v is not None for v in r)]
    d = {}
    seen = False
    for r in rows:
        a = norm(r[0]) if r[0] is not None else ''
        if seen and (a.startswith('presentes das fases') or a.startswith('reuniao em')):
            break
        if a.startswith('presentes das fases'):
            seen = True
            continue
        if not seen:
            continue
        v = fnum(r[1])
        if 'diagnostico' in a:
            d['PD'] = v
        elif 'discussao' in a or 'planos' in a:
            d['PPA'] = v
        elif 'ambas' in a:
            d['both'] = v
        elif 'nenhuma' in a:
            d['none'] = v
        elif a == '' and v is not None and 'total_cell' not in d:
            d['total_cell'] = v
    assert all(x in d for x in ('PD', 'PPA', 'both', 'none')), (wsx.title, d)
    d['earlier'] = d['PD'] + d['PPA'] - d['both']
    d['total'] = d['earlier'] + d['none']
    if 'total_cell' in d:
        assert abs(d['total_cell'] - d['total']) < 0.5, (wsx.title, d)
    ovl[k] = d
assert len(ovl) == 16, sorted(ovl)

# ---------------- stage-level records
recs = []
for k in KEYS:
    for st in STG:
        o = off.get((k, st), {})
        if st == 'PD':
            A = float(s2[k]['TotalPresentes'])
            alt = onum(k, 'PD', 'IR3', 'num')
            if alt is not None and abs(alt - A) > 0.5:
                L(k, st, 'attendees', A, 'official:%g' % alt, 'S2/dissertation count used')
        else:
            A = onum(k, st, 'IR3', 'num')
            if st == 'PPA' and k == 'venda nova do imigrante':
                L(k, st, 'attendees', 31, 'official sheet: 61',
                  'Dissertation table 8-2 reports 31; the official sheet repeats the diagnosis count (61)')
                A = 31.0
        if A is None or A == 0:
            recs.append(dict(municipality=DISP[k], key=k, wave=WAVE[k], stage=st, stage_status='not_recorded'))
            continue
        yr = 2014 if WAVE[k] == 1 else 2016
        P = ibge_pop(k, yr)
        if st == 'PD' and abs(P - float(s2[k]['Populacao'])) > 0.5:
            L(k, 'ALL', 'population', P, 'S2:%d' % int(s2[k]['Populacao']),
              'IBGE estimate for %d (first wave 2014, second wave 2016); S2 value differs from the IBGE series' % yr)
        r = dict(municipality=DISP[k], key=k, wave=WAVE[k], stage=st, stage_status='held_recorded',
                 attendees=A, population=P, population_year=yr)
        for ind, (nc, dc) in {'IR1': ('orgs_rep', 'orgs_total'), 'IR2': ('agencies_rep', 'agencies_total'),
                              'IAT': ('localities_rep', 'localities_total')}.items():
            n_ = onum(k, st, ind, 'num')
            d_ = onum(k, st, ind, 'den')
            r[nc] = n_
            r[dc] = d_
            col = {'IR1': 'RI1', 'IR2': 'RI2', 'IAT': 'TRI'}[ind] + SF[st]
            v = s2[k].get(col)
            if n_ is not None and d_ and v not in (None, ''):
                if abs(n_ / d_ - float(v)) > 1e-6:
                    L(k, st, col, '%g/%g' % (n_, d_), 'S2 ratio %.4f' % float(v),
                      'S2 ratio does not match the counts in the official calculation sheet; counts used', 'N')
        f = forms.get((k, st), {})
        for ind, item, nm in (('IMR', 'MI_item', 'mi'), ('ICC', 'CCI_item', 'cci')):
            yes = None
            src = None
            if item in f:
                yes = float(f[item]['yes'])
                src = 'forms tally'
            on = onum(k, st, ind, 'num')
            col = ('MI' if nm == 'mi' else 'CCI') + SF[st]
            v = s2[k].get(col)
            s2n = float(v) * A if v not in (None, '') else None
            if yes is None and on is not None:
                yes = on
                src = 'official sheet'
            if yes is None and s2n is not None:
                yes = round(s2n)
                src = 'S2'
            r[nm + '_yes'] = yes
            r[nm + '_source'] = src
            others = [x for x in (on, s2n) if x is not None]
            if yes is not None and any(abs(x - yes) > 0.6 for x in others):
                L(k, st, nm.upper() + '_yes', yes,
                  'official:%s; S2~%s' % (on, None if s2n is None else round(s2n, 1)),
                  '%s used (forms tally has priority)' % src, 'N')
            if item in f:
                r[nm + '_forms'] = float(f[item]['forms_returned'])
                r[nm + '_no'] = float(f[item]['no'])
                r[nm + '_partly'] = float(f[item]['partly'])
                r[nm + '_nr'] = float(f[item]['not_answered_or_illegible'])
                r['form_header_attendees'] = float(f[item]['header_attendees']) if f[item]['header_attendees'] else None
            else:
                r[nm + '_forms'] = None
        if st == 'PD' and WAVE[k] == 2:
            r['instrument'] = 'B'
        else:
            r['instrument'] = 'A'
        h = r.get('form_header_attendees')
        if h is not None and abs(h - A) > 0.5:
            L(k, st, 'attendees', A, 'tally sheet header: %g' % h,
              'Header in the tally sheet disagrees with the attendance record; dissertation/official attendance used', 'N')
        for nm in ('mi', 'cci'):
            if r.get(nm + '_forms') is not None and r[nm + '_forms'] > A + 0.5:
                L(k, st, nm.upper() + '_forms', r[nm + '_forms'], 'attendees:%g' % A,
                  'Returned forms exceed recorded attendance; possible attendance under-count (flag kept)', 'Y')
        num = onum(k, st, 'IEC', 'num')
        den = onum(k, st, 'IEC', 'den')
        r['outreach_den_official'] = den
        if st == 'PD':
            raw = sum(float(s2[k][c] or 0) for c in ('Cartazes', 'Flyers', 'Convites', 'Ligacoes'))
            r['posters'] = s2[k]['Cartazes']
            r['flyers'] = s2[k]['Flyers']
            r['invitations'] = s2[k]['Convites']
            r['phone_calls'] = s2[k]['Ligacoes']
            r['outreach_den_raw'] = raw
            if den is not None and abs(den - raw) > 0.5:
                L(k, st, 'outreach_total', den, 'S2 instrument columns sum to %g' % raw,
                  'Official calculation sheet used for the denominator; S2 instrument columns kept as raw record', 'Y')
        r['outreach_total'] = den
        cs = s2[k].get('CEI' + SF[st])
        r['outreach_den_S2'] = (A / float(cs)) if cs not in (None, '') and float(cs) > 0 else None
        if den is not None and r['outreach_den_S2'] is not None and abs(r['outreach_den_S2'] - den) > 0.6 and st != 'PD':
            L(k, st, 'outreach_total', den, 'S2-implied %.1f' % r['outreach_den_S2'],
              'Official calculation sheet (explicit composition where available) used; S2 version kept for sensitivity', 'Y')
        recs.append(r)

for r in recs:
    if r['stage'] == 'PH' and r['key'] in ovl and r.get('stage_status') == 'held_recorded':
        d = ovl[r['key']]
        r['ph_prev_PD'] = d.get('PD')
        r['ph_prev_PPA'] = d.get('PPA')
        r['ph_prev_both'] = d.get('both')
        r['ph_prev_none'] = d.get('none')
        r['ph_overlap_total'] = d.get('total')
        r['ph_overlap_matches_attendance'] = 'TRUE' if abs(d['total'] - r['attendees']) < 0.5 else 'FALSE'
        if r['ph_overlap_matches_attendance'] == 'FALSE':
            L(r['key'], 'PH', 'ph_overlap_total', d['total'], 'recorded attendance %g' % r['attendees'],
              'Earlier-attendance tally (earlier + none) differs from the recorded hearing attendance; tally reported separately and excluded from the main pooled share', 'Y')

for r in recs:
    if r.get('stage_status') != 'held_recorded':
        continue
    A = r['attendees']
    P = r['population']
    r['RI3'] = 100 * A / P
    r['RI1'] = (r['orgs_rep'] / r['orgs_total']) if r.get('orgs_total') else None
    r['RI2'] = (r['agencies_rep'] / r['agencies_total']) if r.get('agencies_total') else None
    r['TRI'] = (r['localities_rep'] / r['localities_total']) if r.get('localities_total') else None
    r['MI'] = r['mi_yes'] / A if r.get('mi_yes') is not None else None
    r['CCI'] = r['cci_yes'] / A if r.get('cci_yes') is not None else None
    r['MI_forms_based'] = (r['mi_yes'] / r['mi_forms']) if r.get('mi_forms') else None
    r['CCI_forms_based'] = (r['cci_yes'] / r['cci_forms']) if r.get('cci_forms') else None
    r['AOI'] = A / r['outreach_total'] if r.get('outreach_total') else None
    r['AOI_S2den'] = A / r['outreach_den_S2'] if r.get('outreach_den_S2') else None
    r['RI1_status'] = 'undefined_no_mapped_organizations' if r.get('orgs_total') == 0 else 'defined'

# meeting dates and venue type (dissertation tables 8-1/8-2/8-3)
cal = {}
for r in csv.DictReader(open(W + '/analysis/calendar.csv', encoding='utf-8')):
    cal[(r['key'], r['stage'])] = r
for r in recs:
    c = cal.get((r['key'], r['stage']))
    if r.get('stage_status') == 'held_recorded':
        assert c is not None, (r['key'], r['stage'])
        r['meeting_date'] = c['meeting_date']
        r['venue_type'] = c['venue_type']
    elif c is not None:
        raise SystemExit('calendar has a meeting for a stage coded not recorded: %s %s' % (r['key'], r['stage']))

cols = ['municipality', 'key', 'wave', 'stage', 'stage_status', 'meeting_date', 'venue_type', 'attendees', 'population', 'population_year',
        'orgs_rep', 'orgs_total', 'agencies_rep', 'agencies_total', 'localities_rep', 'localities_total',
        'mi_yes', 'mi_forms', 'mi_no', 'mi_partly', 'mi_nr', 'mi_source', 'cci_yes', 'cci_forms', 'cci_no',
        'cci_partly', 'cci_nr', 'cci_source', 'instrument', 'form_header_attendees', 'posters', 'flyers',
        'invitations', 'phone_calls', 'outreach_total', 'outreach_den_official', 'outreach_den_raw',
        'outreach_den_S2', 'ph_prev_PD', 'ph_prev_PPA', 'ph_prev_both', 'ph_prev_none', 'ph_overlap_total', 'ph_overlap_matches_attendance',
        'RI1_status', 'RI1', 'RI2', 'RI3', 'TRI', 'MI', 'CCI', 'MI_forms_based', 'CCI_forms_based', 'AOI', 'AOI_S2den']
with open(W + '/data/dataset_stage_level.csv', 'w', newline='', encoding='utf-8') as f:
    w = csv.DictWriter(f, fieldnames=cols, extrasaction='ignore')
    w.writeheader()
    w.writerows(recs)
with open(W + '/data/decision_log.csv', 'w', newline='', encoding='utf-8') as f:
    w = csv.DictWriter(f, fieldnames=list(log[0].keys()))
    w.writeheader()
    w.writerows(log)
held = [r for r in recs if r['stage_status'] == 'held_recorded']
print('records', len(recs), 'held', len(held), 'log entries', len(log))
for st in STG:
    h = [r for r in held if r['stage'] == st]
    print(st, 'n=', len(h), 'attendees=', sum(r['attendees'] for r in h))
print('total attendance', sum(r['attendees'] for r in held))
print('RI1 undefined:', sum(1 for r in held if r['RI1_status'] != 'defined'))
