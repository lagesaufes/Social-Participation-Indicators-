import csv, openpyxl, unicodedata, sys, collections
W=sys.argv[1]; S2=sys.argv[2]
def norm(s): return unicodedata.normalize('NFKD', str(s)).encode('ascii','ignore').decode().lower().strip()
alias={'afonso':'Afonso Claudio','aguia branca':'Aguia Branca','laranja':'Laranja da Terra','governador':'Governador Lindemberg','sao domingos':'Sao Domingos do Norte','sao roque':'Sao Roque do Canaa','sao gabriel':'Sao Gabriel da Palha','venda nova':'Venda Nova do Imigrante','iuna':'Iuna','jaguare':'Jaguare','itaguacu':'Itaguacu','conceicao da barra':'Conceicao da Barra'}
def canon(n):
    k=norm(n)
    if k in alias: return alias[k]
    return n if n else n
off=collections.defaultdict(dict)
for r in csv.DictReader(open(W+'/data/official_indicators_parsed.csv',encoding='utf-8')):
    m=canon(r['sheet'])
    # normalise accented names
    off[(norm(m),r['stage'])][r['ind']]=r
wb=openpyxl.load_workbook(S2,data_only=True); ws=wb.worksheets[0]
hdr=[c.value for c in ws[1]]
s2={norm(r[0]):dict(zip(hdr,r)) for r in ws.iter_rows(min_row=2,values_only=True) if r[0]}
forms=collections.defaultdict(dict)
for r in csv.DictReader(open(W+'/data/forms_parsed.csv',encoding='utf-8')):
    forms[(norm(r['municipality']),r['stage'])][r['item']]=r
sfx={'PD':'_D','PPA':'_PPA','PH':'_PH'}
print('=== attendance check: header(AVALIAÇÕES) | official RI3 num | S2-derived')
for mun in s2:
    for st in ('PD','PPA','PH'):
        k=(mun,st)
        o=off.get(k,{}).get('IR3'); f=forms.get(k,{}).get('MI_item')
        val=s2[mun].get('RI3'+sfx[st])
        s2att=None
        if val not in (None,''): s2att=round(float(val)*s2[mun]['Populacao']/100,1)
        if st=='PD': s2att=s2[mun]['TotalPresentes']
        onum=None
        if o and o['num'] not in ('',None):
            try: onum=float(o['num'])
            except: pass
        hdrn=int(f['header_attendees']) if f and f['header_attendees'] else None
        vals=[x for x in (hdrn,onum,s2att) if x is not None]
        if s2att is None and onum is None: continue
        if len(set(round(v) for v in vals))>1:
            print(f'{mun:26s} {st:3s} header={hdrn} official={onum} S2={s2att}')
print('=== MI/CCI numerator check: AVALIAÇÕES yes | official num | S2 numerator (ratio*att)')
for mun in s2:
    for st in ('PD','PPA','PH'):
        k=(mun,st); f=forms.get(k)
        o=off.get(k,{})
        if not f: continue
        for ind,item in (('IMR','MI_item'),('ICC','CCI_item')):
            y=f[item]['yes'] if item in f else None
            on=o.get(ind,{}).get('num')
            col=('MI' if ind=='IMR' else 'CCI')+sfx[st]
            v=s2[mun].get(col); s2num=None
            att=s2[mun]['TotalPresentes'] if st=='PD' else None
            # attendance of record via official RI3 or S2
            if v not in (None,''):
                try:
                    a=o.get('IR3',{}).get('num'); a=float(a) if a not in (None,'') else None
                except: a=None
                if st=='PD': a=s2[mun]['TotalPresentes']
                if a: s2num=round(float(v)*a,2)
            try: onf=float(on) if on not in (None,'') else None
            except: onf=None
            yi=int(y) if y is not None else None
            cands=[x for x in (yi,onf,s2num) if x is not None]
            if cands and len(set(round(c) for c in cands))>1:
                print(f'{mun:26s} {st:3s} {ind} AVAL.yes={yi} official={onf} S2~={s2num}')
