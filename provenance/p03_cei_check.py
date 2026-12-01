import csv, re, openpyxl, unicodedata, sys, collections
W=sys.argv[1]; S2=sys.argv[2]
def norm(s): return unicodedata.normalize('NFKD', str(s)).encode('ascii','ignore').decode().lower().strip()
alias={'afonso':'afonso claudio','aguia branca':'aguia branca','laranja':'laranja daterra','governador':'governador lindemberg','sao domingos':'sao domingos do norte','sao roque':'sao roque do canaa','sao gabriel':'sao gabriel da palha','venda nova':'venda nova do imigrante','conceicao da barra':'conceicao da barra'}
wb=openpyxl.load_workbook(S2,data_only=True); ws=wb.worksheets[0]
hdr=[c.value for c in ws[1]]
s2={norm(r[0]):dict(zip(hdr,r)) for r in ws.iter_rows(min_row=2,values_only=True) if r[0]}
sfx={'PD':'_D','PPA':'_PPA','PH':'_PH'}
def comp(text):
    t=norm(text)
    parts=[]
    for m in re.finditer(r'(\d+)\s*(cartaze?s?|flyers?|convites?|ligacoes|telefonemas|ligacoe)',t):
        parts.append((int(m.group(1)),m.group(2)))
    return parts
n_ok=n_bad=0; out=[]
for r in csv.DictReader(open(W+'/data/official_indicators_parsed.csv',encoding='utf-8')):
    if r['ind']!='IEC': continue
    k=norm(r['sheet']); k=alias.get(k,k)
    if k not in s2: 
        for kk in s2:
            if kk.startswith(k): k=kk
    try: den=float(r['den']); num=float(r['num'])
    except: continue
    parts=comp(r['formula']); ssum=sum(p[0] for p in parts)
    v=s2[k].get('CEI'+sfx[r['stage']])
    s2den=None
    if v not in (None,'') and float(v)>0:
        att = s2[k]['TotalPresentes'] if r['stage']=='PD' else None
        s2den = num/float(v)
    flag=[]
    if parts and abs(ssum-den)>0.5: flag.append(f'text-sum {ssum}!=den {den:.0f}')
    if s2den and abs(s2den-den)>0.6: flag.append(f'S2-den {s2den:.1f}!=den {den:.0f}')
    if flag: out.append(f"{k:24s}{r['stage']:4s} num={num:.0f} den={den:.0f} text={ssum if parts else 'NA'} | "+'; '.join(flag))
print(len(out),'IEC cells flagged'); print('\n'.join(out))
