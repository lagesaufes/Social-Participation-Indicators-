# Parse AVALIAÇÕES.xlsx (evaluation-form tallies) into a tidy table.  Provenance script (Python), not needed to reproduce statistics.
import openpyxl, re, csv, sys, unicodedata
src, out = sys.argv[1], sys.argv[2]
def norm(s): return unicodedata.normalize('NFKD', str(s)).encode('ascii','ignore').decode().lower().strip()
def num(v):
    if v is None: return 0
    s=str(v).replace('\xa0',' ').strip()
    if s in ('','-'): return 0
    try: return int(float(s))
    except: return 0
sheetmap={'afonso claudio ok':'Afonso Claudio','aguia branca ok':'Aguia Branca','alto rio novo':'Alto Rio Novo','baixo guandu':'Baixo Guandu','colatina ok':'Colatina','governador':'Governador Lindemberg','itarana ok':'Itarana','itaguacu':'Itaguacu','laranja':'Laranja da Terra','mantenopolis ok':'Mantenopolis','marilandia ok':'Marilandia','sao domingos ok':'Sao Domingos do Norte','sao gabriel ok':'Sao Gabriel da Palha','sao roque do canaa ok':'Sao Roque do Canaa','pancas ok':'Pancas','vila valerio ok':'Vila Valerio','alegre':'Alegre','iuna':'Iuna','m.f':'Muniz Freire','sooretama':'Sooretama','nova venecia':'Nova Venecia','marataizes':'Marataizes','pinheiros':'Pinheiros','d.m':'Domingos Martins','jaguare':'Jaguare','castelo':'Castelo','c.b':'Conceicao da Barra'}
wb=openpyxl.load_workbook(src,data_only=True)
rows=[]
for ws in wb.worksheets:
    key=norm(ws.title)
    if key=='regional': continue
    mun=sheetmap.get(key)
    if not mun: print('UNMAPPED SHEET',ws.title); continue
    stage=None; header_n=None; block=[]
    def flush():
        pass
    for r in ws.iter_rows(values_only=True):
        a=r[0]
        if a is None: continue
        t=norm(a)
        m=re.match(r'^(diagnostico|ppa|audiencia publica)\s*-\s*(\d+)?',t)
        if m:
            stage={'diagnostico':'PD','ppa':'PPA','audiencia publica':'PH'}[m.group(1)]
            header_n=int(m.group(2)) if m.group(2) else None
            continue
        if stage is None: continue
        vals=[num(x) for x in r[1:5]]
        # Wave-1 items
        item=None
        if stage=='PD' and 'esclarecer' in t: item='CCI_item'
        elif stage=='PD' and 'pretende voltar' in t: item='MI_item'
        elif stage=='PPA' and 'esclareceu' in t: item='CCI_item'
        elif stage=='PPA' and 'mobilizado' in t: item='MI_item'
        elif stage=='PH' and 'esclareceu' in t: item='CCI_item'
        elif stage=='PH' and 'motivado' in t: item='MI_item'
        # Wave-2 (SEDURB) diagnosis form
        elif stage=='PD' and 'linguagem foi acessivel' in t: item='CCI_item'
        elif stage=='PD' and 'despertou interesse' in t: item='MI_item'
        elif stage=='PD' and 'programacao atendeu' in t: item='W2_expectations'
        elif stage=='PD' and 'carga horaria' in t: item='W2_workload'
        elif stage=='PD' and 'conteudo apresentado estava de acordo' in t: item='W2_content_fit'
        if item:
            rows.append([mun,stage,header_n,item,str(a).strip()[:90],vals[0],vals[1],vals[2],vals[3],sum(vals)])
with open(out,'w',newline='',encoding='utf-8') as f:
    w=csv.writer(f); w.writerow(['municipality','stage','header_attendees','item','question_text_pt','yes','no','partly','not_answered_or_illegible','forms_returned']); w.writerows(rows)
print(len(rows),'rows written')
