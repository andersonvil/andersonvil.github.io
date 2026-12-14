"""Integrate supplied teaching/media resources; retain a source-to-download manifest."""
from pathlib import Path
import json, shutil, tomllib, re, hashlib, zipfile
ROOT=Path(__file__).resolve().parents[1]
SOURCE=ROOT.parent/'andersonvil-academic-os-sources'
records=[]
def copy(src,dest):
    src=Path(src); dest=ROOT/'static'/str(dest).lstrip('/');dest.parent.mkdir(parents=True,exist_ok=True);shutil.copy2(src,dest)
    records.append({'source':str(src.relative_to(SOURCE)), 'url':'/'+dest.relative_to(ROOT/'static').as_posix(),'sha256':hashlib.sha256(src.read_bytes()).hexdigest(),'bytes':src.stat().st_size})
    return '/'+dest.relative_to(ROOT/'static').as_posix()
def resource(src,dest,label,part):
    url=copy(src,dest)
    fmt={'.pdf':'PDF','.py':'Python','.r':'R','.do':'Stata','.ipynb':'Jupyter notebook','.dta':'Stata data','.csv':'CSV','.html':'Interactive HTML','.zip':'ZIP','.md':'Markdown'}.get(src.suffix.lower(),src.suffix[1:].upper())
    return dict(label=label,file=url,part=part,format=fmt,bytes=src.stat().st_size)
def bundle(src,target):
    target=ROOT/'static'/target;target.parent.mkdir(parents=True,exist_ok=True)
    with zipfile.ZipFile(target,'w',zipfile.ZIP_DEFLATED) as z:
        for p in sorted(src.rglob('*')):
            if p.is_file():z.write(p,p.relative_to(src).as_posix())
    return dict(label='Complete folder — supports, code, data and supporting checks',file='/'+target.relative_to(ROOT/'static').as_posix(),format='ZIP',bytes=target.stat().st_size)

teaching=tomllib.loads((ROOT/'data/teaching_resources.toml').read_text(encoding='utf-8-sig'))
groups={g['id']:g for g in teaching['groups']}
for g in groups.values():
    if g.get('restricted'):continue
    g.pop('year_note',None);g.pop('institutionalWordingToConfirm',None)
    g['parts']=['Course materials']
    for r in g['resources']:r['part']='Course materials'
groups['microeconomics-l1']['title']='Microeconomics — L1'
g=groups['econometrics-l3'];g['summary']='Chapter-based exercises, teaching datasets, and previous continuous assessments with supplied answer keys.'
g['parts']=['Chapter exercises','Teaching datasets','Previous continuous assessments (CC)']
for r in g['resources']:r['part']='Chapter exercises'
cy=SOURCE/'CY-Cergy-Paris-Université'
ds=cy/'2026-27/data/Dataset.zip'
g['resources'].append(resource(ds,'files/teaching/cy-cergy/l3-econometrics/data/Dataset.zip','Teaching dataset collection — original formats and dictionaries','Teaching datasets'))
with zipfile.ZipFile(ds) as z:
    for info in z.infolist():
        if info.is_dir():continue
        p=Path(info.filename)
        target=ROOT/'static/files/teaching/cy-cergy/l3-econometrics/data'/p
        target.parent.mkdir(parents=True,exist_ok=True);target.write_bytes(z.read(info))
        dataset=p.parts[1];fmt=p.suffix[1:].upper()
        g['resources'].append(dict(label=f'{dataset} — {p.name}',file='/'+target.relative_to(ROOT/'static').as_posix(),part='Teaching datasets',format=fmt,bytes=info.file_size))
for p in sorted((cy/'Previous-Exams/Previous-CC/L3-Econometrics').glob('*.pdf')):
    year=re.search(r'\d{4}-\d{2}',p.stem)[0]
    kind='Answer key' if p.stem.endswith('Rep') else 'Question paper'
    g['resources'].append(resource(p,f'files/teaching/cy-cergy/l3-econometrics/previous-cc/{p.name}',f'CC {year} — {kind}','Previous continuous assessments (CC)'))

g=groups['data-analysis-l3'];g['parts']=[f'TD0{n}' for n in range(1,6)]
for r in g['resources']:
    n=re.search(r'td-0(\d)',r['file'])[1];r['part']='TD0'+n
for n in range(1,6):
    session=cy/f'2026-27/L3-Data Analysis/TD #{n}'
    existing={Path(r['file']).name for r in g['resources'] if r['part']==f'TD0{n}'}
    for p in sorted(session.rglob('*')):
        if p.is_file() and p.name not in existing:
            label='Session instructions — HTML' if p.name=='index.html' else ('Additional course notes' if 'notes' in p.name else p.name)
            g['resources'].append(resource(p,f'files/teaching/cy-cergy/l3-data-analysis/td-0{n}/{p.relative_to(session).as_posix()}',label,f'TD0{n}'))
    b=bundle(session,f'files/teaching/cy-cergy/l3-data-analysis/td-0{n}.zip');b['part']=f'TD0{n}';g['resources'].append(b)
g=groups['microeconomics-l1'];p=SOURCE/'Saint-Germain-en-Laye/2026-27/Conférence-de-Méthode-Micro/docs_to_read_micro_St-Germain.zip'
g['resources'].append(resource(p,'files/teaching/sciences-po-saint-germain/microeconomics-l1/readings.zip','Session 1 — Accompanying readings','Course materials'))

def scalar(v):
    if isinstance(v,bool):return str(v).lower()
    if isinstance(v,str):return json.dumps(v,ensure_ascii=False)
    if isinstance(v,list):return '['+', '.join(scalar(x) for x in v)+']'
    return str(v)
lines=[]
for k,v in teaching.items():
    if k!='groups':lines.append(f'{k} = {scalar(v)}')
for g in teaching['groups']:
    lines+=['','[[groups]]']
    lines += [f'{k} = {scalar(v)}' for k,v in g.items() if k!='resources' or g.get('restricted')]
    for r in g['resources']:
        lines+=['','[[groups.resources]]']+[f'{k} = {scalar(v)}' for k,v in r.items()]
(ROOT/'data/teaching_resources.toml').write_text('\n'.join(lines)+'\n',encoding='utf-8')
# Keep the author's note and every runnable input; the public package excludes note/.
hom=SOURCE/'03-research/homogeneity'
for folder in ['python','R','data','output']:
    for p in sorted((hom/folder).rglob('*')):
        if p.is_file():copy(p,'files/code/homogeneity/'+p.relative_to(hom).as_posix())
copy(hom/'README.md','files/code/homogeneity/README.md')
for p in (hom/'note/figures').glob('*.png'):copy(p,'img/insights/homogeneity/'+p.name)
# Runnable ZIP includes only the computational workflow and supplied outputs.
target=ROOT/'static/files/code/homogeneity/homogeneity-code.zip'
with zipfile.ZipFile(target,'w',zipfile.ZIP_DEFLATED) as z:
    for folder in ['python','R','data','output']:
        for p in sorted((hom/folder).rglob('*')):
            if p.is_file():z.write(p,p.relative_to(hom).as_posix())
    z.write(hom/'README.md','README.md')
shutil.copy2(hom/'README.md',ROOT/'docs/editorial-sources/homogeneity-readme.md')
(ROOT/'docs/final-v7-resource-manifest.json').write_text(json.dumps({'files':records,'courses':{g['id']:len(g['resources']) for g in teaching['groups']}},ensure_ascii=False,indent=2),encoding='utf-8')
print(json.dumps({'copied_files':len(records),'course_resources':{g['id']:len(g['resources']) for g in teaching['groups']}}))
