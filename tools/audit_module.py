#!/usr/bin/env python3
"""Conservative static audit of the Regression Plus source tree.

Run from the package root. --apply-dependencies only edits DESCRIPTION.
No R code is executed; wrapper defaults and runtime compatibility require JASP.
"""
import argparse
import re
from pathlib import Path

UPSTREAM = set('BAS boot bstats combinat emmeans ggplot2 ggrepel jaspAnova jaspBase jaspDescriptives jaspGraphs jaspTTests lmtest logistf MASS matrixStats mdscore ppcor purrr Rcpp statmod VGAM'.split())
# R lexical tokens (including quoted strings and backtick identifiers).
TOK = re.compile(r'''\#[^\n]*|"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'|`(?:\\.|[^`\\])*`|:::|::|<-|->|[A-Za-z.][A-Za-z0-9._]*|[^\s]''')

def tokens(text):
    return [t for t in TOK.findall(text) if not t.startswith('#')]

def unquote(t):
    return t[1:-1] if t[:1] in ('"', "'", '`') else t

def pkg(t):
    return bool(re.fullmatch(r'[A-Za-z][A-Za-z0-9.]*', t))

def refs(ts):
    found = {unquote(ts[i-1]) for i,t in enumerate(ts) if t in ('::',':::') and i and pkg(unquote(ts[i-1]))}
    for i,t in enumerate(ts[:-2]):
        if t in ('library','require','requireNamespace','loadNamespace','getNamespace','asNamespace','getExportedValue') and ts[i+1]=='(':
            arg=ts[i+2]
            if arg in ('package','name') and ts[i+3:i+4]==['='] and i+4<len(ts):
                arg=ts[i+4]
            # Dynamic expressions need manual review. Unquoted names are only
            # literal for library/require in their default calling convention.
            if (arg[:1] in ('"',"'") or t in ('library','require')) and pkg(unquote(arg)):
                found.add(unquote(arg))
    return found

def namespace_refs(ts):
    found=set()
    for i,t in enumerate(ts[:-2]):
        if t in ('importFrom','importClassesFrom','importMethodsFrom') and ts[i+1]=='(' and pkg(unquote(ts[i+2])):
            found.add(unquote(ts[i+2]))
        elif t=='import' and ts[i+1]=='(':
            j=i+2
            while j<len(ts) and ts[j]!=')':
                if ts[j+1:j+2]==['='] or (j>0 and ts[j-1]=='='): break
                if pkg(unquote(ts[j])): found.add(unquote(ts[j]))
                j+=1
    return found

def field(text, name):
    m=re.search(r'^'+re.escape(name)+r':[ \t]*([^\n]*(?:\n[ \t][^\n]*)*)',text,re.M)
    return m, [x.strip() for x in m.group(1).split(',') if x.strip()] if m else []

def depname(entry):
    return re.split(r'\s|\(',entry,maxsplit=1)[0]

def replace_field(text, name, entries):
    m,_=field(text,name)
    replacement=name+':\n  '+',\n  '.join(entries) if entries else ''
    if m:
        end=m.end()
        if not replacement and text[end:end+1]=='\n': end+=1
        return text[:m.start()]+replacement+text[end:]
    return text.rstrip('\n')+'\n'+replacement+'\n' if replacement else text

def formals(ts, name):
    for i in range(len(ts)-3):
        if ts[i:i+4] not in ([name,'<-','function','('],[name,'=','function','(']): continue
        depth=0; result=set(); start=True
        for t in ts[i+4:]:
            if depth==0 and t==')': return result
            if start and depth==0:
                result.add(unquote(t)); start=False
            if t in ('(','[','{'): depth+=1
            elif t in (')',']','}'): depth-=1
            elif t==',' and depth==0: start=True
    return None

def main():
    ap=argparse.ArgumentParser(description=__doc__)
    ap.add_argument('--root',default='.')
    ap.add_argument('--apply-dependencies',action='store_true')
    args=ap.parse_args(); root=Path(args.root).expanduser().resolve()
    path=root/'DESCRIPTION'; ns=root/'NAMESPACE'; rdir=root/'R'; qml=root/'inst/qml/GeneralizedLinearModel.qml'
    if not all(p.exists() for p in (path,ns,rdir,qml)):
        ap.error('Run against the complete package root, containing DESCRIPTION, NAMESPACE, R and inst/qml.')
    desc=path.read_text(); original=desc
    if not re.search(r'^Package:[ \t]*jaspRegressionPlus\s*$',desc,re.M): ap.error('Expected Package: jaspRegressionPlus')
    src=list(rdir.rglob('*.R'))+list(rdir.rglob('*.r')); scans={p:tokens(p.read_text()) for p in src}
    nst=tokens(ns.read_text()); detected=namespace_refs(nst)
    for ts in scans.values(): detected |= refs(ts)
    if 'jaspRegression' in detected: print('REVIEW: source references the original jaspRegression package; do not introduce a dependency without review.')
    detected -= {'base','jaspRegressionPlus','jaspRegression','R'}
    # Retain all inherited direct imports; the module also retains the other analyses.
    runtime=UPSTREAM|detected|{'stats','utils','grid','grDevices'}
    _,deps=field(desc,'Depends'); _,imports=field(desc,'Imports'); _,suggests=field(desc,'Suggests'); _,linking=field(desc,'LinkingTo')
    missing=runtime-{depname(x) for x in deps+imports}
    print('Direct namespace/package references:', ', '.join(sorted(detected)))
    print('Missing runtime declarations:', ', '.join(sorted(missing)) or 'none')
    promoted=[x for x in suggests if depname(x) in missing]
    added=[x for x in sorted(missing) if x not in {depname(y) for y in promoted}]
    if missing:
        desc=replace_field(desc,'Imports',imports+promoted+added)
        if promoted: desc=replace_field(desc,'Suggests',[x for x in suggests if x not in promoted])
    if 'Rcpp' not in {depname(x) for x in linking}:
        print('Missing inherited LinkingTo: Rcpp')
        desc=replace_field(desc,'LinkingTo',linking+['Rcpp'])
    # Optional test dependencies, not runtime imports. Preserve all existing fields.
    _,deps=field(desc,'Depends'); _,imports=field(desc,'Imports'); _,suggests=field(desc,'Suggests')
    testrefs=set()
    for p in (root/'tests').rglob('*.R'): testrefs |= refs(tokens(p.read_text()))
    optional=(testrefs|{'sandwich'})-{depname(x) for x in deps+imports+suggests}-{'base','R','jaspRegressionPlus','jaspRegression'}
    print('Additional optional validation dependencies:', ', '.join(sorted(optional)) or 'none')
    if optional: desc=replace_field(desc,'Suggests',suggests+sorted(optional))
    if args.apply_dependencies and desc!=original:
        path.write_text(desc); print('Updated DESCRIPTION. Review git diff -- DESCRIPTION.')
    elif desc!=original: print('DESCRIPTION unchanged. Run with --apply-dependencies to add the declarations above.')
    else: print('No dependency declaration changes proposed.')
    # Only the extended GLM options are compared. QML helper controls are excluded.
    names=set(re.findall(r'\bname\s*:\s*"(glm[A-Za-z0-9_]*)"',qml.read_text()))
    engine=next((p for p in src if p.name.lower()=='generalizedlinearmodel.r'),None)
    if engine is None: ap.error('GLM engine missing')
    literals={unquote(t) for t in scans[engine] if t[:1] in ('"',"'")}
    candidates=names&literals
    print('\nGLM-prefixed QML names:',len(names),'| also referenced by R:',len(candidates))
    print('UI-only or dynamically referenced:',', '.join(sorted(names-candidates)) or 'none')
    wrapper=next((p for p in src if p.name.lower()=='generalizedlinearmodelwrapper.r'),None)
    if wrapper is None: print('BLOCKER: GLM wrapper file not found.'); return
    ts=scans[wrapper]; f=formals(ts,'GeneralizedLinearModel')
    if f is None: print('BLOCKER: could not locate generated GeneralizedLinearModel() signature.'); return
    missing_options=candidates-f
    print('GLM options absent from explicit wrapper arguments:',len(missing_options))
    for name in sorted(missing_options): print('  '+name)
    if '...' in f: print('Wrapper has ...; verify whether these options are forwarded, not merely accepted.')
    old=[]; routes=[]
    for p,tt in scans.items():
        if 'wrapper' not in p.name.lower(): continue
        for i,t in enumerate(tt[:-2]):
            if t=='runWrappedAnalysis' and tt[i+1]=='(':
                target=unquote(tt[i+2]); routes.append((p.name,target))
                if target!='jaspRegressionPlus': old.append((p.name,target))
    print('\nWrapper dispatch targets:', routes)
    if old: print('REVIEW: non-Regression Plus wrapper targets:', old)
    exports=re.search(r'\bexport\s*\(\s*["\']?GeneralizedLinearModel["\']?\s*\)',ns.read_text())
    if not exports: print('REVIEW: verify GeneralizedLinearModel export (possibly via exportPattern).')
    internal=sorted({tt[i-1]+':::'+tt[i+1] for tt in scans.values() for i,t in enumerate(tt) if t==':::' and 0<i<len(tt)-1})
    if internal: print('REVIEW: private namespace APIs:',', '.join(internal))
    print('Static review only. Check QML-derived defaults, option encodings, generated syntax round-trip and runtime installation in JASP.')

if __name__=='__main__': main()
