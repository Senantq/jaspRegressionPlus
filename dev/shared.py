from pathlib import Path
import hashlib, sys, shutil
root = Path(__file__).resolve().parents[1]
peer = root.parent / ('jaspMixedModelsPlus' if root.name == 'jaspRegressionPlus' else 'jaspRegressionPlus')
files = ['ResidualDependence.R', 'conditionalDiagnostics.R', 'ClusterRobust.R']
mode = sys.argv[1] if len(sys.argv)>1 else 'check'
if mode not in ('check','push'): raise SystemExit('shared check | shared push (current checkout -> peer)')
if not peer.is_dir(): raise SystemExit(f'Missing sibling checkout: {peer}')
if mode == 'push':
    if len(sys.argv)!=3 or sys.argv[2]!='--confirm': raise SystemExit('Use shared push --confirm after reviewing the diff')
    import subprocess
    for name in files:
        target=peer/'R'/name
        if subprocess.check_output(['git','-C',str(peer),'status','--porcelain','--',f'R/{name}']).strip(): raise SystemExit(f'Uncommitted peer change: {target}')
    for name in files: shutil.copyfile(root/'R'/name,peer/'R'/name)
failed=False
for name in files:
    a=(root/'R'/name).read_bytes(); b=(peer/'R'/name).read_bytes(); same=a==b; failed |= not same
    print(name, 'identical' if same else 'DIFFERENT', hashlib.sha256(a).hexdigest())
raise SystemExit(int(failed))
