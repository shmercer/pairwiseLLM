import json, os, shlex, subprocess, sys, tempfile
from pathlib import Path

# Installed synthetic runner; its backend fixture blocks network access.
backend, console, r_library, scratch = map(Path, sys.argv[1:5])
mode = sys.argv[5] if len(sys.argv) > 5 else 'interrupted'
assert mode in ('interrupted', 'normal')
base = Path(__file__).resolve().parent
source = base.parent
sys.path.insert(0, str(backend))
from scripts.gemini_batch_fixture import Service

python = Path(sys.executable)
root = Path(tempfile.mkdtemp(prefix='pairwise-gemini-', dir=scratch))
service = Service(root)
service.set('model', 'models/gemini-3.5-flash-lite')
if mode == 'interrupted':
    service.set('configured_cut', 'create')
shim = root / 'fixture.py'
shim.write_text('''import sys, json, io, contextlib\nfrom pathlib import Path\nsys.path.insert(0, sys.argv.pop(1))\nfrom scripts import gemini_batch_fixture as f\nold = f.Service.request\nasync def request(self, request):\n    response = await old(self, request)\n    if self.get("force_pending") and str(request.url).endswith("/" + f.JOB):\n        body = {"name":f.JOB,"done":False,"metadata":{"model":self.get("model"),"state":"BATCH_STATE_PENDING","inputConfig":{"fileName":f.INPUT},"batchStats":{"requestCount":str(len(self.get("keys")))}}}\n        return f.Response(200, stream=f.Parts(json.dumps(body).encode()))\n    return response\nf.Service.request = request\nroot = Path(sys.argv[2])\nbuffer = io.StringIO()\ntry:\n    with contextlib.redirect_stdout(buffer): f.main()\nfinally:\n    output = buffer.getvalue()\n    sys.stdout.write(output); sys.stdout.flush()\n    try:\n        data = json.loads(output)\n        if data.get('error'): (root / 'last-error.json').write_text(json.dumps(data['error']))\n    except (ValueError, AttributeError): pass\n''')
wrapper = root / 'console'
wrapper.write_text('#!/bin/sh\nexec ' + ' '.join(map(shlex.quote, [str(python), str(shim), str(backend), 'configured-cli', str(root), str(console)])) + ' "$@"\n')
wrapper.chmod(0o755)
env = {'PATH':'/usr/bin:/bin', 'HOME':str(root), 'R_LIBS_USER':str(r_library)+':'+os.environ.get('R_LIBS_USER',''), 'R_ENVIRON':'/dev/null', 'R_ENVIRON_USER':'/dev/null', 'R_PROFILE':'/dev/null', 'R_PROFILE_USER':'/dev/null', 'LANG':'C.UTF-8'}

def run(script, phase=''):
    p = subprocess.run(['/usr/bin/Rscript','--vanilla',str(base/script),str(root),str(wrapper),str(source),mode,phase], env=env, text=True, capture_output=True, timeout=120)
    print(script, phase, p.returncode, p.stdout, p.stderr, flush=True)
    if p.returncode:
        raise SystemExit(p.returncode)

def unchanged(phase):
    before = service.calls()
    dispatches = service.get('configured_dispatches')
    diagnostic = root / 'last-error.json'
    diagnostic.unlink(missing_ok=True)
    run('check-gemini-comparative-phase.R', phase)
    if phase != 'duplicate':
        assert diagnostic.exists(), phase
        detail = json.loads(diagnostic.read_text())
        expected = ('Configured Gemini credential differs from the original submission'
                    if phase in ('changed-key', 'changed-source', 'both-keys')
                    else 'durable run integrity or storage operation failed')
        category = 'validation' if phase in ('changed-key', 'changed-source', 'both-keys') else 'execution'
        assert detail == {'category': category, 'message': expected, 'retryable': False}, (phase, detail)
        print('BACKEND_DIAGNOSTIC', phase, detail, flush=True)
    assert service.calls() == before, (phase, before, service.calls())
    assert service.get('configured_dispatches') == dispatches, phase
    print('LEDGER_UNCHANGED', phase, before, flush=True)

run('check-gemini-comparative-start.R')
assert service.calls() == [] and service.get('configured_dispatches') is None
run('check-gemini-comparative-phase.R', 'submit')
service.set('configured_cut', None)
assert service.calls() == ['start','finalize','input','create']
for phase in ('duplicate','changed-key','changed-source','both-keys'):
    unchanged(phase)
service.set('force_pending', True)
before = service.calls()
dispatches = service.get('configured_dispatches')
run('check-gemini-comparative-phase.R', 'pending')
after = service.calls()
assert after[:len(before)] == before and after[len(before):] and set(after[len(before):]) == {'job'}
assert after.count('create') == 1
assert service.get('configured_dispatches') == dispatches + len(after) - len(before)
print('PENDING_ORIGINAL_JOB_POLLS', after[len(before):], flush=True)
service.set('force_pending', False)
keys = service.get('keys'); rows = []
for key in keys:
    rows.append({'key':key,'response':{'candidates':[{'finishReason':'STOP','content':{'role':'model','parts':[{'text':json.dumps({'winner_id':'essay_01'})}]}}],'modelVersion':'gemini-3.5-flash-lite','usageMetadata':{'promptTokenCount':7,'candidatesTokenCount':3,'totalTokenCount':10}}})
service.set('result',''.join(json.dumps(row)+'\n' for row in reversed(rows)))
run('check-gemini-comparative-finish.R')
before = service.calls()
run('check-gemini-comparative-reopen.R')
assert service.calls() == before and before.count('create') == 1
operations = list((root / 'store').glob('runs/*/batch/operations/*.json'))
receipts = [p for p in operations if json.loads(p.read_bytes()).get('remote_id') == 'batches/Synthetic_Job']
assert len(receipts) == 1
receipt = receipts[0]; original = receipt.read_bytes()
try:
    value = json.loads(original); value['remote_id'] = 'batches/Synthetic_Mismatch'
    receipt.write_text(json.dumps(value))
    unchanged('receipt-mismatch')
finally:
    receipt.write_bytes(original)
run('check-gemini-comparative-reopen.R')
assert service.calls() == before
unchanged('altered-source')
run('check-gemini-comparative-reopen.R')
assert service.calls() == before
print('FINAL_LEDGER', service.calls(), flush=True)
