"""Query resolved names, inferred signatures and use sites in a real project."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile

ocpkg = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory(prefix='queries-') as tmp:
    root = Path(tmp)
    def cli(*args):
        r = subprocess.run([ocpkg,*args], cwd=root, text=True, capture_output=True, timeout=180,
                           env=dict(os.environ, OCPKG_CACHE=str(root / 'cache'), OCPKG_JOBS='1'))
        assert r.returncode == 0, (args, r.stderr, r.stdout)
        return r.stdout

    cli('init', 'query')
    src = root / 'src'
    (src/'model.mli').write_text('(** Read a counter. *)\nval count : int -> int\n')
    (src/'model.ml').write_text('let hidden = 1\nlet count n = n + hidden\n')
    (src/'main.ml').write_text('let f x = Model.count x\nlet g count = count 2\n')
    api = cli('api','Model')
    assert 'count' in api and 'hidden' not in api, api
    report = json.loads(cli('context','Model.count','--json'))
    assert report['definition']['file'].endswith('/model.ml'), report
    assert report['declarations'][0]['doc'] == 'Read a counter.', report
    assert [r['caller'] for r in report['references']] == ['Main.f'], report
    (root / 'ocpkg.mod').open('a').write('test counters test/check_count.ml\n')
    (root / 'test').mkdir()
    (root / 'test/check_count.ml').write_text('let () = assert (Model.count 2 = 3)\n')
    impact = json.loads(cli('impact', 'src/model.ml', '--json'))
    assert impact['tests'] == ['counters'] and 'Main.f' in impact['callers'], impact
    (src/'model.mli').write_text('val count : int -> int\n(*@ r = count x ensures r >= x *)\n')
    facts = json.loads(cli('context', 'Model.count', '--json'))
    assert facts['effects'] == {'raises': False, 'suspends': False}, facts
    assert 'ensures' in facts['contract'], facts
    (src/'model.ml').write_text('let count n = if n = 0 then raise Exit else n\n')
    facts = json.loads(cli('context', 'Model.count', '--json'))
    assert facts['effects'] == {'raises': True, 'suspends': False}, facts
    (src/'main.ml').write_text('let choose (n : int) = Model.count [%hole]\n')
    holes = json.loads(cli('holes', 'src/main.ml', '--json'))['holes']
    assert len(holes) == 1 and holes[0]['expected'] == 'int', holes
    assert 'n' in holes[0]['candidates'], holes
