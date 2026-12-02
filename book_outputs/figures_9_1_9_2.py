"""Figures 9.1 and 9.2: run the seeded simulation PM4/dml_illustration_sim.py and copy its two figures to ch09/."""
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
out = Path(os.environ.get('BOOK_OUTPUT_DIR', ROOT / 'book_outputs')) / 'ch09'
out.mkdir(parents=True, exist_ok=True)
with tempfile.TemporaryDirectory() as tmp:
    subprocess.run([sys.executable, str(ROOT / 'PM4' / 'dml_illustration_sim.py'), '--output-dir', tmp], check=True)
    for name, figure in (('SimOrthogonality', 'figure_9_1'), ('SimCrossFitting', 'figure_9_2')):
        for ext in ('png', 'pdf'):
            shutil.copy(Path(tmp) / f'{name}.{ext}', out / f'{figure}.{ext}')
