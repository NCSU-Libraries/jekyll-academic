"""Copy the original research bibliography and portrait into the Quarto site."""
from pathlib import Path
import re

site = Path(__file__).resolve().parent
root = site.parent
source = root / 'research.md'
text = source.read_text(encoding='utf-8-sig')
text = re.sub(r'\A---\s*\n.*?\n---\s*\n', '', text, count=1, flags=re.S)
# Preserve original bibliography, links and presentation entries.
(site / 'research/index.qmd').write_text('---\ntitle: Research\n---\n\n' + text.strip() + '\n', encoding='utf-8')
from shutil import copy2
copy2(root / 'images/kk_prof.jpg', site / 'images/kk_prof.jpg')
