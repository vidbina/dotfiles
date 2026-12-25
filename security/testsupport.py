"""Stubs for the security watch tests: fake system tools and a fake `rig`.

Nothing here touches the real system. Each stub is a small Python script
written into a temp folder, with its fixture folder baked in, so it works the
same when a test calls main() in-process or a script runs it as a subprocess.
"""

import json
import os
import stat
import sys
from pathlib import Path


def write_stub(bin_dir: Path, name: str, body: str) -> str:
    """Write an executable Python stub; `args`, `fix` and `Path` are in scope."""
    path = bin_dir / name
    path.write_text(
        f"#!{sys.executable}\n"
        "import json, sys\n"
        "from pathlib import Path\n"
        f"fix = Path({str(bin_dir.parent / 'fix')!r})\n"
        "args = sys.argv[1:]\n"
        f"{body}\n"
    )
    path.chmod(path.stat().st_mode | stat.S_IXUSR)
    return str(path)


RIG_STUB = """
outbox = fix / "outbox"
outbox.mkdir(exist_ok=True)
if (fix / "rig-fails").exists():
    sys.exit(1)
summary = args[args.index("--summary") + 1]
body = Path(args[args.index("--body-file") + 1]).read_text()
with (outbox / "rows.jsonl").open("a") as f:
    f.write(json.dumps({"args": args, "summary": summary, "body": body}) + "\\n")
"""


def sent_rows(root: Path) -> list[dict]:
    rows = root / "fix" / "outbox" / "rows.jsonl"
    if not rows.exists():
        return []
    return [json.loads(line) for line in rows.read_text().splitlines()]


def mode_of(path: Path) -> int:
    return stat.S_IMODE(os.stat(path).st_mode)
