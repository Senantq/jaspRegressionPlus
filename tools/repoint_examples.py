#!/usr/bin/env python3
"""Migrate saved Regression example module IDs without modifying data or options.

Default is a read-only audit. --apply rewrites only analyses.json in each archive.
Old moduleVersion values are retained so JASP can apply the existing upgrade rules.
Other JASP modules and historical upgrade-test fixtures are deliberately untouched.
"""
import argparse
import copy
import json
import os
import re
import tempfile
from pathlib import Path
from zipfile import ZipFile

OLD = "jaspRegression"
NEW = "jaspRegressionPlus"
# Preserve original JSON formatting and every unrelated byte.
MODULE_ID = re.compile(rb'("moduleName"\s*:\s*")jaspRegression(")')


def migrate(path, apply=False):
    with ZipFile(path) as original:
        names = original.namelist()
        if names.count("analyses.json") != 1:
            raise ValueError(f"{path}: expected exactly one analyses.json")
        data = original.read("analyses.json")
        before = json.loads(data)
        expected = copy.deepcopy(before)
        count = 0
        for analysis in expected.get("analyses", []):
            info = analysis.get("dynamicModule")
            if isinstance(info, dict) and info.get("moduleName") == OLD:
                info["moduleName"] = NEW
                count += 1
        after, replacements = MODULE_ID.subn(rb'\g<1>jaspRegressionPlus\g<2>', data)
        if replacements != count or json.loads(after) != expected:
            raise ValueError(f"{path}: unexpected moduleName structure; review manually")
        if not count or not apply:
            return count
        fd, tmpname = tempfile.mkstemp(prefix=path.name + ".", suffix=".tmp", dir=path.parent)
        os.close(fd)
        tmp = Path(tmpname)
        try:
            with ZipFile(tmp, "w") as dest:
                dest.comment = original.comment
                for info in original.infolist():
                    dest.writestr(copy.copy(info), after if info.filename == "analyses.json" else original.read(info))
            with ZipFile(tmp) as result:
                if result.testzip() is not None or result.namelist() != names:
                    raise ValueError(f"{path}: invalid rewritten archive")
                for name in names:
                    if name != "analyses.json" and result.read(name) != original.read(name):
                        raise ValueError(f"{path}: unexpected change in {name}")
                if json.loads(result.read("analyses.json")) != expected:
                    raise ValueError(f"{path}: rewritten analyses differ")
            os.chmod(tmp, path.stat().st_mode & 0o777)
            # Windows cannot replace an archive while it is open.
            original.close()
            os.replace(tmp, path)
        finally:
            tmp.unlink(missing_ok=True)
    return count


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=Path("."))
    parser.add_argument("--apply", action="store_true")
    args = parser.parse_args()
    root = args.root.resolve()
    if not (root / "DESCRIPTION").is_file() or not re.search(r"^Package:\s*jaspRegressionPlus\s*$", (root / "DESCRIPTION").read_text(), re.M):
        parser.error("Expected the jaspRegressionPlus package root")
    paths = sorted({p for d in (root / "examples", root / "inst/examples") for p in d.glob("*.jasp")})
    if not paths:
        parser.error("No example .jasp files found")
    total = 0
    for p in paths:
        count = migrate(p, args.apply)
        total += count
        if count:
            print(f"{p.relative_to(root)}: {count} {'migrated' if args.apply else 'legacy'} analysis IDs")
    print(f"{'Migrated' if args.apply else 'Found'} {total} analysis IDs across {len(paths)} files.")


if __name__ == "__main__":
    main()
