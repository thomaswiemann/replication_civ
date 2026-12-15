"""Preflight check: verify the container image and input files for all
applications are present. Run from the project root:

  > python3 preflight.py

Exits non-zero if any item is missing.
"""

import glob
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from config import APPTAINER_IMAGE, JUDGE_DATA_ROOT

CHECKS = {
    "containers": [APPTAINER_IMAGE],
    "judge": [f"{JUDGE_DATA_ROOT}/clean_Miami_data.dta"],
    "sim_mk": [],
    "sim_approx": [],
}


def main():
    missing = 0
    for section, paths in CHECKS.items():
        print(f"== {section} ==")
        if not paths:
            print("  (no external inputs)")
        for path in paths:
            if "*" in path:
                n = len(glob.glob(path))
                ok, detail = n > 0, f"  -> {n} file(s)"
            else:
                ok, detail = os.path.isfile(path), ""
            if not ok:
                missing += 1
            print(f"  {'[ OK ]' if ok else '[MISS]'} {path}{detail}")
        print()

    if missing:
        print(f"FAIL: {missing} item(s) missing.")
        sys.exit(1)
    print("OK: all inputs and images present.")


if __name__ == "__main__":
    main()
