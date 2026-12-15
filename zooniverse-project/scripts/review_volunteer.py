#!/usr/bin/env python
"""
review_volunteer.py — check one volunteer's answers against everyone else's.

The same review the Kelp Quest app runs under Extra tools, from a terminal:
the app and this script both call ``kelpquest.volunteers``, so neither can
drift from the other.

    # who is in the export, busiest first
    python scripts/review_volunteer.py --export exports/....csv --list

    # review one of them
    python scripts/review_volunteer.py --export exports/....csv --user reidtosa

    # see what it would write, without writing it
    python scripts/review_volunteer.py --export ... --user ... --check

Writes an .xlsx of six sheets and a .csv of every classification they made.
``--out`` defaults to a ``reports`` folder beside the export.

Requirements: pandas, openpyxl — the same two the analysis script needs.
"""

from __future__ import annotations

import argparse
import logging
import sys
from pathlib import Path

# Run from a checkout without installing the package.
sys.path.insert(0, str(Path(__file__).resolve().parent.parent))

from kelpquest import volunteers  # noqa: E402


def main() -> int:
    parser = argparse.ArgumentParser(
        description="Check one volunteer's Zooniverse answers against the "
                    "other volunteers' and the experts'.")
    parser.add_argument("--export", required=True,
                        help="the classifications export CSV")
    parser.add_argument("--user", default="",
                        help="the Zooniverse user name, as the export spells "
                             "it (capitals do not matter)")
    parser.add_argument("--out", default="",
                        help="where the workbook goes "
                             "(default: a 'reports' folder beside the export)")
    parser.add_argument("--list", action="store_true",
                        help="list the volunteers in the export and stop")
    parser.add_argument("--min-rows", type=int, default=1,
                        help="with --list, hide volunteers with fewer "
                             "classifications than this")
    parser.add_argument("--check", action="store_true",
                        help="report what would be written, and write nothing")
    args = parser.parse_args()

    logging.basicConfig(level=logging.INFO, stream=sys.stdout,
                        format="%(asctime)s [%(levelname)s] %(message)s")

    export = Path(args.export)
    if not export.is_file():
        print(f"No export CSV at {export}", file=sys.stderr)
        return 2

    if args.list:
        found = volunteers.users_in(export, min_rows=args.min_rows)
        print(f"\n{'volunteer':<34}{'classifications':>16}{'subjects':>10}")
        for name, rows, subjects in found:
            print(f"{name:<34}{rows:>16,}{subjects:>10,}")
        anon = sum(1 for n, _r, _s in found
                   if n.lower().startswith("not-logged-in"))
        print(f"\n{len(found):,} volunteer(s), of which {anon:,} signed-out "
              "session(s) — those are browser sessions rather than people, so "
              "there is nothing useful to review in one.")
        return 0

    if not args.user:
        print("Give --user, or --list to see the names.", file=sys.stderr)
        return 2

    if args.out:
        out_dir = Path(args.out)
    elif export.parent.name == "exports":
        # The app keeps exports/ and reports/ side by side; match it.
        out_dir = export.parent.parent / "reports"
    else:
        out_dir = export.parent / "reports"

    result = volunteers.review(export, args.user, out_dir,
                               dry_run=args.check)
    print()
    print(result.summary())
    for warning in result.warnings:
        print(f"WARNING: {warning}")
    for error in result.errors:
        print(f"ERROR: {error}", file=sys.stderr)
    if result.output_xlsx:
        print(f"\nwrote {result.output_xlsx}")
    if result.output_csv:
        print(f"wrote {result.output_csv}")
    return 1 if result.errors else 0


if __name__ == "__main__":
    raise SystemExit(main())
