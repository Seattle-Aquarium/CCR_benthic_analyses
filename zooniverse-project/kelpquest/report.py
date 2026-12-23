"""
The Excel summary, built from a classifications export.

``scripts/analyze_classifications.py`` already does this well: it flattens the
raw export -- annotations, subject_data and metadata all arrive as JSON inside
CSV cells -- and builds eight styled sheets. That is twelve hundred lines of
pandas and openpyxl, and re-implementing it here would leave two versions to
keep in step, so this loads that module and calls its functions.

It is loaded by path rather than imported. ``scripts/`` is a folder of
standalone tools, not a package, so there is no ``scripts.analyze_...`` to
import; a path load also keeps this working if the folder is ever renamed
around it, with one place to change. Both spellings of the filename are
looked for -- see ANALYSER_NAMES.

Two things about that module need handling here, both because it was written to
be a command-line tool:

* ``load_and_flatten`` calls ``sys.exit`` when a filter matches no rows. Inside
  a GUI worker that would raise ``SystemExit`` through the thread and leave the
  window with a spinning bar, so it is caught and turned into a message.
* It configures the root logger on import. Ours is a named logger that does not
  propagate, so the two do not collide.
"""

from __future__ import annotations

import importlib.util
import sys
import threading
from collections.abc import Callable
from dataclasses import dataclass, field
from datetime import datetime
from pathlib import Path

from .logging_setup import get_logger

log = get_logger("report")

SCRIPTS_DIR = Path(__file__).resolve().parent.parent / "scripts"

#: Both spellings of the analysis tool, most likely first. The file on disk is
#: ``analyze_``; its own docstring, the README and the older notes all say
#: ``analyse_``. Looking for one name only meant the report reported the tool
#: missing while it sat in the scripts folder, which is a worse failure than
#: looking twice.
ANALYSER_NAMES = ("analyze_classifications.py", "analyse_classifications.py")

#: Sheet name -> builder attribute on that module, in the order they appear in
#: the workbook. Mirrors the ``sheets`` dict in that module's ``main``; a
#: builder it does not have is skipped with a warning rather than crashing,
#: so the two can drift by a sheet without the report failing outright.
SHEETS = (
    ("Overview", "build_overview"),
    ("Transect Completion", "build_transect_completion"),
    ("Workflow Summary", "build_workflow_summary"),
    ("Subject Summary", "build_subject_summary"),
    ("User Summary", "build_user_summary"),
    ("Answer Breakdown", "build_answer_breakdown"),
    ("Source Image", "build_source_image_summary"),
    ("Time Stats", "build_time_stats"),
)


@dataclass
class ReportResult:
    export_csv: Path | None = None
    output_xlsx: Path | None = None
    rows: int = 0
    sheet_rows: dict[str, int] = field(default_factory=dict)
    dry_run: bool = False
    cancelled: bool = False
    lines: list[str] = field(default_factory=list)
    warnings: list[str] = field(default_factory=list)
    #: The queue cross-check, when it was asked for.
    queues: object | None = None
    #: Who was left out, how many rows went, and which names matched nothing.
    excluded: dict = field(default_factory=dict)
    errors: list[str] = field(default_factory=list)

    @property
    def ok(self) -> bool:
        return not self.errors and not self.cancelled

    def summary(self) -> str:
        head = ("Checked only - no workbook was written." if self.dry_run
                else f"Report built from {self.rows:,} classification row(s)")
        out = [head]
        out += self.lines
        for name, count in self.sheet_rows.items():
            out.append(f"  {name:<18} {count:>6,} rows")
        # The file it wrote is reported by the stage, which owns `outputs`.
        # Warnings and errors are rendered by the stage, which owns
        # them; repeating them here printed each one twice.
        return "\n".join(out)


def analyser_path() -> Path:
    """Where the analysis tool is — or where it should be, if it is missing.

    Looked up each time rather than resolved once at import: these folders sit
    in OneDrive, and a file that was a cloud placeholder when the app started
    can be there a minute later.
    """
    for name in ANALYSER_NAMES:
        candidate = SCRIPTS_DIR / name
        if candidate.is_file():
            return candidate
    return SCRIPTS_DIR / ANALYSER_NAMES[0]


def available() -> bool:
    return analyser_path().is_file()


def _load_analyser():
    """Import the analysis script as a module."""
    path = analyser_path()
    if not path.is_file():
        raise FileNotFoundError(
            f"The analysis tool is missing: {path}. It ships alongside "
            "this app in the scripts folder.")
    name = "kelpquest_analyse_classifications"
    if name in sys.modules:
        return sys.modules[name]
    spec = importlib.util.spec_from_file_location(name, path)
    if spec is None or spec.loader is None:
        raise ImportError(f"Could not load {path}")
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    # Point its logger at ours. It configures the root logger to stdout on
    # import, and a windowed build has no stdout at all -- while a console one
    # is cp1252 here, so its own "Report saved ->" line raises
    # UnicodeEncodeError on the arrow and is dropped. Ours is UTF-8 and reaches
    # the GUI's log pane, which is where somebody is actually looking.
    module.log = get_logger("analyse")
    return module


def default_xlsx_name(workflow_id: str = "", source_image: str = "",
                      transect_id: str = "",
                      exclude_users: list[str] | None = None) -> str:
    """The filename says what was filtered, so two reports never look alike.

    A whole-project report and one narrowed to a single transect are very
    different documents, and telling them apart by timestamp alone means
    opening both.

    A report with somebody's votes left out is the case that matters most
    here: it looks like an ordinary report and its consensus columns say
    something else, so the exclusion is named in the filename rather than
    left in the workbook for a reader to notice.
    """
    bits = ["classification_report", f"{datetime.now():%Y%m%d_%H%M%S}"]
    if workflow_id:
        bits.append(f"wf{workflow_id}")
    if transect_id:
        bits.append(str(transect_id).replace(",", "_").replace(" ", ""))
    if source_image:
        bits.append(str(source_image).replace(".", "_"))
    names = [n for n in (exclude_users or []) if str(n).strip()]
    if len(names) == 1:
        safe = "".join(c if c.isalnum() else "-" for c in str(names[0]))
        bits.append(f"without-{safe}")
    elif names:
        bits.append(f"without-{len(names)}-volunteers")
    return "_".join(bits) + ".xlsx"


def transects_in(export_csv: str | Path,
                 cancel: threading.Event | None = None
                 ) -> list[tuple[str, int, int]]:
    """(transect id, classification rows, distinct subjects), biggest first.

    Read by streaming the CSV rather than by flattening it: this is what the
    filter box needs filled in, and a full flatten of a 250 MB export takes
    twenty seconds against three for this. The empty id is reported as such
    rather than dropped -- subjects uploaded before transect_id was stamped
    have none, and they are exactly the rows a filter cannot see.
    """
    import csv
    import json
    from collections import defaultdict

    # A subject_data cell is a few hundred bytes, well under the 128 KB
    # default, but an annotations cell on a long workflow is not.
    csv.field_size_limit(10_000_000)

    rows: dict[str, int] = defaultdict(int)
    subjects: dict[str, set] = defaultdict(set)
    with Path(export_csv).open(newline="", encoding="utf-8") as fh:
        for i, row in enumerate(csv.DictReader(fh)):
            if cancel is not None and (i % 2000 == 0) and cancel.is_set():
                break
            cell = row.get("subject_data") or ""
            key = ""
            # Cheap pre-check: most of the cost here is json.loads, and an
            # export with no transect ids at all should not pay it per row.
            if "transect_id" in cell:
                try:
                    data = json.loads(cell)
                except ValueError:
                    data = {}
                for meta in data.values():
                    if isinstance(meta, dict):
                        key = str(meta.get("transect_id") or "").strip()
                        break
            rows[key] += 1
            subjects[key].add(row.get("subject_ids"))
    out = [(key, n, len(subjects[key])) for key, n in rows.items()]
    out.sort(key=lambda r: (-r[1], r[0]))
    log.info(f"{Path(export_csv).name}: {len(out)} transect(s), "
             f"{sum(r[1] for r in out):,} classification(s)")
    return out


def build(export_csv: str | Path, output_dir: str | Path,
          workflow_id: str = "", source_image: str = "",
          transect_id: str = "",
          exclude_users: str = "",
          check_queues: bool = False, queue_set_ids: str = "",
          dry_run: bool = True,
          progress: Callable[[float, str], None] | None = None,
          cancel: threading.Event | None = None) -> ReportResult:
    """Flatten an export and write the multi-sheet workbook.

    ``transect_id`` matters more than it looks. The multiple-choice and expert
    subject sets are shared across the whole project, so an export of them
    carries every transect's subjects, not just the one being worked on.
    Without the filter, a report meant for one transect quietly summarises all
    of them. Several ids can be given, separated by commas.

    ``exclude_users`` drops those volunteers' classifications before anything
    counts them -- before consensus most of all, so the result is what the
    rest of the crowd decided on its own. It answers "what would we have
    without this account?", which is a different document from the report,
    and the filename says so.
    """
    export_csv = Path(export_csv)
    result = ReportResult(export_csv=export_csv, dry_run=dry_run)
    if not export_csv.is_file():
        raise FileNotFoundError(f"Export CSV not found: {export_csv}")

    analyser = _load_analyser()
    wf: int | None = None
    if str(workflow_id).strip():
        try:
            wf = int(str(workflow_id).strip())
        except ValueError as exc:
            raise ValueError("Workflow ID must be a whole number, or empty "
                             "for all workflows.") from exc
    source = str(source_image).strip() or None
    transects = str(transect_id).strip() or None
    excluded = analyser.parse_user_list(exclude_users)

    if progress:
        progress(0.15, f"Reading {export_csv.name}…")
    try:
        flat = analyser.load_and_flatten(str(export_csv), workflow_id=wf,
                                         source_image_filter=source,
                                         transect_id_filter=transects,
                                         exclude_users=excluded)
    except SystemExit:
        # The tool exits on an empty filter result. In a GUI that has to be a
        # sentence, not a dead worker thread.
        which = ", ".join(
            p for p in (f"workflow {wf}" if wf else "",
                        f"transect {transects}" if transects else "",
                        f"source image '{source}'" if source else "") if p)
        if excluded:
            result.errors.append(
                "Nothing is left to report on once "
                f"{', '.join(excluded)} are left out"
                + (f" and {which} is applied" if which else "")
                + ". Clear one of the two.")
            return result
        result.errors.append(
            f"No classifications matched {which or 'those filters'}. Clear the "
            "filters, or check the spelling against the export — a transect ID "
            "has to match the subject metadata exactly, e.g. EBM_W25_T6.")
        return result

    result.rows = len(flat)
    result.lines.append(f"{len(flat):,} classification row(s) after filtering")
    # Said out loud, every run. A report with votes missing is easy to mistake
    # for the real one a week later, and its consensus columns are the part
    # that differs -- which is the part people act on.
    left_out = (getattr(flat, "attrs", None) or {}).get("excluded_users") or {}
    if left_out.get("names"):
        result.excluded = dict(left_out)
        result.lines.append(
            f"{left_out.get('rows', 0):,} classification(s) by "
            f"{', '.join(left_out['names'])} were left out before counting.")
        result.warnings.append(
            "Every Verified / Needs Toolbox Review figure in this report is "
            "what the rest of the crowd reached without "
            f"{', '.join(left_out['names'])}. It is not what Zooniverse "
            "recorded, and not what it retired on — comparing it with an "
            "ordinary report is the point, but do not mistake one for the "
            "other.")
        for name in left_out.get("missing") or []:
            result.warnings.append(
                f"'{name}' has no classifications in this export, so leaving "
                "them out changed nothing. Check the spelling against the "
                "User Summary sheet — names are matched exactly, bar case.")
    # Which transects are in there, said out loud. An export of the shared
    # multiple-choice set spans the project, so "3,000 rows" on its own does
    # not tell anybody whether they are looking at one transect or twenty.
    if "transect_id" in flat.columns:
        seen = flat["transect_id"].dropna().astype(str)
        seen = sorted({s for s in seen if s.strip()})
        if seen:
            shown = ", ".join(seen[:8]) + (" …" if len(seen) > 8 else "")
            result.lines.append(f"{len(seen)} transect(s): {shown}")
        # Counted only on an unfiltered run, which is the only run where the
        # number is knowable: the filter is an `isin`, so by the time a
        # filtered frame comes back the untagged rows are already gone.
        blank = int(len(flat) - len(flat["transect_id"].dropna()))
        if blank and not transects:
            result.warnings.append(
                f"{blank:,} row(s) carry no transect_id — subjects uploaded "
                "before that field was stamped. A transect filter cannot see "
                "them, so they will be left out of a filtered report.")
    # A missing subject set is not visible in any single number -- it shows
    # up as zeros that look like findings -- so it is said here as well as in
    # the workbook, where somebody running the stage will see it.
    coverage = getattr(analyser, "export_coverage_warnings", None)
    if coverage is not None:
        try:
            result.warnings.extend(coverage(flat))
        except Exception as exc:          # noqa: BLE001 - never worth failing on
            log.warning(f"Could not check export coverage: {exc}")

    # Done on a check as well as a run. It reads subject sets and writes
    # nothing, and a check is where somebody is deciding whether the Toolbox
    # number is worth acting on -- which is the question it answers.
    if check_queues and str(queue_set_ids).strip():
        if progress:
            progress(0.42, "Asking Zooniverse what is still queued…")
        try:
            from . import queues as queues_mod
            from . import zooniverse
            found = queues_mod.check(
                queue_set_ids, flat, connect=zooniverse.connect,
                progress=progress, cancel=cancel)
            result.queues = found
            for entry in found.sets:
                # A set holding none of the Toolbox pile is reassurance, and
                # reassurance belongs in the log, not among the warnings.
                if entry.waiting or entry.error:
                    result.warnings.append(entry.sentence())
                else:
                    result.lines.append(entry.sentence())
        except Exception as exc:          # noqa: BLE001 - reported, not raised
            result.warnings.append(
                f"Could not check the Zooniverse queues: {exc}")

    if cancel is not None and cancel.is_set():
        result.cancelled = True
        return result

    if progress:
        progress(0.5, "Building the summary sheets…")
    filters = {"workflow_id": wf, "source_image": source,
               "transect_id": transects, "exclude_users": excluded}
    sheets = {}
    for i, (name, builder) in enumerate(SHEETS):
        if cancel is not None and cancel.is_set():
            result.cancelled = True
            return result
        fn = getattr(analyser, builder, None)
        if fn is None:
            result.warnings.append(f"{analyser_path().name} has no "
                                   f"{builder}; the "
                                   f"'{name}' sheet was skipped.")
            continue
        try:
            frame = fn(flat, filters) if builder == "build_overview" else fn(flat)
        except Exception as exc:
            result.warnings.append(f"'{name}' could not be built: {exc}")
            continue
        if name == "Overview" and result.queues is not None:
            import pandas as pd
            frame = pd.concat(
                [pd.DataFrame(result.queues.rows(),
                              columns=["Metric", "Value"]), frame],
                ignore_index=True)
        sheets[name] = frame
        result.sheet_rows[name] = len(frame)
        if progress:
            progress(0.5 + 0.35 * (i + 1) / len(SHEETS), f"Built '{name}'…")

    if not sheets:
        result.errors.append("None of the summary sheets could be built — see "
                             "the warnings above.")
        return result

    # Named once, so the check reports the name the real run will use.
    name_for = default_xlsx_name(workflow_id, source or "", transects or "",
                                 exclude_users=excluded)

    if dry_run:
        result.lines.append("A workbook would be written to "
                            f"{Path(output_dir) / name_for}")
        if progress:
            progress(1.0, "Check finished.")
        return result

    target = Path(output_dir) / name_for
    target.parent.mkdir(parents=True, exist_ok=True)
    if progress:
        progress(0.9, "Writing the workbook…")
    colors = getattr(analyser, "SHEET_COLORS", None) or {
        "Overview": getattr(analyser, "TEAL_DARK", None),
        "Transect Completion": getattr(analyser, "GREEN_DARK", None),
        "Workflow Summary": getattr(analyser, "TEAL_MID", None),
        "Subject Summary": getattr(analyser, "TEAL_MID", None),
        "User Summary": "5D6D7E",
        "Answer Breakdown": getattr(analyser, "GREEN_DARK", None),
        "Source Image": getattr(analyser, "ORANGE", None),
        "Time Stats": "7D3C98",
    }
    analyser.write_report(sheets, target,
                          header_colors={k: v for k, v in colors.items() if v})
    result.output_xlsx = target
    log.info(f"Report written: {target}")
    if progress:
        progress(1.0, "Report written.")
    return result
