"""
Retiring subjects on Zooniverse, so volunteers stop being shown settled patches.

Zooniverse retires a subject on its own rules -- usually a classification
count. Those rules do not know what this project knows: that a patch reached
the confirmation threshold three hundred votes ago, or that the crowd voted
"not sure" and the decision has already moved to Toolbox. Until something says
otherwise those subjects stay in the queue, and volunteers spend their evening
on patches whose answer is not in doubt.

This is the second thing in the app that leaves the machine, and the first that
changes something other people are looking at, so it follows the upload stage's
habits: the check reports exactly what it would do and sends nothing, the real
run asks once with a count in the question, and everything it does goes in a log
next to the output so there is an answer to "what did it retire, and when".

One rule holds across every mode, and it is the reason this is safer than it
sounds: a (subject, workflow) pair is only ever retired if Zooniverse has not
retired it already. The modes differ only in which *subjects* they put forward;
what makes a subject actionable is the same test every time. Nothing here can
retire a subject twice, and `unretire_subjects` on the same workflow undoes it.

Retirement is per workflow, not per subject -- a subject sits in several over
its life, and `Workflow.retire_subjects` is a workflow method. The two
export-driven rules read the workflow out of the data, which is the workflow
the subject is still live in. The two manual rules cannot know it, so they ask.
"""

from __future__ import annotations

import csv
import threading
from collections.abc import Callable
from dataclasses import dataclass, field
from datetime import datetime, timezone
from pathlib import Path

from .logging_setup import get_logger

log = get_logger("retire")

#: What the app writes after every real run, beside the report folder.
RETIRE_LOG_NAME = "retire_log.csv"

#: Subjects whose answer is settled but which Zooniverse still has in the
#: queue. `reason` is the value Panoptes stores against the retirement.
SETTLED = "settled"
DEAD_END = "dead_end"
SUBJECT_SET = "subject_set"
ID_LIST = "id_list"

#: consensus_status values, from the analysis script, grouped into the two
#: export-driven rules. Kept as data rather than conditionals so the panel can
#: say what each rule means without restating the logic.
RULE_STATUSES = {
    SETTLED: ("multi_expert", "multi_consensus", "confirm_expert",
              "confirm_pred"),
    DEAD_END: ("voted_review", "stalled_no_consensus"),
}

RULE_TITLES = {
    SETTLED: "Settled, but still being shown",
    DEAD_END: "Dead ends",
    SUBJECT_SET: "Everything in a subject set",
    ID_LIST: "A list of subject IDs",
}

#: Panoptes stores this against the retirement and shows it in the export's
#: ``retirement_reason``. "consensus" is the honest word for the settled rule;
#: a dead end is none of Panoptes' own categories, so it is "other".
RETIREMENT_REASON = {
    SETTLED: "consensus",
    DEAD_END: "other",
    SUBJECT_SET: "other",
    ID_LIST: "other",
}

#: Subjects sent per API call. `retire_subjects` is @batchable and would chunk
#: anyway, but chunking here is what lets progress move, a cancel land between
#: batches, and the log be written as it goes rather than at the end.
BATCH = 50


@dataclass(frozen=True)
class Candidate:
    """One (subject, workflow) pair that could be retired, and why."""

    subject_id: str
    workflow_id: str
    rule: str
    detail: str = ""
    workflow_name: str = ""
    transect_id: str = ""
    source_image: str = ""

    @property
    def key(self) -> tuple[str, str]:
        return (self.subject_id, self.workflow_id)


@dataclass
class RetireResult:
    candidates: list[Candidate] = field(default_factory=list)
    retired: int = 0
    skipped: int = 0
    failed: int = 0
    dry_run: bool = True
    cancelled: bool = False
    log_path: Path | None = None
    by_rule: dict[str, int] = field(default_factory=dict)
    lines: list[str] = field(default_factory=list)
    warnings: list[str] = field(default_factory=list)
    errors: list[str] = field(default_factory=list)

    @property
    def ok(self) -> bool:
        return not self.errors and not self.cancelled

    def question(self) -> str:
        """What the app asks before a real run. The count is the whole point."""
        if not self.candidates:
            return ""
        per_rule = "\n".join(
            f"    {RULE_TITLES.get(rule, rule)}: {count:,}"
            for rule, count in sorted(self.by_rule.items()))
        subjects = len({c.subject_id for c in self.candidates})
        return (
            f"Retire {len(self.candidates):,} subject-workflow pair(s), "
            f"covering {subjects:,} subject(s)?\n\n{per_rule}\n\n"
            "Volunteers stop being shown these patches. Classifications "
            "already made are untouched, and a subject can be put back with "
            "unretire_subjects on the same workflow.")

    def summary(self) -> str:
        if self.dry_run:
            head = (f"Checked only - {len(self.candidates):,} subject-workflow "
                    "pair(s) would be retired. Nothing was sent.")
        else:
            head = (f"{self.retired:,} retired  ·  {self.skipped:,} already "
                    f"done  ·  {self.failed:,} failed")
        out = [head]
        for rule, count in sorted(self.by_rule.items()):
            out.append(f"  {RULE_TITLES.get(rule, rule):<32} {count:>7,}")
        out += self.lines
        return "\n".join(out)


# --------------------------------------------------------------------------
#  Choosing what to retire
# --------------------------------------------------------------------------


def parse_ids(text: str) -> list[str]:
    """Subject IDs from a pasted box: commas, spaces and newlines all separate.

    Same shape as the export page's id parsing, because the same people paste
    from the same spreadsheet columns.
    """
    out: list[str] = []
    seen: set[str] = set()
    for chunk in str(text or "").replace(",", " ").split():
        chunk = chunk.strip()
        if chunk and chunk not in seen:
            seen.add(chunk)
            out.append(chunk)
    return out


def from_export(export_csv: str | Path, rules: list[str],
                transect_id: str = "",
                progress: Callable[[float, str], None] | None = None,
                cancel: threading.Event | None = None) -> list[Candidate]:
    """Candidates from the consensus the project already computes.

    Delegates to the analysis script, the same way the report does, so
    "settled" here means exactly what Verified means in the report and in the
    Toolbox rejoin -- one definition of consensus, not three.

    A transect filter is safe to apply before consensus, unlike a workflow or
    date filter: transect_id comes off the subject, so filtering by it keeps
    every vote on every subject it keeps. Filtering by workflow would not, and
    the analysis script warns about exactly that.
    """
    from .report import _load_analyser

    analyser = _load_analyser()
    if progress:
        progress(0.1, f"Reading {Path(export_csv).name}…")

    try:
        flat = analyser.load_and_flatten(
            str(export_csv), workflow_id=None, source_image_filter=None,
            transect_id_filter=(str(transect_id).strip() or None))
    except SystemExit as exc:  # the script exits on an empty filter result
        raise ValueError(
            f"No classifications matched transect '{transect_id}'. Check the "
            "spelling against the export — it has to match the subject "
            "metadata exactly, e.g. EBM_W25_T6.") from exc

    if cancel is not None and cancel.is_set():
        return []
    if progress:
        progress(0.45, "Picking out what is already settled…")

    wanted: set[str] = set()
    for rule in rules:
        wanted.update(RULE_STATUSES.get(rule, ()))
    if not wanted:
        return []

    rule_for_status = {status: rule
                       for rule, statuses in RULE_STATUSES.items()
                       for status in statuses}

    # Only pairs Zooniverse has not retired. A subject in a selected bucket
    # that is already retired everywhere has nothing to do -- which is most of
    # the dead ends, since stalling *is* being retired without a verdict.
    #
    # Judged per (subject, workflow) pair rather than per row. Zooniverse
    # stamps the retirement state as it stands when the export is built onto
    # every row of a pair alike -- checked across two real exports, 9,717
    # pairs, none of them disagreeing with itself -- so row-by-row would give
    # the same answer today. Grouped anyway, because the whole safety of this
    # tool rests on not offering a pair Zooniverse has already retired, and
    # that should not quietly depend on a field being uniform.
    retired = flat["is_retired"].fillna(False).astype(bool)
    ever_retired = retired.groupby(
        [flat["subject_ids"].astype(str),
         flat["workflow_id"].astype(str)]).transform("any")
    live = flat[~ever_retired]
    live = live[live["consensus_status"].isin(wanted)]
    if live.empty:
        return []

    columns = ["subject_ids", "workflow_id", "consensus_status",
               "consensus_detail", "workflow_name", "transect_id",
               "source_image"]
    columns = [c for c in columns if c in live.columns]
    pairs = live[columns].drop_duplicates(subset=["subject_ids",
                                                  "workflow_id"])

    out: list[Candidate] = []
    for row in pairs.itertuples(index=False):
        values = dict(zip(columns, row))
        status = str(values.get("consensus_status") or "")
        out.append(Candidate(
            subject_id=str(values.get("subject_ids") or "").strip(),
            workflow_id=str(values.get("workflow_id") or "").strip(),
            rule=rule_for_status.get(status, SETTLED),
            detail=str(values.get("consensus_detail") or status),
            workflow_name=str(values.get("workflow_name") or ""),
            transect_id=str(values.get("transect_id") or ""),
            source_image=str(values.get("source_image") or ""),
        ))
    out = [c for c in out if c.subject_id and c.workflow_id]
    log.info(f"{len(out):,} subject-workflow pair(s) from the export")
    if progress:
        progress(0.6, f"{len(out):,} pair(s) from the export.")
    return out


def from_subject_set(subject_set_id: str, workflow_id: str,
                     progress: Callable[[float, str], None] | None = None,
                     cancel: threading.Event | None = None) -> list[Candidate]:
    """Every subject in one set, for a transect finished in Toolbox.

    Asks Zooniverse what is in the set rather than reading an export: the set
    is the authority on its own contents, and a subject added since the last
    export would be missed otherwise.
    """
    sid = str(subject_set_id).strip()
    wid = str(workflow_id).strip()
    if not sid:
        raise ValueError("Give the subject set ID.")
    if not wid:
        raise ValueError(
            "Give the workflow ID to retire them in. Retirement belongs to a "
            "workflow, not to a subject set — a subject set can be linked to "
            "more than one, and retiring in the wrong one does nothing.")

    # Imported after the arguments are checked, not before: a missing workflow
    # ID is a sentence somebody can act on, and finding that out should not
    # depend on having the Zooniverse client installed.
    from panoptes_client import SubjectSet

    if progress:
        progress(0.2, f"Listing subject set {sid}…")
    out: list[Candidate] = []
    for i, subject in enumerate(SubjectSet(sid).subjects):
        if cancel is not None and (i % 200 == 0):
            if cancel.is_set():
                break
            if progress and i:
                progress(0.3, f"Listed {i:,} subject(s)…")
        out.append(Candidate(subject_id=str(subject.id), workflow_id=wid,
                             rule=SUBJECT_SET,
                             detail=f"everything in subject set {sid}"))
    log.info(f"Subject set {sid}: {len(out):,} subject(s)")
    return out


def from_ids(text: str, workflow_id: str) -> list[Candidate]:
    """A pasted list, for a cleanup the export cannot work out."""
    wid = str(workflow_id).strip()
    if not wid:
        raise ValueError(
            "Give the workflow ID to retire them in. Retirement belongs to a "
            "workflow, not to a subject — retiring in the wrong one does "
            "nothing at all.")
    ids = parse_ids(text)
    return [Candidate(subject_id=i, workflow_id=wid, rule=ID_LIST,
                      detail="given by hand") for i in ids]


# --------------------------------------------------------------------------
#  The log
# --------------------------------------------------------------------------


LOG_FIELDS = ("retired_at", "subject_id", "workflow_id", "rule", "reason",
              "outcome", "detail")


def load_log(path: Path) -> set[tuple[str, str]]:
    """Pairs a previous run already retired, so a re-run is a no-op.

    Keyed on the pair rather than the subject: the same subject is retired
    separately in the yes/no and the multiple-choice workflow, and those are
    two different things to have done.
    """
    if not Path(path).is_file():
        return set()
    try:
        with Path(path).open(newline="", encoding="utf-8") as fh:
            done = {((r.get("subject_id") or "").strip(),
                     (r.get("workflow_id") or "").strip())
                    for r in csv.DictReader(fh)
                    if (r.get("outcome") or "").strip() == "retired"}
        done.discard(("", ""))
        if done:
            log.info(f"Retire log has {len(done):,} pair(s) already done; "
                     "those will be skipped.")
        return done
    except OSError as exc:
        log.warning(f"Could not read {Path(path).name}: {exc}")
        return set()


def _append(path: Path, rows: list[dict]) -> None:
    if not rows:
        return
    path.parent.mkdir(parents=True, exist_ok=True)
    new = not path.exists()
    with path.open("a", newline="", encoding="utf-8") as fh:
        writer = csv.DictWriter(fh, fieldnames=list(LOG_FIELDS))
        if new:
            writer.writeheader()
        writer.writerows(rows)


# --------------------------------------------------------------------------
#  Doing it
# --------------------------------------------------------------------------


def _default_sender(workflow_id: str, subject_ids: list[str],
                    reason: str) -> None:
    from panoptes_client import Workflow

    Workflow(str(workflow_id)).retire_subjects(subject_ids, reason=reason)


def retire(candidates: list[Candidate], output_dir: str | Path,
           dry_run: bool = True,
           progress: Callable[[float, str], None] | None = None,
           cancel: threading.Event | None = None,
           send: Callable[[str, list[str], str], None] | None = None,
           ) -> RetireResult:
    """Retire the given pairs, in batches, logging as it goes.

    ``send`` is the one seam: the real one posts to Zooniverse, and the tests
    pass a fake. Without it every test of the batching, the log and the
    skip-what-is-done path would need a live project and would retire real
    subjects to prove it works.
    """
    result = RetireResult(candidates=list(candidates), dry_run=dry_run)
    out_dir = Path(output_dir)
    log_path = out_dir / RETIRE_LOG_NAME
    result.log_path = log_path

    already = load_log(log_path)
    fresh = [c for c in candidates if c.key not in already]
    result.skipped = len(candidates) - len(fresh)
    for candidate in fresh:
        result.by_rule[candidate.rule] = result.by_rule.get(candidate.rule, 0) + 1
    result.candidates = fresh

    subjects = len({c.subject_id for c in fresh})
    result.lines.append(
        f"{len(fresh):,} pair(s) to retire, covering {subjects:,} subject(s)")
    if result.skipped:
        result.lines.append(
            f"{result.skipped:,} pair(s) are in {RETIRE_LOG_NAME} already")

    if not fresh:
        result.lines.append("Nothing to do.")
        if progress:
            progress(1.0, "Nothing to retire.")
        return result

    if dry_run:
        shown = ", ".join(sorted({c.workflow_id for c in fresh}))
        result.lines.append(f"Workflow(s) it would post to: {shown}")
        result.lines.append(f"A log would be written to {log_path}")
        if progress:
            progress(1.0, "Check finished.")
        return result

    sender = send or _default_sender
    # One call per (workflow, reason): the API retires within a workflow and
    # stores one reason per call, so the batches cannot be mixed.
    groups: dict[tuple[str, str], list[Candidate]] = {}
    for candidate in fresh:
        key = (candidate.workflow_id, RETIREMENT_REASON.get(candidate.rule,
                                                            "other"))
        groups.setdefault(key, []).append(candidate)

    done = 0
    for (workflow_id, reason), group in groups.items():
        for start in range(0, len(group), BATCH):
            if cancel is not None and cancel.is_set():
                result.cancelled = True
                result.lines.append(
                    "Stopped early. What was retired stays retired and is in "
                    "the log.")
                return result
            batch = group[start:start + BATCH]
            stamp = datetime.now(timezone.utc).isoformat(timespec="seconds")
            try:
                sender(workflow_id, [c.subject_id for c in batch], reason)
            except Exception as exc:          # noqa: BLE001 - reported, not raised
                result.failed += len(batch)
                message = f"workflow {workflow_id}: {exc}"
                result.errors.append(message)
                log.warning(f"Batch failed, {message}")
                _append(log_path, [{
                    "retired_at": stamp, "subject_id": c.subject_id,
                    "workflow_id": workflow_id, "rule": c.rule,
                    "reason": reason, "outcome": "failed",
                    "detail": str(exc)[:200]} for c in batch])
            else:
                result.retired += len(batch)
                _append(log_path, [{
                    "retired_at": stamp, "subject_id": c.subject_id,
                    "workflow_id": workflow_id, "rule": c.rule,
                    "reason": reason, "outcome": "retired",
                    "detail": c.detail} for c in batch])
            done += len(batch)
            if progress:
                progress(min(1.0, done / len(fresh)),
                         f"Retired {result.retired:,} of {len(fresh):,}…")

    if result.failed:
        result.warnings.append(
            f"{result.failed:,} subject(s) could not be retired. They are in "
            f"{RETIRE_LOG_NAME} with outcome 'failed'; running this again "
            "retries them and skips the ones that worked.")
    if progress:
        progress(1.0, "Retirement finished.")
    return result


def collect(cfg, progress: Callable[[float, str], None] | None = None,
            cancel: threading.Event | None = None) -> list[Candidate]:
    """Every candidate the settings ask for, from all four rules at once.

    De-duplicated on the pair, keeping the first rule that put it forward, so
    a subject named by both a rule and a pasted list is retired once and
    logged under one reason.
    """
    settings = cfg.retire
    rules = [rule for rule, on in ((SETTLED, settings.settled),
                                   (DEAD_END, settings.dead_ends)) if on]

    found: list[Candidate] = []
    if rules:
        if not settings.export_csv:
            raise ValueError(
                "Choose the classifications export — the settled and "
                "dead-end rules are worked out from it.")
        found += from_export(settings.export_csv, rules,
                             transect_id=settings.transect_id,
                             progress=progress, cancel=cancel)
    if settings.subject_set_id.strip():
        found += from_subject_set(settings.subject_set_id,
                                  settings.workflow_id,
                                  progress=progress, cancel=cancel)
    if settings.subject_ids.strip():
        found += from_ids(settings.subject_ids, settings.workflow_id)

    seen: set[tuple[str, str]] = set()
    unique: list[Candidate] = []
    for candidate in found:
        if candidate.key in seen:
            continue
        seen.add(candidate.key)
        unique.append(candidate)
    return unique
