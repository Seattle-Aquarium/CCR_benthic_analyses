"""
One volunteer's answers, next to what everyone else said about the same patch.

The report covers the project: how far each transect has come, how the crowd
voted, who classified how much. This answers a different question -- is *this
person* getting it right? -- and it needs a different shape of table: one row
per classification they made, with the reference answer for that same subject
beside it.

The reference is computed leave-one-out. Their own vote is taken out before
the others are counted, because on a subject retired at five votes a volunteer
is a fifth of "the consensus" they would otherwise be scored against, and a
rubber-stamper would come out looking 80% right by having helped decide it.
``others_n`` and ``others_agreement`` travel with every row so a verdict can
always be read back to the votes it came from.

Expert answers outrank the crowd. A patch reviewed in workflow 31534/31535 has
an answer somebody is paid to be sure of, so where one exists it is the
reference and the crowd is ignored.

Read by streaming the export twice rather than by flattening it. The whole
project export is 1.7 GB, and one volunteer's work is a thin slice of it:
pass one finds the subjects they touched, pass two keeps every vote on those
subjects. Flattening the file first, the way the report does, costs minutes and
several GB of RAM to then throw almost all of it away.

Thresholds, the workflow groupings and the answer-cleaning rules come from
``scripts/analyze_classifications.py`` -- the same module the report delegates to
-- so "consensus" means here exactly what it means in the report and in the
Toolbox rejoin.

The multiple-choice answer is read here rather than borrowed, because this was
written before those scripts read it correctly: they stopped at T3, so brown
algae (T4), green algae (T5) and sessile invert (T6) lost their sub-answer and
collapsed to the broad group, and scoring a volunteer that way marked them
wrong for having been more specific. Both scripts read every task now and
qualify the answer with its group, the same as `_parse_answer` does here --
`tests/test_multi_label_rule.py` holds the three copies to the same answer.
"""

from __future__ import annotations

import csv
import json
import threading
from collections import defaultdict
from collections.abc import Callable
from dataclasses import dataclass, field
from datetime import datetime
from pathlib import Path

from .logging_setup import get_logger
from .report import _load_analyser, analyser_path, available  # noqa: F401

log = get_logger("volunteers")

#: An annotations cell on a long workflow is comfortably over the 128 KB
#: default. Same limit the report uses when it streams.
_FIELD_LIMIT = 10_000_000

#: Follow-up tasks, most specific first. T0 is the broad group and is the
#: fallback; T1-T6 are the "if kelp, is it..." branches, one per group. The
#: analysis script stops at T3 and so drops T4-T6 -- see the module docstring.
ANSWER_TASKS = ("T6", "T5", "T4", "T3", "T2", "T1")

#: Detail rows written into the workbook. Beyond this Excel styling takes
#: longer than the analysis; the full table always goes out as CSV beside it,
#: so nothing is lost by the cap.
MAX_DETAIL_ROWS = 20_000

AGREED = "Agreed"
DISAGREED = "Disagreed"
UNSCORED = "Not scored"


@dataclass
class ReviewResult:
    export_csv: Path | None = None
    user_name: str = ""
    output_xlsx: Path | None = None
    output_csv: Path | None = None
    rows: int = 0
    subjects: int = 0
    scored: int = 0
    agreed: int = 0
    dry_run: bool = False
    cancelled: bool = False
    sheet_rows: dict[str, int] = field(default_factory=dict)
    lines: list[str] = field(default_factory=list)
    warnings: list[str] = field(default_factory=list)
    errors: list[str] = field(default_factory=list)

    @property
    def ok(self) -> bool:
        return not self.errors and not self.cancelled

    @property
    def agreement(self) -> float | None:
        """Share of scored classifications that matched the reference."""
        return (self.agreed / self.scored) if self.scored else None

    def summary(self) -> str:
        if self.dry_run:
            head = (f"Checked only - {self.user_name} has {self.rows:,} "
                    f"classification(s) on {self.subjects:,} subject(s) in "
                    "this export. No workbook was written.")
        else:
            head = (f"{self.user_name}: {self.rows:,} classification(s) on "
                    f"{self.subjects:,} subject(s)")
        out = [head]
        out += self.lines
        for name, count in self.sheet_rows.items():
            out.append(f"  {name:<24} {count:>6,} rows")
        return "\n".join(out)


# --------------------------------------------------------------------------
#  Reading the export
# --------------------------------------------------------------------------


def _norm(name: str | None) -> str:
    return str(name or "").strip().lower()


def users_in(export_csv: str | Path,
             cancel: threading.Event | None = None,
             min_rows: int = 1) -> list[tuple[str, int, int]]:
    """(user name, classifications, distinct subjects), busiest first.

    Streamed, for the same reason the transect list is: this fills in a picker,
    and nobody should wait two minutes to find out how a name is spelt. Signed-
    out volunteers arrive as ``not-logged-in-<hash>``; they are counted but
    cannot be reviewed usefully, since the hash changes per session.
    """
    csv.field_size_limit(_FIELD_LIMIT)
    rows: dict[str, int] = defaultdict(int)
    subjects: dict[str, set] = defaultdict(set)
    with Path(export_csv).open(newline="", encoding="utf-8") as fh:
        for i, row in enumerate(csv.DictReader(fh)):
            if cancel is not None and (i % 5000 == 0) and cancel.is_set():
                break
            name = str(row.get("user_name") or "").strip()
            rows[name] += 1
            subjects[name].add(row.get("subject_ids"))
    out = [(name, n, len(subjects[name])) for name, n in rows.items()
           if n >= min_rows]
    out.sort(key=lambda r: (-r[1], _norm(r[0])))
    log.info(f"{Path(export_csv).name}: {len(out)} volunteer(s)")
    return out


def _subjects_for_user(export_csv: Path, user: str,
                       cancel: threading.Event | None,
                       progress: Callable[[float, str], None] | None,
                       ) -> tuple[set[str], int]:
    """Pass one: which subjects this volunteer classified, and how often."""
    target = _norm(user)
    subjects: set[str] = set()
    rows = 0
    with export_csv.open(newline="", encoding="utf-8") as fh:
        for i, row in enumerate(csv.DictReader(fh)):
            if cancel is not None and (i % 5000 == 0):
                if cancel.is_set():
                    break
                if progress and i:
                    progress(0.1, f"Looking for {user}… {i:,} rows read")
            if _norm(row.get("user_name")) == target:
                rows += 1
                subjects.add(row.get("subject_ids"))
    return subjects, rows


def _parse_answer(annotations: str, is_multi: bool, clean) -> tuple[str, str]:
    """(answer, broad group) for one classification.

    Multiple choice: the group from T0, and the sub-answer from whichever
    follow-up task was answered -- falling back to the group when the volunteer
    stopped there, which is what "Not sure" and "Mobile species" do by design.
    Yes/No: the single task's answer, and no group.

    The group is kept on the front of the answer -- "Red algae - Filamentous"
    rather than "Filamentous" -- because the sub-answers are not unique across
    groups. "Filamentous" and "Leafy" are both an option under red algae and
    under brown algae, and comparing the bare labels scored one volunteer's
    "brown algae, filamentous" as agreeing with everyone else's "red algae,
    filamentous" while the group column beside it said they differed. Two
    different answers, and the qualified label is also the one worth reading
    in the sheet.
    """
    try:
        ann = json.loads(annotations)
    except ValueError:
        return "", ""
    if not isinstance(ann, list) or not ann:
        return "", ""
    if not is_multi:
        return clean(_value_text(ann[0].get("value"))), ""

    by_task = {d.get("task"): d.get("value") for d in ann
               if isinstance(d, dict) and "task" in d}
    group = clean(_value_text(by_task.get("T0")))
    sub = ""
    for task in ANSWER_TASKS:
        text = clean(_value_text(by_task.get(task)))
        if text:
            sub = text
            break
    if sub and group and sub != group:
        return f"{group} - {sub}", group
    return (sub or group), group


def _value_text(value) -> str:
    """Coerce an annotation value (str/num/list/dict) to text."""
    if value is None:
        return ""
    if isinstance(value, str):
        return value.strip()
    if isinstance(value, (int, float, bool)):
        return str(value)
    if isinstance(value, list):
        return ", ".join(str(v).strip() for v in value if str(v).strip())
    if isinstance(value, dict):
        for key in ("choice", "label", "value", "answers"):
            if key in value:
                text = _value_text(value.get(key))
                if text:
                    return text
        return ""
    return str(value).strip()


def _duration(metadata: str) -> float | None:
    try:
        meta = json.loads(metadata)
        started = datetime.fromisoformat(
            str(meta["started_at"]).replace("Z", "+00:00"))
        finished = datetime.fromisoformat(
            str(meta["finished_at"]).replace("Z", "+00:00"))
    except (ValueError, KeyError, TypeError):
        return None
    return max(0.0, (finished - started).total_seconds())


def _subject_fields(subject_data: str) -> dict:
    out = {"source_image": "", "transect_id": "", "filename": "",
           "model_pred_name": "", "retired": False}
    try:
        data = json.loads(subject_data)
    except ValueError:
        return out
    for meta in data.values():
        if not isinstance(meta, dict):
            continue
        out["source_image"] = str(meta.get("source_image") or "")
        out["transect_id"] = str(meta.get("transect_id") or "")
        out["filename"] = str(meta.get("filename") or "")
        out["model_pred_name"] = str(meta.get("model_pred_name") or "")
        out["retired"] = isinstance(meta.get("retired"), dict)
        break
    return out


def _votes_on(export_csv: Path, subjects: set[str], user: str, analyser,
              cancel: threading.Event | None,
              progress: Callable[[float, str], None] | None) -> list[dict]:
    """Pass two: every vote cast on those subjects, by anybody.

    Other people's votes are kept thin -- who, which patch, which stage, what
    they said. Only the reviewed volunteer's own rows carry the patch filename,
    the still, the model's label and the rest, because only those are written
    out row by row.

    This is not a micro-optimisation. A volunteer with fifty thousand patches
    to their name pulls in a million votes at twenty votes a patch, and holding
    the full record for every one of them is gigabytes and a JSON parse per row
    that nothing reads.
    """
    yesno = set(analyser.YESNO_WORKFLOW_IDS) | set(
        analyser.YESNO_EXPERT_WORKFLOW_IDS)
    multi = set(analyser.MULTI_WORKFLOW_IDS) | set(
        analyser.MULTI_EXPERT_WORKFLOW_IDS)
    expert = set(analyser.YESNO_EXPERT_WORKFLOW_IDS) | set(
        analyser.MULTI_EXPERT_WORKFLOW_IDS)
    clean = analyser.clean_answer
    target = _norm(user)

    out: list[dict] = []
    with export_csv.open(newline="", encoding="utf-8") as fh:
        for i, row in enumerate(csv.DictReader(fh)):
            if cancel is not None and (i % 5000 == 0):
                if cancel.is_set():
                    break
                if progress and i:
                    progress(0.4, f"Collecting the other votes… {i:,} rows read")
            if row.get("subject_ids") not in subjects:
                continue
            try:
                wf = int(row.get("workflow_id") or 0)
            except ValueError:
                wf = 0
            is_multi = wf in multi
            # A workflow this export carries that is in neither set is not
            # part of the two-stage pipeline -- a tutorial or a retired
            # workflow -- and has no answer worth scoring.
            if not is_multi and wf not in yesno:
                continue
            answer, group = _parse_answer(row.get("annotations") or "",
                                          is_multi, clean)
            name = str(row.get("user_name") or "").strip()
            rec = {
                "user_name": name,
                "stage": "Multiple choice" if is_multi else "Yes/No",
                "is_expert": wf in expert,
                "subject_ids": row.get("subject_ids") or "",
                "duration_s": _duration(row.get("metadata") or ""),
                "answer": answer,
                "group": group,
            }
            if _norm(name) == target:
                rec.update({
                    "classification_id": row.get("classification_id") or "",
                    "workflow_id": wf,
                    "workflow_name": str(row.get("workflow_name") or ""),
                    "created_at": str(row.get("created_at") or "")[:19],
                })
                rec.update(_subject_fields(row.get("subject_data") or ""))
            out.append(rec)
    return out


# --------------------------------------------------------------------------
#  Scoring
# --------------------------------------------------------------------------


def _yesno_bucket(answer: str) -> str:
    """Yes/No answers collapse to two outcomes, the way consensus counts them.

    "No / Not sure" is one option in the workflow, and the analysis script
    counts anything containing "no" that is not a plain "yes" as a No. Scoring
    has to agree with it, or a volunteer could be marked as disagreeing with a
    consensus their own vote helped build.
    """
    low = _norm(answer)
    if not low:
        return ""
    if low == "yes":
        return "Yes"
    return "No / Not sure" if "no" in low else answer.strip()


def _majority(answers: list[str]) -> tuple[str, int, int]:
    """(top answer, votes for it, votes cast). Ties break alphabetically."""
    answers = [a for a in answers if a]
    if not answers:
        return "", 0, 0
    counts: dict[str, int] = defaultdict(int)
    for a in answers:
        counts[a] += 1
    top = sorted(counts.items(), key=lambda kv: (-kv[1], kv[0]))[0]
    return top[0], top[1], len(answers)


def _reference(others: list[dict], stage: str, analyser) -> dict:
    """What the subject's answer is, judged without the reviewed volunteer.

    Expert first and alone where it exists: one expert answer settles a patch,
    and a crowd that disagrees with it is the thing being measured, not the
    measure. Otherwise the other volunteers' plurality, carrying the vote
    count and agreement so a thin reference can be told from a solid one.
    """
    multi = stage == "Multiple choice"
    min_n = (analyser.MULTI_AGREE_MIN_N if multi
             else analyser.YESNO_AGREE_MIN_N)
    min_frac = (analyser.MULTI_AGREE_MIN_FRAC if multi
                else analyser.YESNO_AGREE_MIN_FRAC)

    experts = [o for o in others if o["is_expert"]]
    if experts:
        pool, source, min_n = experts, "Expert review", analyser.EXPERT_MIN_N
    else:
        pool, source = others, "Other volunteers"

    top, hits, n = _majority([o["bucket"] for o in pool])
    if not n:
        return {"reference": "", "reference_source": "Nobody else voted",
                "reference_group": "", "others_n": 0, "others_agreement": None,
                "reference_strength": "None — only voter"}

    agreement = hits / n
    strong = n >= min_n and agreement >= min_frac
    # The group behind the reference answer, for the group-level comparison.
    groups = [o["group"] for o in pool if o["bucket"] == top and o["group"]]
    return {
        "reference": top,
        "reference_source": source,
        "reference_group": groups[0] if groups else "",
        "others_n": n,
        "others_agreement": agreement,
        "reference_strength": ("Strong — meets the consensus threshold"
                               if strong else
                               f"Weak — {hits} of {n} agree, below the "
                               f"{int(min_frac * 100)}% / {min_n}-vote bar"),
    }


def _score(records: list[dict], user: str, analyser) -> list[dict]:
    """One scored row per classification the volunteer made."""
    target = _norm(user)
    for rec in records:
        rec["bucket"] = (rec["answer"] if rec["stage"] == "Multiple choice"
                         else _yesno_bucket(rec["answer"]))

    by_subject_stage: dict[tuple[str, str], list[dict]] = defaultdict(list)
    for rec in records:
        by_subject_stage[(rec["subject_ids"], rec["stage"])].append(rec)

    scored: list[dict] = []
    for rec in records:
        if _norm(rec["user_name"]) != target:
            continue
        peers = by_subject_stage[(rec["subject_ids"], rec["stage"])]
        others = [o for o in peers if _norm(o["user_name"]) != target]
        ref = _reference(others, rec["stage"], analyser)

        mine = rec["bucket"]
        if not ref["reference"] or not mine:
            verdict = UNSCORED
        elif mine == ref["reference"]:
            verdict = AGREED
        else:
            verdict = DISAGREED

        group_verdict = ""
        if rec["stage"] == "Multiple choice" and ref["reference_group"] and rec["group"]:
            group_verdict = ("Same group" if rec["group"] == ref["reference_group"]
                             else "Different group")

        scored.append({**rec, **ref, "verdict": verdict,
                       "group_verdict": group_verdict,
                       "my_answer": mine})
    scored.sort(key=lambda r: (r["stage"], r["created_at"]))
    return scored


def _peer_rates(records: list[dict], user: str, analyser,
                min_rows: int = 20) -> list[tuple[str, int, float]]:
    """Every volunteer's agreement rate on these same subjects, scored alike.

    An agreement rate on its own says very little -- 73% is good on patches
    everybody finds hard and poor on obvious ones. The honest scale is the
    other volunteers who saw the same subjects, scored the same leave-one-out
    way, so this is what makes the headline number mean anything.
    """
    target = _norm(user)
    by_subject_stage: dict[tuple[str, str], list[dict]] = defaultdict(list)
    for rec in records:
        by_subject_stage[(rec["subject_ids"], rec["stage"])].append(rec)

    scored: dict[str, int] = defaultdict(int)
    agreed: dict[str, int] = defaultdict(int)
    #: Matching is case-insensitive, but the sheet shows the name Zooniverse
    #: shows, not a lower-cased one -- somebody looking for TheMightyAnimal-
    #: Observer should find it spelt the way they know it.
    shown: dict[str, str] = {}
    for (_subject, stage), peers in by_subject_stage.items():
        for rec in peers:
            name = _norm(rec["user_name"])
            if name.startswith("not-logged-in"):
                continue
            others = [o for o in peers if _norm(o["user_name"]) != name]
            ref = _reference(others, stage, analyser)
            if not ref["reference"] or not rec["bucket"]:
                continue
            shown.setdefault(name, rec["user_name"])
            scored[name] += 1
            if rec["bucket"] == ref["reference"]:
                agreed[name] += 1

    out = [(shown.get(name, name), scored[name], agreed[name] / scored[name])
           for name in scored
           if scored[name] >= min_rows or name == target]
    out.sort(key=lambda r: -r[2])
    return out


def _pct(value: float | None) -> str:
    return "—" if value is None else f"{value * 100:.1f}%"


def _or_note(frame: "pd.DataFrame", note: str) -> "pd.DataFrame":  # noqa: F821
    """A sheet with nothing in it says why, rather than being blank.

    Two reasons. A volunteer with no disagreements at all is good news and the
    sheet should say so instead of leaving somebody to wonder whether the tool
    ran. And a frame with no columns at all -- which is what pandas gives for
    an empty list of rows -- makes the workbook writer fail on "invalid column
    index 0", so an empty sheet used to take the whole review down with it.
    """
    import pandas as pd

    if len(frame.columns) == 0:
        return pd.DataFrame([{"Nothing to show": note}])
    if frame.empty:
        blank = {column: "" for column in frame.columns}
        blank[frame.columns[0]] = note
        return pd.DataFrame([blank])
    return frame


def _summary_sheet(scored: list[dict], records: list[dict], user: str,
                   peers: list[tuple[str, int, float]],
                   export_csv: Path) -> "pd.DataFrame":  # noqa: F821
    import pandas as pd

    rows: list[dict] = []

    def say(measure: str, value, meaning: str = "") -> None:
        rows.append({"Measure": measure, "Value": value,
                     "What it means": meaning})

    n_scored = sum(1 for r in scored if r["verdict"] != UNSCORED)
    n_agreed = sum(1 for r in scored if r["verdict"] == AGREED)
    rate = (n_agreed / n_scored) if n_scored else None

    expert_rows = [r for r in scored
                   if r["reference_source"] == "Expert review"
                   and r["verdict"] != UNSCORED]
    expert_agreed = sum(1 for r in expert_rows if r["verdict"] == AGREED)
    expert_rate = (expert_agreed / len(expert_rows)) if expert_rows else None

    # Crowd only. An expert reference clears the "strong" bar on one vote by
    # design, so counting those here would make this line a copy of the
    # expert one under a heading that says crowd.
    strong = [r for r in scored
              if r["verdict"] != UNSCORED
              and r["reference_source"] == "Other volunteers"
              and r["reference_strength"].startswith("Strong")]
    strong_agreed = sum(1 for r in strong if r["verdict"] == AGREED)
    strong_rate = (strong_agreed / len(strong)) if strong else None

    say("Volunteer", user)
    say("Export", export_csv.name)
    say("Reviewed on", f"{datetime.now():%Y-%m-%d %H:%M}")
    say("", "")

    say("Classifications in this export", len(scored),
        "Every answer this volunteer gave, across both pipeline stages.")
    say("Subjects they were shown", len({r["subject_ids"] for r in scored}),
        "Distinct patches. Fewer than the line above when a subject came "
        "round again in the second stage.")
    say("Stages worked", ", ".join(sorted({r["stage"] for r in scored})) or "—",
        "Yes/No asks whether the model's label is right; Multiple choice asks "
        "what the dot is actually on.")
    first = min((r["created_at"] for r in scored if r["created_at"]), default="")
    last = max((r["created_at"] for r in scored if r["created_at"]), default="")
    say("First and last", f"{first[:10]} to {last[:10]}" if first else "—",
        "The span they have been active over in this export.")
    say("", "")

    say("Answers with something to check against", n_scored,
        f"{_pct(n_scored / len(scored) if scored else None)} of their work. "
        "The rest are patches nobody else has voted on yet, so there is "
        "nothing to compare them with — not a mark against them.")
    say("Agreed with the reference answer", n_agreed,
        "Their own vote is always taken out before the others are counted, so "
        "they are never being scored against themselves.")
    say("AGREEMENT RATE", _pct(rate),
        "The headline. Read it next to the volunteer table at the bottom of "
        "this sheet — on its own a percentage here means very little.")
    say("", "")

    say("Checked against an expert answer", len(expert_rows),
        "Patches that went through the expert-review workflow. This is the "
        "reference to trust where it exists.")
    say("Agreement with the experts", _pct(expert_rate),
        "If this is high and the overall rate is not, they are disagreeing "
        "with the crowd, not with the truth." if expert_rate is not None
        else "No expert-reviewed patch of theirs is in this export, so there "
             "is no gold standard to check them against here.")
    say("Checked against a settled crowd vote", len(strong),
        "Subjects with no expert answer, where the other volunteers still "
        "reached the project's own consensus bar — so the reference is a "
        "settled vote rather than one or two opinions.")
    if not strong:
        strong_note = ("Every scored patch of theirs had an expert answer, or "
                       "none of the crowd votes settled, so there is no "
                       "separate crowd comparison to make.")
    elif len(strong) < 30:
        strong_note = (f"Only {len(strong)} patches, so read this as a hint "
                       "rather than a measurement — a handful of patches can "
                       "swing it by tens of points. In multiple choice the "
                       "crowd rarely settles on one species, which is why "
                       "there are so few.")
    else:
        strong_note = ("The strictest crowd-only comparison: clear-cut "
                       "patches, experts set aside.")
    say("Agreement on those", _pct(strong_rate), strong_note)
    say("", "")

    disagreed = [r for r in scored if r["verdict"] == DISAGREED]
    expert_disagreed = [r for r in disagreed
                        if r["reference_source"] == "Expert review"]
    say("Disagreements to look at", len(disagreed),
        "Listed one per row on the 'Disagreements' sheet, with the patch "
        "filename so it can be pulled up.")
    say("…of those, against an expert", len(expert_disagreed),
        "Start here. These are the clearest cases of a wrong answer, if any.")

    same_group = [r for r in scored if r["group_verdict"] == "Same group"]
    diff_group = [r for r in scored if r["group_verdict"] == "Different group"]
    if same_group or diff_group:
        group_n = len(same_group) + len(diff_group)
        say("", "")
        # The species rate over the *same* rows, so the two can be compared.
        # Without it a group figure of 53% sits under a headline of 63% and
        # reads as the worse number, when the headline is mostly Yes/No -- a
        # two-way question -- and this covers multiple choice only. Two
        # different subsets, and the only honest comparison is within one.
        multi_scored = [r for r in scored
                        if r["group_verdict"] and r["verdict"] != UNSCORED]
        multi_rate = (sum(1 for r in multi_scored if r["verdict"] == AGREED)
                      / len(multi_scored)) if multi_scored else None
        say("Multiple choice: exact species", _pct(multi_rate),
            f"Over the {len(multi_scored):,} multiple-choice answers with a "
            "reference. Low for everybody — there are thirty-odd species to "
            "choose from and the crowd rarely settles on one.")
        say("GROUP-LEVEL AGREEMENT", _pct(len(same_group) / group_n),
            "The same answers judged on the broad group instead: kelp vs red "
            "algae vs substrate. Compare it with the line directly above, not "
            "with the headline rate — that one is mostly Yes/No, a two-way "
            "question, so it scores higher for reasons that have nothing to "
            "do with this volunteer. This is the number to judge somebody on.")
        near = sum(1 for r in disagreed if r["group_verdict"] == "Same group")
        say("Near misses", near,
            "Disagreements where they still picked the right broad group and "
            "differed only on the species below it. Not the same kind of "
            "problem as calling substrate 'kelp'.")
        say("Wrong group", len(diff_group),
            "Answers in a different broad group from the reference. These are "
            "the ones worth retraining on.")
    say("", "")

    mine = [r["duration_s"] for r in scored if r["duration_s"] is not None]
    theirs = [r["duration_s"] for r in records
              if r["duration_s"] is not None
              and _norm(r["user_name"]) != _norm(user)]
    if mine:
        mine_median = sorted(mine)[len(mine) // 2]
        say("Median seconds per patch", f"{mine_median:.1f}",
            "How long they look at a patch before answering.")
        if theirs:
            peer_median = sorted(theirs)[len(theirs) // 2]
            ratio = mine_median / peer_median if peer_median else 0
            say("Everyone else, same subjects", f"{peer_median:.1f}",
                f"They take {ratio:.1f}x as long as the median volunteer on "
                "these patches. Much faster than everyone else, with a low "
                "agreement rate, is the clicking-through pattern; much "
                "slower is somebody finding it hard.")
        quick = sum(1 for d in mine if d < 2)
        if quick:
            say("Answered in under 2 seconds", quick,
                f"{_pct(quick / len(mine))} of their answers. A patch cannot "
                "really be judged that fast, so a large share here means the "
                "agreement rate above is partly luck.")
    say("", "")

    if peers:
        rates = sorted(r for _n, _c, r in peers)
        median = rates[len(rates) // 2]
        position = sum(1 for _n, _c, r in peers if r > (rate or 0)) + 1
        say("Volunteers to compare them with", len(peers),
            "Everyone who worked on these same subjects and has enough "
            "answers to rate, scored exactly the same way. The full list is "
            "on the 'How they compare' sheet.")
        say("Where they rank", f"{position} of {len(peers)}",
            "By agreement rate. Mid-table is the normal place to be — these "
            "patches are genuinely hard, and nobody is near 100%.")
        say("Typical volunteer on these patches", _pct(median),
            "The median rate. This is the number the headline above should be "
            "read against: the same percentage can be good or poor depending "
            "on how hard the patches were.")
        say("Best and worst of them", f"{_pct(rates[-1])} to {_pct(rates[0])}",
            "The spread. A rate near the bottom of this range is the one to "
            "act on.")

    return pd.DataFrame(rows)


def _peer_sheet(peers: list[tuple[str, int, float]],
                user: str) -> "pd.DataFrame":  # noqa: F821
    """Every volunteer on these subjects, best agreement first.

    Scored identically to the person being reviewed, so the whole column is
    comparable -- which makes this the one place that answers "is this rate
    actually bad?", and incidentally shows who else is worth a look.
    """
    import pandas as pd

    rows = []
    for position, (name, count, rate) in enumerate(peers, start=1):
        is_them = _norm(name) == _norm(user)
        rows.append({
            "Rank": position,
            "Volunteer": name,
            "Agreement rate": _pct(rate),
            "Answers with a reference": count,
            "": "<-- the volunteer being reviewed" if is_them else "",
        })
    return pd.DataFrame(rows)


def _detail_sheet(scored: list[dict]) -> "pd.DataFrame":  # noqa: F821
    """One row per classification: what they said, what the reference said."""
    import pandas as pd

    rows = []
    for r in scored:
        rows.append({
            "Subject ID": r["subject_ids"],
            "Transect": r["transect_id"],
            "Source still": r["source_image"],
            "Patch file": r["filename"],
            "Stage": r["stage"],
            "Workflow": f"{r['workflow_id']} {r['workflow_name']}".strip(),
            "Model's label on the patch": r["model_pred_name"],
            "They answered": r["my_answer"],
            "Reference answer": r["reference"],
            "Reference came from": r["reference_source"],
            "How solid the reference is": r["reference_strength"],
            "Other votes counted": r["others_n"],
            "Agreement among the others": _pct(r["others_agreement"]),
            "Verdict": r["verdict"],
            "Broad group": r["group"],
            "Group verdict": r["group_verdict"],
            "Seconds spent": (None if r["duration_s"] is None
                              else round(r["duration_s"], 1)),
            "When": r["created_at"],
            "Classification ID": r["classification_id"],
        })
    return pd.DataFrame(rows)


def _disagreement_sheet(detail: "pd.DataFrame") -> "pd.DataFrame":  # noqa: F821
    """The same columns, cut to the rows worth a second look, worst first."""
    if detail.empty:
        return detail
    out = detail[detail["Verdict"] == DISAGREED].copy()
    if out.empty:
        return out
    # Expert disagreements first, then settled crowd votes, then the thin
    # references -- which is the order somebody should spend attention in.
    rank = {"Expert review": 0, "Other volunteers": 1}
    out["_r"] = out["Reference came from"].map(rank).fillna(2)
    out["_s"] = (~out["How solid the reference is"].astype(str)
                 .str.startswith("Strong")).astype(int)
    out = out.sort_values(["_r", "_s", "Transect", "Source still"])
    return out.drop(columns=["_r", "_s"])


def _pattern_sheet(scored: list[dict]) -> "pd.DataFrame":  # noqa: F821
    """What they pick, against what the reference says on the same patches.

    A volunteer can have a fair agreement rate and still be skewed -- always
    answering "Yes", or reaching for "Substrate" when unsure. Comparing the two
    distributions is what shows that up.

    Both shares are counted over the same rows: the patches that have a
    reference answer at all. Comparing their whole output against a reference
    that only covers a third of it would put the two percentages on different
    denominators and invent a skew that is not there -- which is exactly what
    the first draft of this sheet did.
    """
    import pandas as pd

    rows = []
    for stage in sorted({r["stage"] for r in scored}):
        here = [r for r in scored if r["stage"] == stage]
        refs = [r for r in here if r["reference"] and r["my_answer"]]
        mine: dict[str, int] = defaultdict(int)
        ref: dict[str, int] = defaultdict(int)
        everything: dict[str, int] = defaultdict(int)
        for r in here:
            if r["my_answer"]:
                everything[r["my_answer"]] += 1
        for r in refs:
            mine[r["my_answer"]] += 1
            ref[r["reference"]] += 1
        for answer in sorted(set(everything) | set(ref)):
            theirs_n, ref_n = mine[answer], ref[answer]
            rows.append({
                "Stage": stage,
                "Answer": answer,
                "They chose it (all their answers)": everything[answer],
                "They chose it (patches with a reference)": theirs_n,
                "Share of those answers": _pct(
                    theirs_n / len(refs) if refs else None),
                "Reference says it": ref_n,
                "Share of the reference": _pct(
                    ref_n / len(refs) if refs else None),
                "Over / under": (
                    "—" if not refs else
                    f"{(theirs_n - ref_n) / len(refs) * 100:+.1f} points"),
            })
    return pd.DataFrame(rows)


def _confusion_sheet(scored: list[dict]) -> "pd.DataFrame":  # noqa: F821
    """Their answer against the reference answer, pair by pair.

    Which mistakes, not how many: "said substrate when it was red algae, 14
    times" is something a training note can be written about.
    """
    import pandas as pd

    pairs: dict[tuple[str, str, str], int] = defaultdict(int)
    for r in scored:
        if r["verdict"] == UNSCORED or not r["reference"]:
            continue
        pairs[(r["stage"], r["reference"], r["my_answer"])] += 1

    rows = []
    for (stage, reference, answer), count in pairs.items():
        total = sum(c for (s, ref, _a), c in pairs.items()
                    if s == stage and ref == reference)
        rows.append({
            "Stage": stage,
            "Reference answer": reference,
            "They said": answer,
            "Times": count,
            "Share of that reference answer": _pct(count / total if total else None),
            "Match": "yes" if answer == reference else "no",
        })
    frame = pd.DataFrame(rows)
    if frame.empty:
        return frame
    return frame.sort_values(["Stage", "Match", "Times"],
                             ascending=[True, True, False])


# --------------------------------------------------------------------------
#  Entry point
# --------------------------------------------------------------------------


SHEET_COLORS = {
    "Summary": "1A5276",
    "Every classification": "2E86C1",
    "Disagreements": "C0392B",
    "Answer pattern": "1E8449",
    "Where they differ": "7D3C98",
    "How they compare": "5D6D7E",
}


def default_xlsx_name(user_name: str) -> str:
    safe = "".join(c if c.isalnum() or c in "-_" else "_"
                   for c in str(user_name).strip()) or "volunteer"
    return f"volunteer_review_{safe}_{datetime.now():%Y%m%d_%H%M%S}.xlsx"


def review(export_csv: str | Path, user_name: str,
           output_dir: str | Path,
           dry_run: bool = True,
           progress: Callable[[float, str], None] | None = None,
           cancel: threading.Event | None = None,
           max_detail_rows: int = MAX_DETAIL_ROWS) -> ReviewResult:
    """Score one volunteer against everyone else, and write the workbook."""
    export_csv = Path(export_csv)
    user_name = str(user_name).strip()
    result = ReviewResult(export_csv=export_csv, user_name=user_name,
                          dry_run=dry_run)
    if not export_csv.is_file():
        raise FileNotFoundError(f"Export CSV not found: {export_csv}")
    if not user_name:
        raise ValueError("Give the Zooniverse user name to review.")

    csv.field_size_limit(_FIELD_LIMIT)
    analyser = _load_analyser()

    if progress:
        progress(0.05, f"Finding {user_name}'s classifications…")
    subjects, rows = _subjects_for_user(export_csv, user_name, cancel, progress)
    if cancel is not None and cancel.is_set():
        result.cancelled = True
        return result
    if not rows:
        result.errors.append(
            f"No classifications by '{user_name}' in {export_csv.name}. The "
            "name has to match the Zooniverse user name exactly — use "
            "'List the volunteers in this export' to see the spelling.")
        return result

    result.rows = rows
    result.subjects = len(subjects)

    if progress:
        progress(0.35, f"Collecting every vote on those {len(subjects):,} "
                       "subjects…")
    records = _votes_on(export_csv, subjects, user_name, analyser, cancel,
                        progress)
    if cancel is not None and cancel.is_set():
        result.cancelled = True
        return result
    result.lines.append(
        f"{len(records):,} vote(s) in total on those subjects, by "
        f"{len({_norm(r['user_name']) for r in records}):,} volunteer(s)")

    if progress:
        progress(0.6, "Scoring against the other volunteers…")
    scored = _score(records, user_name, analyser)
    if not scored:
        result.errors.append(
            f"'{user_name}' has classifications in this export, but none in "
            "the Yes/No or Multiple-choice workflows this project scores. "
            "There is nothing to check them against.")
        return result

    result.scored = sum(1 for r in scored if r["verdict"] != UNSCORED)
    result.agreed = sum(1 for r in scored if r["verdict"] == AGREED)
    if result.agreement is not None:
        result.lines.append(
            f"agreed with the reference answer on {result.agreed:,} of "
            f"{result.scored:,} ({_pct(result.agreement)})")
    unscored = len(scored) - result.scored
    if unscored:
        result.lines.append(
            f"{unscored:,} answer(s) had nobody else to compare with")

    if progress:
        progress(0.75, "Scoring everyone else the same way…")
    peers = _peer_rates(records, user_name, analyser)

    detail = _detail_sheet(scored)
    sheets = {
        "Summary": _summary_sheet(scored, records, user_name, peers,
                                  export_csv),
        "Every classification": _or_note(
            detail, "This volunteer has no classifications in the workflows "
                    "this project scores."),
        "Disagreements": _or_note(
            _disagreement_sheet(detail),
            "No disagreements — every answer of theirs that could be checked "
            "matched the reference."),
        "Answer pattern": _or_note(
            _pattern_sheet(scored), "No answers to compare."),
        "Where they differ": _or_note(
            _confusion_sheet(scored),
            "Nothing to pair up: none of their answers had a reference to "
            "check against."),
        "How they compare": _or_note(
            _peer_sheet(peers, user_name),
            "Nobody else has worked on these subjects yet, so there is no "
            "one to compare them with."),
    }
    result.sheet_rows = {name: len(frame) for name, frame in sheets.items()}

    name_for = default_xlsx_name(user_name)
    if dry_run:
        result.lines.append(
            f"A workbook would be written to {Path(output_dir) / name_for}")
        if progress:
            progress(1.0, "Check finished.")
        return result

    out_dir = Path(output_dir)
    out_dir.mkdir(parents=True, exist_ok=True)

    # The full detail always goes out as CSV: the workbook is capped so Excel
    # styling does not take longer than the analysis, and a prolific volunteer
    # runs well past the cap.
    csv_path = out_dir / (name_for[:-5] + "_all_classifications.csv")
    detail.to_csv(csv_path, index=False, encoding="utf-8-sig")
    result.output_csv = csv_path

    if len(detail) > max_detail_rows:
        sheets["Every classification"] = detail.head(max_detail_rows)  # noqa: E501
        result.warnings.append(
            f"The workbook shows the first {max_detail_rows:,} of "
            f"{len(detail):,} classifications. All of them are in "
            f"{csv_path.name}, beside it.")

    if progress:
        progress(0.9, "Writing the workbook…")
    target = out_dir / name_for
    analyser.write_report(sheets, target, header_colors=SHEET_COLORS)
    result.output_xlsx = target
    log.info(f"Volunteer review written: {target}")
    if progress:
        progress(1.0, "Review written.")
    return result
