"""How the volunteers are doing on the training subjects.

A training subject is one whose answer we already know. Zooniverse salts them
into the queue, and when somebody answers one it tells them then and there
whether they got it right. That makes them the only place in the project where
a volunteer's answer can be marked against a known key rather than against
other volunteers -- which is what ``volunteers.py`` has to do, and why it goes
to such lengths to leave a person out of the consensus they are scored against.
Here there is no such problem. The answer was decided before anybody saw it.

Three things are worth knowing from them, and the workbook is built around
them:

* **Is a volunteer reliable?** Their score on subjects with a known answer,
  which needs no reference to the crowd at all.
* **Is a training subject sound?** A patch that most people get wrong is more
  likely to be labelled wrong itself than to have defeated three hundred
  people. Those are listed so they can be looked at.
* **Are volunteers learning?** Accuracy by how many training subjects somebody
  has already seen. That is what a training set is for, and nothing else in
  the project measures it.

Training subjects are found by their own metadata, not by subject set. Every
one carries ``#training_subject`` and a ``#feedback_N_answer`` key, which is in
the export; subject set membership is not in the export at all. The metadata is
also the better test: it keeps working when a training subject is linked to a
second set, and it finds one that was never in the set you thought it was in.
A set can still be named, and is then listed from Zooniverse and compared --
that is the only part of this that touches the network.

**The answer key is read, not assumed.** ``#feedback_N_answer`` holds an index
into the task's answers ("0"), not the answer's text ("Yes"), and nothing in
the export maps one to the other. So the mapping is learned from the
classifications themselves: Zooniverse writes its own verdict into the
classification metadata, and every answer it marked a success tells us what
the text at that index is. On this project that recovers ``T0 rule 1 answer 0
= "Yes"`` from 8,802 classifications, and the 3,173 that record no verdict --
they came through a client that did not write one -- are then scored against
it. Where both exist they agree on every row. Where no verdict was ever
recorded for a task, nothing is assumed and the answers are left unscored,
because a guess at the key would silently mark every volunteer wrong.
"""

from __future__ import annotations

import csv
import json
import threading
from collections import Counter, defaultdict
from collections.abc import Callable
from dataclasses import dataclass, field
from datetime import datetime
from pathlib import Path

from .logging_setup import get_logger
from .report import _load_analyser, analyser_path, available  # noqa: F401

log = get_logger("training")

#: Same limit the report and the volunteer review stream with.
_FIELD_LIMIT = 10_000_000

#: The marker Zooniverse writes on a training subject. Hidden from volunteers
#: by the leading '#', present in the export.
TRAINING_FLAG = "#training_subject"

#: Prefix of every per-rule key: #feedback_1_id, #feedback_1_answer, ...
FEEDBACK_PREFIX = "#feedback_"

CORRECT = "Correct"
WRONG = "Wrong"
UNSCORED = "Not scored"

#: Where a verdict came from. Zooniverse's own is preferred wherever it was
#: recorded; the other is this module applying the key it learned.
BY_ZOONIVERSE = "Zooniverse"
BY_KEY = "Answer key"

#: Below this many attempts a volunteer's percentage is noise -- one subject
#: wrong out of two is 50%, and means nothing. They are still listed, with
#: their rate withheld rather than quoted.
MIN_ATTEMPTS = 5

#: A training subject this many people got wrong, this often, is the thing to
#: suspect. 10 keeps a subject two people fluffed off the list.
SUSPECT_WRONG = 0.5
SUSPECT_MIN = 10

#: Buckets for the learning curve: a volunteer's 1st training subject, their
#: 2nd, and so on. Upper bound of each bucket, inclusive.
CURVE_BUCKETS = ((1, "1st"), (2, "2nd"), (3, "3rd"), (5, "4th-5th"),
                 (10, "6th-10th"), (25, "11th-25th"), (10**9, "26th or later"))

#: Detail rows written into the workbook; the full table goes out as CSV.
MAX_DETAIL_ROWS = 20_000


# --------------------------------------------------------------------------
#  Result
# --------------------------------------------------------------------------


@dataclass
class TrainingResult:
    export_csv: Path | None = None
    output_xlsx: Path | None = None
    output_csv: Path | None = None
    #: Training classifications found.
    rows: int = 0
    subjects: int = 0
    volunteers: int = 0
    scored: int = 0
    correct: int = 0
    #: Verdicts Zooniverse itself recorded, and ones derived from the key.
    from_zooniverse: int = 0
    from_key: int = 0
    #: (workflow, task, rule, index) -> answer text, as learned.
    answer_key: dict = field(default_factory=dict)
    suspect_subjects: int = 0
    dry_run: bool = False
    cancelled: bool = False
    sheet_rows: dict[str, int] = field(default_factory=dict)
    lines: list[str] = field(default_factory=list)
    warnings: list[str] = field(default_factory=list)
    errors: list[str] = field(default_factory=list)
    queues: object | None = None

    @property
    def ok(self) -> bool:
        return not self.errors and not self.cancelled

    @property
    def accuracy(self) -> float | None:
        return (self.correct / self.scored) if self.scored else None

    def summary(self) -> str:
        if self.dry_run:
            head = (f"Checked only - {self.rows:,} training classification(s) "
                    f"on {self.subjects:,} training subject(s) by "
                    f"{self.volunteers:,} volunteer(s). No workbook was "
                    "written.")
        else:
            head = (f"{self.rows:,} training classification(s) on "
                    f"{self.subjects:,} training subject(s) by "
                    f"{self.volunteers:,} volunteer(s)")
        out = [head]
        out += self.lines
        for name, count in self.sheet_rows.items():
            out.append(f"  {name:<26} {count:>6,} rows")
        return "\n".join(out)


# --------------------------------------------------------------------------
#  Reading one row
# --------------------------------------------------------------------------


def _hidden(meta: dict) -> dict:
    """The '#'-prefixed metadata of one subject."""
    return {k: v for k, v in meta.items() if str(k).startswith("#")}


def is_training(meta: dict) -> bool:
    """Is this subject a training subject?

    Either marker will do. ``#training_subject`` is the documented flag, but
    it is optional -- the help pages describe it as something Caesar uses for
    retirement -- so a feedback rule on its own still means a known answer.
    """
    if str(meta.get(TRAINING_FLAG, "")).strip().lower() == "true":
        return True
    return any(str(k).startswith(FEEDBACK_PREFIX) and str(k).endswith("_answer")
               for k in meta)


def subject_rules(meta: dict) -> list[tuple[str, str]]:
    """(rule id, answer index) for every feedback rule on a subject.

    Rules are numbered by the N in ``#feedback_N_answer``; the fields of one
    rule share their N. The id is what the recorded verdict refers to, and is
    not always the same number as N.
    """
    out: list[tuple[str, str]] = []
    for key, value in meta.items():
        key = str(key)
        if not (key.startswith(FEEDBACK_PREFIX) and key.endswith("_answer")):
            continue
        n = key[len(FEEDBACK_PREFIX):-len("_answer")]
        rule_id = str(meta.get(f"{FEEDBACK_PREFIX}{n}_id", n)).strip()
        out.append((rule_id, str(value).strip()))
    return out


def recorded_verdicts(metadata: str) -> dict[str, list[dict]]:
    """task -> the feedback rules Zooniverse recorded, if it recorded any.

    Not every client writes this. On this project a little over a quarter of
    training classifications carry no ``feedback`` object at all, and they are
    not a time slice or a workflow version -- they are whichever client left
    ``source`` and ``classifier_version`` unset too.
    """
    try:
        md = json.loads(metadata) if metadata else {}
    except (ValueError, TypeError):
        return {}
    fb = md.get("feedback") or {}
    if not isinstance(fb, dict):
        return {}
    out: dict[str, list[dict]] = {}
    for task, rules in fb.items():
        if isinstance(rules, dict):
            rules = [rules]
        if isinstance(rules, list):
            keep = [r for r in rules if isinstance(r, dict)]
            if keep:
                out[str(task)] = keep
    return out


def _value_text(value) -> str:
    """One annotation value as a single string."""
    if value is None:
        return ""
    if isinstance(value, list):
        return "; ".join(_value_text(v) for v in value if v is not None)
    if isinstance(value, dict):
        for key in ("label", "value", "choice", "tool_label"):
            if key in value:
                return _value_text(value[key])
        return json.dumps(value, sort_keys=True)
    return str(value).strip()


def clean_answer(text: str) -> str:
    """The answer as a person would read it.

    Multiple-choice answers arrive with the field-guide thumbnail inlined as
    markdown -- ``![sugar.PNG](https://.../4e1c.png)Kelp`` -- which is the same
    answer as ``Kelp`` and has to be reported as such. The image is stripped
    for display only; matching against the key uses the raw text, so two
    answers that differ solely in their picture cannot be conflated.
    """
    out = str(text or "")
    while "![" in out and "](" in out:
        start = out.index("![")
        close = out.find(")", out.index("](", start))
        if close < 0:
            break
        out = out[:start] + out[close + 1:]
    return " ".join(out.split())


def _annotations(annotations: str) -> list[tuple[str, str, str]]:
    """(task, task label, answer text) for one classification."""
    try:
        parsed = json.loads(annotations) if annotations else []
    except (ValueError, TypeError):
        return []
    out = []
    for item in parsed if isinstance(parsed, list) else []:
        if not isinstance(item, dict):
            continue
        out.append((str(item.get("task") or ""),
                    str(item.get("task_label") or ""),
                    _value_text(item.get("value"))))
    return out


# --------------------------------------------------------------------------
#  Pass one: find the training classifications
# --------------------------------------------------------------------------


def scan(export_csv: str | Path,
         cancel: threading.Event | None = None,
         progress: Callable[[float, str], None] | None = None,
         ) -> list[dict]:
    """Every classification of a training subject, from one pass.

    One pass, unlike the volunteer review's two: a training subject carries
    its own answer, so nothing here needs a second look at what other people
    said about the same patch.
    """
    csv.field_size_limit(_FIELD_LIMIT)
    path = Path(export_csv)
    records: list[dict] = []
    with path.open(newline="", encoding="utf-8") as fh:
        for i, row in enumerate(csv.DictReader(fh)):
            if cancel is not None and (i % 5000 == 0):
                if cancel.is_set():
                    break
                if progress and i:
                    progress(0.3, f"Read {i:,} rows, found "
                                  f"{len(records):,} training answer(s)…")
            # Cheap test first. Parsing subject_data costs more than reading
            # the row, and on the project export fewer than one row in three
            # hundred is a training subject -- so the substring check decides
            # almost every row and the parser only sees the ones that matter.
            # It cannot produce a false negative: both markers are '#'-keys,
            # and a key is spelt the same in the JSON as it is here.
            raw = row.get("subject_data") or ""
            if TRAINING_FLAG not in raw and FEEDBACK_PREFIX not in raw:
                continue
            try:
                data = json.loads(raw)
            except (ValueError, TypeError):
                continue
            for sid, meta in (data or {}).items():
                if not isinstance(meta, dict):
                    continue
                hidden = _hidden(meta)
                if not is_training(hidden):
                    continue
                records.append({
                    "classification_id": row.get("classification_id"),
                    "subject_ids": str(sid),
                    "user_name": str(row.get("user_name") or "").strip(),
                    "logged_in": bool(str(row.get("user_id") or "").strip()),
                    "workflow_id": str(row.get("workflow_id") or "").strip(),
                    "workflow_name": str(row.get("workflow_name") or "").strip(),
                    "created_at": str(row.get("created_at") or ""),
                    "filename": str(meta.get("filename") or ""),
                    "transect_id": str(meta.get("transect_id") or ""),
                    "rules": subject_rules(hidden),
                    "verdicts": recorded_verdicts(row.get("metadata") or ""),
                    "answers": _annotations(row.get("annotations") or ""),
                })
    log.info(f"{path.name}: {len(records):,} training classification(s)")
    return records


# --------------------------------------------------------------------------
#  The answer key, learned from the recorded verdicts
# --------------------------------------------------------------------------


def learn_key(records: list[dict]) -> tuple[dict, list[str]]:
    """What text sits at each answer index, and anything contradictory.

    Zooniverse records, per classification, which rule it applied and whether
    the volunteer succeeded. A success says the answer they gave is the text
    at that rule's index; that is the whole of the key, and it is read off the
    data rather than assumed. A failure says the opposite, and is kept only to
    catch the case where one text is recorded both ways -- which would mean
    the key moved under us, and is reported rather than resolved.
    """
    hits: dict[tuple, Counter] = defaultdict(Counter)
    misses: dict[tuple, Counter] = defaultdict(Counter)
    for rec in records:
        by_task = {task: text for task, _label, text in rec["answers"]}
        for task, rules in rec["verdicts"].items():
            text = by_task.get(task)
            if text is None:
                continue
            for rule in rules:
                if "success" not in rule:
                    continue
                key = (rec["workflow_id"], task,
                       str(rule.get("id", "")).strip(),
                       str(rule.get("answer", "")).strip())
                (hits if rule["success"] else misses)[key][text] += 1

    key: dict[tuple, str] = {}
    notes: list[str] = []
    for spot, texts in hits.items():
        best, n = texts.most_common(1)[0]
        key[spot] = best
        others = [t for t in texts if t != best]
        if others:
            notes.append(
                f"Workflow {spot[0]} task {spot[1]} rule {spot[2]} answer "
                f"{spot[3]}: Zooniverse marked more than one answer correct "
                f"({len(texts)} of them). '{clean_answer(best)}' is used, on "
                f"{n:,} of {sum(texts.values()):,} classification(s).")
        both = [t for t in texts if misses.get(spot, {}).get(t)]
        if both:
            notes.append(
                f"Workflow {spot[0]} task {spot[1]} rule {spot[2]} answer "
                f"{spot[3]}: '{clean_answer(both[0])}' was recorded both "
                "right and wrong. The answer key may have been changed part "
                "way through; answers either side of the change cannot both "
                "be judged by one key.")
    return key, notes


def describe_key(key: dict) -> list[str]:
    """The key in words, for the workbook and the run log."""
    out = []
    for (wf, task, rule, index), text in sorted(key.items()):
        out.append(f"Workflow {wf}, task {task}, rule {rule}: the correct "
                   f"answer is index {index} = \"{clean_answer(text)}\"")
    return out


# --------------------------------------------------------------------------
#  Scoring
# --------------------------------------------------------------------------


def score(records: list[dict], key: dict) -> list[dict]:
    """One scored row per training classification.

    A verdict Zooniverse recorded is used as it stands -- it is what the
    volunteer was actually shown, so it is the truth about their experience
    even in the unlikely case the key has since moved. Otherwise the learned
    key is applied to the answer. If neither is available the row is left
    unscored and says why, rather than being counted as a failure.
    """
    out: list[dict] = []
    for rec in records:
        by_task = {task: text for task, _label, text in rec["answers"]}
        label_of = {task: label for task, label, _text in rec["answers"]}
        verdict, source, task_used, expected = UNSCORED, "", "", ""

        # Zooniverse's own verdict, where the client recorded one.
        for task, rules in rec["verdicts"].items():
            flags = [bool(r["success"]) for r in rules if "success" in r]
            if not flags or task not in by_task:
                continue
            verdict = CORRECT if all(flags) else WRONG
            source, task_used = BY_ZOONIVERSE, task
            for rule in rules:
                spot = (rec["workflow_id"], task, str(rule.get("id", "")).strip(),
                        str(rule.get("answer", "")).strip())
                expected = key.get(spot, "")
            break

        # Otherwise, the key -- matched on the raw answer text.
        if verdict == UNSCORED:
            for task, text in by_task.items():
                for rule_id, index in rec["rules"]:
                    spot = (rec["workflow_id"], task, rule_id, index)
                    if spot not in key:
                        continue
                    expected = key[spot]
                    verdict = CORRECT if text == expected else WRONG
                    source, task_used = BY_KEY, task
                    break
                if verdict != UNSCORED:
                    break

        given = by_task.get(task_used, "")
        if not task_used and by_task:
            given = next(iter(by_task.values()))
        out.append({
            "Subject ID": rec["subject_ids"],
            "Filename": rec["filename"],
            "Transect ID": rec["transect_id"],
            "Volunteer": rec["user_name"],
            "Signed in": "yes" if rec["logged_in"] else "no",
            "When": rec["created_at"][:19],
            "Workflow ID": rec["workflow_id"],
            "Workflow": rec["workflow_name"],
            "Task": task_used or (rec["answers"][0][0] if rec["answers"] else ""),
            "Question": clean_answer(label_of.get(task_used, "")),
            "Their Answer": clean_answer(given),
            "Correct Answer": clean_answer(expected),
            "Verdict": verdict,
            "Verdict From": source or "no answer key for this task",
            "classification_id": rec["classification_id"],
        })
    out.sort(key=lambda r: (r["Volunteer"].lower(), r["When"]))
    return out


def _rate(correct: int, total: int) -> float | None:
    return (correct / total) if total else None


def _pct(value: float | None) -> str:
    return "-" if value is None else f"{value:.0%}"


# --------------------------------------------------------------------------
#  Sheets
# --------------------------------------------------------------------------


def _volunteer_sheet(scored: list[dict]) -> "pd.DataFrame":  # noqa: F821
    """One row per volunteer: how they did, and whether it means anything."""
    import pandas as pd

    agg: dict[str, dict] = defaultdict(
        lambda: {"n": 0, "right": 0, "scored": 0, "first": "", "last": "",
                 "subjects": set(), "signed": "no"})
    for row in scored:
        a = agg[row["Volunteer"]]
        a["n"] += 1
        a["subjects"].add(row["Subject ID"])
        if row["Verdict"] != UNSCORED:
            a["scored"] += 1
            a["right"] += int(row["Verdict"] == CORRECT)
        when = row["When"]
        a["first"] = min(a["first"] or when, when)
        a["last"] = max(a["last"], when)
        if row["Signed in"] == "yes":
            a["signed"] = "yes"

    rows = []
    for name, a in agg.items():
        rate = _rate(a["right"], a["scored"])
        enough = a["scored"] >= MIN_ATTEMPTS
        rows.append({
            "Volunteer": name,
            "Signed in": a["signed"],
            "Training Subjects Seen": len(a["subjects"]),
            "Answers": a["n"],
            "Scored": a["scored"],
            "Correct": a["right"],
            "Wrong": a["scored"] - a["right"],
            "Accuracy (0-1)": round(rate, 3) if enough and rate is not None
                              else float("nan"),
            "Enough To Judge": "yes" if enough
                               else f"no - fewer than {MIN_ATTEMPTS} scored",
            "First Seen": a["first"],
            "Last Seen": a["last"],
        })
    frame = pd.DataFrame(rows)
    if frame.empty:
        return frame
    # Judgeable volunteers first, weakest of them at the top: the point of the
    # sheet is to find who needs help, not to rank the leaders.
    return frame.sort_values(
        ["Enough To Judge", "Accuracy (0-1)", "Scored"],
        ascending=[True, True, False], na_position="last").reset_index(drop=True)


def _subject_sheet(scored: list[dict]) -> "pd.DataFrame":  # noqa: F821
    """One row per training subject, hardest first.

    Hardest is also most suspect. A training subject exists because somebody
    was sure of its label; if two thirds of the people who meet it disagree,
    the cheaper explanation is that the label is wrong.
    """
    import pandas as pd

    agg: dict[str, dict] = defaultdict(
        lambda: {"n": 0, "right": 0, "scored": 0, "answers": Counter(),
                 "filename": "", "transect": "", "expected": ""})
    for row in scored:
        a = agg[row["Subject ID"]]
        a["n"] += 1
        a["filename"] = a["filename"] or row["Filename"]
        a["transect"] = a["transect"] or row["Transect ID"]
        a["expected"] = a["expected"] or row["Correct Answer"]
        if row["Verdict"] != UNSCORED:
            a["scored"] += 1
            a["right"] += int(row["Verdict"] == CORRECT)
            # Scored answers only. A training subject salted into the
            # multiple-choice workflow collects answers from a different
            # question, and "Red algae" read beside "the correct answer is
            # Yes" says nothing about whether anybody got it right.
            a["answers"][row["Their Answer"]] += 1

    rows = []
    for sid, a in agg.items():
        wrong = a["scored"] - a["right"]
        share = _rate(wrong, a["scored"])
        common, _n = (a["answers"].most_common(1) or [("", 0)])[0]
        suspect = (a["scored"] >= SUSPECT_MIN and share is not None
                   and share > SUSPECT_WRONG)
        rows.append({
            "Subject ID": sid,
            "Filename": a["filename"],
            "Transect ID": a["transect"],
            "Correct Answer": a["expected"],
            "Answers": a["n"],
            "Scored": a["scored"],
            "Got It Wrong": wrong,
            "Share Wrong (0-1)": round(share, 3) if share is not None
                                 else float("nan"),
            "Most Common Answer": common,
            "Worth Checking": ("yes - most people answer it the other way"
                               if suspect else ""),
        })
    frame = pd.DataFrame(rows)
    if frame.empty:
        return frame
    # Suspect subjects first, and only then by how badly they went. Sorting on
    # the share alone floats every subject one person got wrong once to the
    # top of the sheet, above the ones eighteen people disagreed with -- which
    # buries the only rows the sheet exists to surface.
    return frame.sort_values(["Worth Checking", "Share Wrong (0-1)", "Scored"],
                             ascending=[False, False, False],
                             na_position="last").reset_index(drop=True)


def _curve_sheet(scored: list[dict]) -> "pd.DataFrame":  # noqa: F821
    """Accuracy by how many training subjects a volunteer had already seen.

    The one measure that says whether the training set is teaching anybody
    anything. Read it with the headcount beside it: the later buckets hold
    only the people who stayed, who were likely the better ones to begin with,
    so a rising line is partly selection and not all learning.
    """
    import pandas as pd

    seen: Counter = Counter()
    buckets: dict[str, dict] = defaultdict(
        lambda: {"n": 0, "right": 0, "who": set()})
    for row in sorted(scored, key=lambda r: (r["Volunteer"].lower(), r["When"])):
        if row["Verdict"] == UNSCORED:
            continue
        seen[row["Volunteer"]] += 1
        nth = seen[row["Volunteer"]]
        for upper, label in CURVE_BUCKETS:
            if nth <= upper:
                b = buckets[label]
                b["n"] += 1
                b["right"] += int(row["Verdict"] == CORRECT)
                b["who"].add(row["Volunteer"])
                break

    rows = []
    for _upper, label in CURVE_BUCKETS:
        if label not in buckets:
            continue
        b = buckets[label]
        rows.append({
            "Training Subject": label,
            "Volunteers": len(b["who"]),
            "Answers": b["n"],
            "Correct": b["right"],
            "Accuracy (0-1)": round(b["right"] / b["n"], 3) if b["n"] else
                              float("nan"),
        })
    return pd.DataFrame(rows)


def _summary_sheet(result: TrainingResult, scored: list[dict],
                   key_notes: list[str],
                   export_csv: Path) -> "pd.DataFrame":  # noqa: F821
    """The whole thing in plain words, metric and value."""
    import pandas as pd

    rows: list[tuple[str, str]] = []
    for note in result.warnings:
        rows.append(("⚠  Check this", note))
    for note in key_notes:
        rows.append(("⚠  Answer key", note))

    rows.append(("Export read", export_csv.name))
    rows.append(("Training subjects found", f"{result.subjects:,}"))
    rows.append(("Answers on them", f"{result.rows:,}"))
    rows.append(("Volunteers who met one", f"{result.volunteers:,}"))

    if result.scored:
        rows.append(("Answers that could be scored",
                     f"{result.scored:,} of {result.rows:,}"))
        rows.append(("Correct",
                     f"{result.correct:,} of {result.scored:,} "
                     f"({_pct(result.accuracy)})"))
    else:
        rows.append(("Correct", "nothing could be scored - see the answer "
                                "key rows below"))

    rows.append(("How the verdict was reached",
                 f"{result.from_zooniverse:,} recorded by Zooniverse itself; "
                 f"{result.from_key:,} worked out from the answer key it "
                 "recorded on the others"))
    for line in describe_key(result.answer_key):
        rows.append(("The answer key", line))
    rows.append(("Where the key comes from",
                 "#feedback_N_answer holds an index, not the answer's words. "
                 "The words are read back from the classifications Zooniverse "
                 "marked correct, so nothing here assumes which answer is the "
                 "right one."))

    unscored = result.rows - result.scored
    if unscored:
        tasks = Counter(r["Workflow"] + " " + r["Task"] for r in scored
                        if r["Verdict"] == UNSCORED)
        worst = ", ".join(f"{t} ({n:,})" for t, n in tasks.most_common(4))
        rows.append(("Not scored",
                     f"{unscored:,} answer(s): {worst}. Zooniverse recorded "
                     "no verdict for these and no key could be learned for "
                     "the task, so they are left alone rather than guessed "
                     "at."))

    judged = [r for r in scored if r["Verdict"] != UNSCORED]
    if judged:
        people = Counter(r["Volunteer"] for r in judged)
        few = sum(1 for n in people.values() if n < MIN_ATTEMPTS)
        rows.append(("Volunteers with enough to judge",
                     f"{len(people) - few:,} of the {len(people):,} who have "
                     f"any scored answer have at least {MIN_ATTEMPTS} of "
                     f"them. The other {few:,} are listed with their rate "
                     "left blank: one wrong out of two is 50% and means "
                     "nothing."))
    anon = sum(1 for r in scored if r["Signed in"] == "no")
    if anon:
        rows.append(("Signed-out answers",
                     f"{anon:,} of {result.rows:,} answer(s) were given while "
                     "signed out. They are counted, but each "
                     "not-logged-in-<hash> is a browser session rather than a "
                     "person, so those rows in 'Each volunteer' are not "
                     "somebody you can find again or follow up with."))
    if judged:
        rows.append(("Reading 'Are they learning'",
                     "Accuracy by how many training subjects somebody had "
                     "already seen. The headcount falls sharply along the "
                     "row, because only the volunteers who kept going reach "
                     "the later buckets, and they were likely the better ones "
                     "to begin with. Part of any rise is that selection and "
                     "not teaching."))
    if result.suspect_subjects:
        rows.append(("⚠  Training subjects to check",
                     f"{result.suspect_subjects:,} training subject(s) are "
                     f"answered the other way by more than "
                     f"{SUSPECT_WRONG:.0%} of at least {SUSPECT_MIN} people. "
                     "A patch that most volunteers call wrong is more likely "
                     "to be labelled wrong than to have defeated all of them. "
                     "They are at the top of 'Each training subject'."))
    rows.append(("What this cannot tell you",
                 "Only subjects carrying feedback metadata are here. A "
                 "volunteer's score says how they do on patches somebody was "
                 "sure enough of to use for training, which are not a random "
                 "sample of the project's patches."))
    if result.queues is not None:
        for _metric, value in getattr(result.queues, "rows", lambda: [])():
            rows.append(("Training subject set", value))

    return pd.DataFrame(rows, columns=["Metric", "Value"])


def _wrong_sheet(detail: "pd.DataFrame") -> "pd.DataFrame":  # noqa: F821
    """Just the wrong answers."""
    if detail.empty or "Verdict" not in detail:
        return detail
    return detail[detail["Verdict"] == WRONG].reset_index(drop=True)


def _or_note(frame: "pd.DataFrame", note: str) -> "pd.DataFrame":  # noqa: F821
    import pandas as pd

    if frame is not None and len(frame):
        return frame
    return pd.DataFrame({"Note": [note]})


# --------------------------------------------------------------------------
#  Entry point
# --------------------------------------------------------------------------


SHEET_COLORS = {
    "Summary": "1A5276",
    "Each volunteer": "2E86C1",
    "Each training subject": "C0392B",
    "Are they learning": "1E8449",
    "Every answer": "5D6D7E",
    "Wrong answers": "7D3C98",
}


def default_xlsx_name() -> str:
    return f"training_review_{datetime.now():%Y%m%d_%H%M%S}.xlsx"


def review(export_csv: str | Path, output_dir: str | Path,
           dry_run: bool = True,
           subject_set_ids: str = "",
           connect: Callable[[], str] | None = None,
           lister: Callable[[str], set[str]] | None = None,
           progress: Callable[[float, str], None] | None = None,
           cancel: threading.Event | None = None,
           max_detail_rows: int = MAX_DETAIL_ROWS) -> TrainingResult:
    """Score every answer given on a training subject, and write the workbook.

    ``connect`` and ``lister`` are the same seams ``queues.check`` uses, for
    the optional subject-set cross-check: the real ones sign in and page
    through a set, the tests pass fakes.
    """
    export_csv = Path(export_csv)
    result = TrainingResult(export_csv=export_csv, dry_run=dry_run)
    if not export_csv.is_file():
        raise FileNotFoundError(f"Export CSV not found: {export_csv}")

    if progress:
        progress(0.05, "Looking for training subjects…")
    records = scan(export_csv, cancel, progress)
    if cancel is not None and cancel.is_set():
        result.cancelled = True
        return result
    if not records:
        result.errors.append(
            f"No training subjects in {export_csv.name}. A training subject "
            "carries #training_subject and #feedback_N_answer in its "
            "metadata, and none of the subjects in this export do. Per-set "
            "exports of the transect sets will not have any: salt them into "
            "a workflow and the training subjects arrive with the project "
            "export, or with the export of the set they are in.")
        return result

    result.rows = len(records)
    result.subjects = len({r["subject_ids"] for r in records})
    result.volunteers = len({r["user_name"].lower() for r in records})

    if progress:
        progress(0.55, "Reading the answer key off the recorded verdicts…")
    key, key_notes = learn_key(records)
    result.answer_key = key
    if not key:
        result.warnings.append(
            "Zooniverse recorded no verdict on any of these classifications, "
            "so there is nothing to read the answer key from. "
            "#feedback_N_answer gives an index and the export never says "
            "which answer the index means, so no answer can be marked. "
            "Everything below is a count, not a score.")
    for line in describe_key(key):
        log.info(line)

    if progress:
        progress(0.7, "Scoring…")
    scored = score(records, key)
    result.scored = sum(1 for r in scored if r["Verdict"] != UNSCORED)
    result.correct = sum(1 for r in scored if r["Verdict"] == CORRECT)
    result.from_zooniverse = sum(1 for r in scored
                                 if r["Verdict From"] == BY_ZOONIVERSE)
    result.from_key = sum(1 for r in scored if r["Verdict From"] == BY_KEY)
    if result.accuracy is not None:
        result.lines.append(
            f"{result.correct:,} of {result.scored:,} scored answer(s) "
            f"correct ({_pct(result.accuracy)})")
    if result.scored < result.rows:
        result.lines.append(
            f"{result.rows - result.scored:,} answer(s) had no verdict and no "
            "key to judge them by")

    # Workflows a training subject was never meant for. The answer key belongs
    # to one question; a subject salted into a second workflow carries it along
    # and it means nothing there.
    scorable = {(spot[0], spot[1]) for spot in key}
    stray = Counter(
        f"{r['workflow_id']} {r['workflow_name']}" for r in records
        if r["workflow_id"] not in {w for w, _t in scorable})
    for name, n in stray.most_common():
        result.warnings.append(
            f"{n:,} training answer(s) are in workflow {name}, where no "
            "answer key could be read. A training subject shown in a workflow "
            "its feedback rule was not written for cannot be marked, and the "
            "volunteer was not told whether they were right either.")

    if progress:
        progress(0.8, "Building the sheets…")
    import pandas as pd  # noqa: F401  (imported by the sheet builders)

    detail = pd.DataFrame(scored)
    subjects = _subject_sheet(scored)
    if len(subjects) and "Worth Checking" in subjects:
        result.suspect_subjects = int((subjects["Worth Checking"] != "").sum())

    if subject_set_ids and str(subject_set_ids).strip():
        result.queues = _check_set(subject_set_ids, records, result,
                                   connect, lister, progress, cancel)
        if cancel is not None and cancel.is_set():
            result.cancelled = True
            return result

    sheets = {
        "Summary": _summary_sheet(result, scored, key_notes, export_csv),
        "Each volunteer": _or_note(
            _volunteer_sheet(scored), "Nobody has answered a training "
                                      "subject in this export."),
        "Each training subject": _or_note(
            subjects, "No training subjects to list."),
        "Are they learning": _or_note(
            _curve_sheet(scored),
            "Nothing could be scored, so there is no curve to draw."),
        "Every answer": _or_note(detail, "No answers to list."),
        "Wrong answers": _or_note(
            _wrong_sheet(detail),
            "No wrong answers - every scored answer matched the key."),
    }
    result.sheet_rows = {name: len(frame) for name, frame in sheets.items()}

    name_for = default_xlsx_name()
    if dry_run:
        result.lines.append(
            f"A workbook would be written to {Path(output_dir) / name_for}")
        if progress:
            progress(1.0, "Check finished.")
        return result

    out_dir = Path(output_dir)
    out_dir.mkdir(parents=True, exist_ok=True)

    csv_path = out_dir / (name_for[:-5] + "_all_answers.csv")
    detail.to_csv(csv_path, index=False, encoding="utf-8-sig")
    result.output_csv = csv_path
    if len(detail) > max_detail_rows:
        sheets["Every answer"] = detail.head(max_detail_rows)
        result.warnings.append(
            f"The workbook shows the first {max_detail_rows:,} of "
            f"{len(detail):,} answers. All of them are in {csv_path.name}, "
            "beside it.")

    if progress:
        progress(0.92, "Writing the workbook…")
    analyser = _load_analyser()
    target = out_dir / name_for
    analyser.write_report(sheets, target, header_colors=SHEET_COLORS)
    result.output_xlsx = target
    log.info(f"Training review written: {target}")
    if progress:
        progress(1.0, "Review written.")
    return result


def _check_set(subject_set_ids, records: list[dict], result: TrainingResult,
               connect, lister, progress, cancel):
    """Compare the training subjects found against a set listed on Zooniverse.

    Answers the one question the export cannot: is every training subject in
    the set actually being shown? A subject nobody has met leaves no rows, so
    from the file alone it is indistinguishable from one that is not in the
    set at all.
    """
    from . import queues

    from . import zooniverse

    seen = {r["subject_ids"] for r in records}
    found = []
    # Same default the report's queue check uses: sign in unless a test has
    # handed us a fake listing instead.
    if connect is None and lister is None:
        connect = zooniverse.connect
    if connect is not None:
        connect()
    for set_id in queues.parse_ids(subject_set_ids):
        if cancel is not None and cancel.is_set():
            return None
        entry = queues.SetQueue(set_id=str(set_id))
        try:
            if lister is not None:
                members = lister(str(set_id))
            else:
                entry.name = queues._name(str(set_id))
                members = queues._members(str(set_id), progress, cancel, 0.85)
        except Exception as exc:          # noqa: BLE001 - reported, not raised
            entry.error = str(exc)[:200]
            result.warnings.append(f"Subject set {set_id}: {exc}")
        else:
            entry.members = len(members)
            entry.waiting = len(members & seen)
            entry.unclassified = len(members - seen)
            who = f"'{entry.name}' ({set_id})" if entry.name else str(set_id)
            if entry.unclassified:
                result.warnings.append(
                    f"Subject set {who}: {entry.members:,} subject(s), "
                    f"{entry.waiting:,} of them answered at least once in "
                    f"this export, {entry.unclassified:,} never shown to "
                    "anybody.")
            else:
                result.lines.append(
                    f"Subject set {who}: all {entry.members:,} of its "
                    "subjects have been answered at least once.")
            extra = len(seen - members)
            if extra:
                result.lines.append(
                    f"{extra:,} training subject(s) in this export are not in "
                    f"set {set_id} — training subjects are found by their "
                    "metadata, so one linked to another set still appears.")
        found.append(entry)
    out = queues.QueueResult()
    out.sets = found
    return out
