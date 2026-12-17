"""The training-subject review.

The rule worth guarding here is that nothing guesses the answer key. The
subject metadata gives the correct answer as an index, the export never says
which answer the index means, and the whole of the key is recovered from the
verdicts Zooniverse recorded on other classifications. Get that wrong in the
accommodating direction and every volunteer is marked wrong at once; get it
wrong in the other and the tool quietly scores nobody.
"""

from __future__ import annotations

import csv
import json
from pathlib import Path

import pytest

from kelpquest import training

YESNO = "32022"
QUESTION = "Does the label represent the category under the red dot?"


# --------------------------------------------------------------------------
#  Building an export to read
# --------------------------------------------------------------------------


def _subject(sid: str, answer: str = "0", training_flag: bool = True,
             rule_id: str = "1") -> dict:
    meta = {
        "filename": f"patch_{sid}.jpg",
        "subject_id": sid,
        "transect_id": "training_set",
        f"#feedback_{rule_id}_id": rule_id,
        f"#feedback_{rule_id}_answer": answer,
        "#feedback_1_successMessage": "You got it!",
    }
    if training_flag:
        meta["#training_subject"] = "true"
    return {sid: meta}


def _row(cid: str, user: str, sid: str, value: str, *,
         success: bool | None = None, workflow: str = YESNO,
         task: str = "T0", when: str = "2026-09-01 10:00:00 UTC",
         rule_id: str = "1", answer: str = "0",
         logged_in: bool = True) -> dict:
    """One classification. ``success=None`` means the client recorded no
    verdict, which is what a little over a quarter of the real ones do."""
    meta: dict = {"source": "api"}
    if success is None:
        meta = {}
    else:
        meta["feedback"] = {task: [{"id": rule_id, "answer": answer,
                                    "success": success,
                                    "strategy": "singleAnswerQuestion"}]}
    return {
        "classification_id": cid,
        "user_name": user,
        "user_id": "123" if logged_in else "",
        "workflow_id": workflow,
        "workflow_name": "Yes/No - Part 2",
        "created_at": when,
        "metadata": json.dumps(meta),
        "annotations": json.dumps([{"task": task, "task_label": QUESTION,
                                    "value": value}]),
        "subject_data": json.dumps(_subject(sid, answer=answer,
                                            rule_id=rule_id)),
        "subject_ids": sid,
    }


def _write(tmp_path: Path, rows: list[dict], name: str = "export.csv") -> Path:
    path = tmp_path / name
    cols = ["classification_id", "user_name", "user_id", "workflow_id",
            "workflow_name", "created_at", "metadata", "annotations",
            "subject_data", "subject_ids"]
    with path.open("w", newline="", encoding="utf-8") as fh:
        writer = csv.DictWriter(fh, fieldnames=cols)
        writer.writeheader()
        for row in rows:
            writer.writerow(row)
    return path


# --------------------------------------------------------------------------
#  Finding training subjects
# --------------------------------------------------------------------------


def test_a_training_subject_is_found_by_its_metadata_not_its_set():
    """Set membership is not in the export at all; the marker is."""
    assert training.is_training(
        {"#training_subject": "true", "#feedback_1_answer": "0"})
    assert not training.is_training({"filename": "x.jpg"})


def test_a_feedback_rule_alone_marks_a_training_subject():
    """#training_subject is documented as optional -- Caesar uses it for
    retirement. A subject carrying an answer key is a training subject
    whether or not the flag was set."""
    assert training.is_training({"#feedback_1_answer": "0"})


def test_the_flag_has_to_say_true():
    assert not training.is_training({"#training_subject": "false"})


def test_rules_are_read_off_whatever_number_they_were_given():
    """The N in #feedback_N_answer groups one rule's fields; the id inside it
    is what the recorded verdict refers to, and need not be the same number."""
    rules = training.subject_rules({
        "#feedback_2_answer": "1", "#feedback_2_id": "7",
        "#feedback_9_answer": "0", "#feedback_9_id": "9",
    })
    assert sorted(rules) == [("7", "1"), ("9", "0")]


def test_a_rule_with_no_id_falls_back_to_its_number():
    assert training.subject_rules({"#feedback_3_answer": "0"}) == [("3", "0")]


def test_ordinary_subjects_are_not_scanned_in(tmp_path):
    rows = [_row("1", "ana", "s1", "Yes", success=True)]
    plain = {
        "classification_id": "2", "user_name": "bo", "user_id": "9",
        "workflow_id": YESNO, "workflow_name": "Yes/No - Part 2",
        "created_at": "2026-09-01 10:00:00 UTC", "metadata": "{}",
        "annotations": json.dumps([{"task": "T0", "task_label": QUESTION,
                                    "value": "Yes"}]),
        "subject_data": json.dumps({"s2": {"filename": "ordinary.jpg"}}),
        "subject_ids": "s2",
    }
    found = training.scan(_write(tmp_path, rows + [plain]))
    assert [r["subject_ids"] for r in found] == ["s1"]


# --------------------------------------------------------------------------
#  The answer key
# --------------------------------------------------------------------------


def test_the_key_is_read_off_the_recorded_verdicts(tmp_path):
    """#feedback_1_answer is "0". Only the verdicts say that 0 means "Yes"."""
    rows = [_row("1", "ana", "s1", "Yes", success=True),
            _row("2", "bo", "s1", "No / Not sure", success=False)]
    key, notes = training.learn_key(training.scan(_write(tmp_path, rows)))
    assert key == {(YESNO, "T0", "1", "0"): "Yes"}
    assert notes == []


def test_nothing_is_scored_when_no_verdict_was_ever_recorded(tmp_path):
    """The key cannot be invented. Marking these would mark everyone wrong."""
    rows = [_row("1", "ana", "s1", "Yes"),
            _row("2", "bo", "s1", "No / Not sure")]
    result = training.review(_write(tmp_path, rows), tmp_path, dry_run=True)
    assert result.scored == 0
    assert result.rows == 2
    assert any("no verdict on any" in w for w in result.warnings)


def test_a_key_recorded_both_ways_is_reported_not_resolved(tmp_path):
    """If the same answer was marked right for some people and wrong for
    others, the key moved part way through and no single key is honest."""
    rows = [_row("1", "ana", "s1", "Yes", success=True),
            _row("2", "bo", "s2", "Yes", success=False)]
    _key, notes = training.learn_key(training.scan(_write(tmp_path, rows)))
    assert any("both right and wrong" in n for n in notes)


def test_the_key_is_per_workflow_and_task(tmp_path):
    """A training subject salted into a second workflow carries its answer
    index along, where it means a different answer or none."""
    rows = [_row("1", "ana", "s1", "Yes", success=True),
            _row("2", "bo", "s1", "Red algae", success=True,
                 workflow="32023", task="T0")]
    key, _notes = training.learn_key(training.scan(_write(tmp_path, rows)))
    assert key[(YESNO, "T0", "1", "0")] == "Yes"
    assert key[("32023", "T0", "1", "0")] == "Red algae"


# --------------------------------------------------------------------------
#  Scoring
# --------------------------------------------------------------------------


def test_zooniverses_own_verdict_is_used_where_it_recorded_one(tmp_path):
    rows = [_row("1", "ana", "s1", "Yes", success=True),
            _row("2", "bo", "s1", "No / Not sure", success=False)]
    result = training.review(_write(tmp_path, rows), tmp_path, dry_run=True)
    assert (result.scored, result.correct) == (2, 1)
    assert result.from_zooniverse == 2
    assert result.from_key == 0


def test_an_answer_with_no_recorded_verdict_is_scored_from_the_key(tmp_path):
    """The real export has 3,173 of these. They carry the answer, just not
    the verdict, so the key recovered from the others settles them."""
    rows = [_row("1", "ana", "s1", "Yes", success=True),
            _row("2", "bo", "s2", "Yes"),
            _row("3", "cat", "s3", "No / Not sure")]
    result = training.review(_write(tmp_path, rows), tmp_path, dry_run=True)
    assert (result.scored, result.correct) == (3, 2)
    assert (result.from_zooniverse, result.from_key) == (1, 2)


def test_the_derived_verdict_matches_the_recorded_one(tmp_path):
    """The two have to agree, or the key was read wrong. On the real export
    they agree on all 8,824 rows that carry both."""
    rows = [_row("1", "ana", "s1", "Yes", success=True),
            _row("2", "bo", "s2", "No / Not sure", success=False)]
    records = training.scan(_write(tmp_path, rows))
    key, _notes = training.learn_key(records)
    for rec in records:
        recorded = training.score([rec], key)[0]
        bare = dict(rec)
        bare["verdicts"] = {}
        derived = training.score([bare], key)[0]
        assert derived["Verdict"] == recorded["Verdict"]
        assert derived["Verdict From"] == training.BY_KEY
        assert recorded["Verdict From"] == training.BY_ZOONIVERSE


def test_an_answer_in_a_workflow_with_no_key_is_left_alone(tmp_path):
    """Unscored, and said out loud -- not counted as a failure."""
    rows = [_row("1", "ana", "s1", "Yes", success=True),
            _row("2", "bo", "s1", "Red algae", workflow="32023")]
    result = training.review(_write(tmp_path, rows), tmp_path, dry_run=True)
    assert result.rows == 2
    assert result.scored == 1
    assert any("32023" in w for w in result.warnings)


def test_the_correct_answer_travels_with_every_row(tmp_path):
    """So a verdict can always be read back to what it was judged against."""
    rows = [_row("1", "ana", "s1", "Yes", success=True),
            _row("2", "bo", "s2", "No / Not sure")]
    records = training.scan(_write(tmp_path, rows))
    key, _notes = training.learn_key(records)
    for row in training.score(records, key):
        assert row["Correct Answer"] == "Yes"


# --------------------------------------------------------------------------
#  The sheets
# --------------------------------------------------------------------------


def test_a_rate_is_withheld_below_a_handful_of_answers(tmp_path):
    """One wrong out of two is 50% and means nothing. The volunteer is still
    listed; only the number is withheld."""
    rows = [_row(str(i), "ana", f"s{i}", "Yes", success=True)
            for i in range(10)]
    rows.append(_row("90", "solo", "s90", "No / Not sure", success=False))
    scored = training.score(*_scored(tmp_path, rows))
    frame = training._volunteer_sheet(scored)
    solo = frame[frame["Volunteer"] == "solo"].iloc[0]
    assert solo["Scored"] == 1
    assert solo["Accuracy (0-1)"] != solo["Accuracy (0-1)"]   # NaN
    assert "fewer than" in solo["Enough To Judge"]
    ana = frame[frame["Volunteer"] == "ana"].iloc[0]
    assert ana["Accuracy (0-1)"] == 1.0


def test_the_accuracy_column_stays_numeric(tmp_path):
    """Blank has to be NaN, not a word: the column is sorted and filtered."""
    rows = [_row("1", "solo", "s1", "Yes", success=True)]
    frame = training._volunteer_sheet(training.score(*_scored(tmp_path, rows)))
    assert str(frame["Accuracy (0-1)"].dtype) == "float64"


def test_a_subject_most_people_get_wrong_is_flagged(tmp_path):
    """The likelier explanation is that the training label is wrong."""
    rows = [_row(f"w{i}", f"v{i}", "bad", "No / Not sure", success=False)
            for i in range(12)]
    rows += [_row(f"r{i}", f"v{i}", "good", "Yes", success=True)
             for i in range(12)]
    frame = training._subject_sheet(training.score(*_scored(tmp_path, rows)))
    bad = frame[frame["Subject ID"] == "bad"].iloc[0]
    good = frame[frame["Subject ID"] == "good"].iloc[0]
    assert bad["Share Wrong (0-1)"] == 1.0
    assert bad["Worth Checking"].startswith("yes")
    assert good["Worth Checking"] == ""
    # And it is the first row: the sheet exists to surface exactly these.
    assert frame.iloc[0]["Subject ID"] == "bad"


def test_one_persons_slip_does_not_outrank_a_subject_twelve_people_failed(
        tmp_path):
    """Sorting on the share alone floats every 1-of-1 to the top and buries
    the rows the sheet is for."""
    rows = [_row(f"w{i}", f"v{i}", "bad", "No / Not sure", success=False)
            for i in range(12)]
    rows.append(_row("one", "zed", "fluke", "No / Not sure", success=False))
    frame = training._subject_sheet(training.score(*_scored(tmp_path, rows)))
    assert frame.iloc[0]["Subject ID"] == "bad"
    fluke = frame[frame["Subject ID"] == "fluke"].iloc[0]
    assert fluke["Share Wrong (0-1)"] == 1.0      # just as wrong, far thinner
    assert fluke["Worth Checking"] == ""


def test_the_most_common_answer_ignores_a_different_question(tmp_path):
    """A training subject shown in the multiple-choice workflow collects
    answers to another question. 'Red algae' beside 'the correct answer is
    Yes' tells nobody anything."""
    rows = [_row("1", "ana", "s1", "Yes", success=True),
            _row("2", "bo", "s1", "Red algae", workflow="32023"),
            _row("3", "cat", "s1", "Red algae", workflow="32023")]
    frame = training._subject_sheet(training.score(*_scored(tmp_path, rows)))
    row = frame[frame["Subject ID"] == "s1"].iloc[0]
    assert row["Most Common Answer"] == "Yes"
    assert row["Answers"] == 3
    assert row["Scored"] == 1


def test_the_curve_counts_by_how_many_someone_has_already_seen(tmp_path):
    """Their 1st training subject against their 10th -- which is what a
    training set is for, and the only thing that measures it."""
    rows = [_row("1", "ana", "s1", "No / Not sure", success=False,
                 when="2026-09-01 10:00:00 UTC"),
            _row("2", "ana", "s2", "Yes", success=True,
                 when="2026-09-02 10:00:00 UTC"),
            _row("3", "bo", "s1", "No / Not sure", success=False,
                 when="2026-09-03 10:00:00 UTC")]
    frame = training._curve_sheet(training.score(*_scored(tmp_path, rows)))
    first = frame[frame["Training Subject"] == "1st"].iloc[0]
    second = frame[frame["Training Subject"] == "2nd"].iloc[0]
    assert (first["Answers"], first["Correct"]) == (2, 0)
    assert (second["Answers"], second["Correct"]) == (1, 1)
    assert first["Volunteers"] == 2


def test_the_curve_orders_a_volunteers_answers_by_date(tmp_path):
    """Their first is the earliest, whatever order the export holds them in."""
    rows = [_row("2", "ana", "s2", "Yes", success=True,
                 when="2026-09-09 10:00:00 UTC"),
            _row("1", "ana", "s1", "No / Not sure", success=False,
                 when="2026-09-01 10:00:00 UTC")]
    frame = training._curve_sheet(training.score(*_scored(tmp_path, rows)))
    first = frame[frame["Training Subject"] == "1st"].iloc[0]
    assert first["Correct"] == 0        # the September 1st answer, not the 9th


def test_markdown_pictures_are_stripped_from_the_answer_shown():
    """Multiple-choice answers arrive with the field-guide thumbnail inlined."""
    assert training.clean_answer(
        "![sugar.PNG](https://panoptes.example/4e1c.png)Kelp") == "Kelp"
    assert training.clean_answer("Yes") == "Yes"


def test_a_picture_difference_alone_cannot_merge_two_answers(tmp_path):
    """Cleaning is for display. Matching uses the raw text, so two answers
    that differ only in their picture are not quietly treated as one."""
    rows = [_row("1", "ana", "s1", "![a.png](u)Kelp", success=True)]
    key, _notes = training.learn_key(training.scan(_write(tmp_path, rows)))
    assert key[(YESNO, "T0", "1", "0")] == "![a.png](u)Kelp"


def test_signed_out_sessions_are_counted_but_marked(tmp_path):
    rows = [_row("1", "not-logged-in-abc", "s1", "Yes", success=True,
                 logged_in=False)]
    frame = training._volunteer_sheet(training.score(*_scored(tmp_path, rows)))
    assert frame.iloc[0]["Signed in"] == "no"


# --------------------------------------------------------------------------
#  Running it
# --------------------------------------------------------------------------


def test_a_check_writes_nothing(tmp_path):
    rows = [_row("1", "ana", "s1", "Yes", success=True)]
    out = tmp_path / "reports"
    result = training.review(_write(tmp_path, rows), out, dry_run=True)
    assert result.output_xlsx is None
    assert not out.exists()
    assert any("would be written" in line for line in result.lines)


def test_an_export_with_no_training_subjects_says_which_exports_have_them(
        tmp_path):
    plain = {
        "classification_id": "2", "user_name": "bo", "user_id": "9",
        "workflow_id": YESNO, "workflow_name": "Yes/No - Part 2",
        "created_at": "2026-09-01 10:00:00 UTC", "metadata": "{}",
        "annotations": json.dumps([{"task": "T0", "task_label": QUESTION,
                                    "value": "Yes"}]),
        "subject_data": json.dumps({"s2": {"filename": "ordinary.jpg"}}),
        "subject_ids": "s2",
    }
    result = training.review(_write(tmp_path, [plain]), tmp_path,
                             dry_run=True)
    assert not result.ok
    assert any("#training_subject" in e for e in result.errors)
    assert any("per-set exports" in e.lower() for e in result.errors)


def test_a_missing_export_is_refused_before_anything_else(tmp_path):
    with pytest.raises(FileNotFoundError):
        training.review(tmp_path / "nope.csv", tmp_path, dry_run=True)


def test_the_counts_are_what_the_rows_say(tmp_path):
    rows = [_row("1", "ana", "s1", "Yes", success=True),
            _row("2", "ana", "s2", "Yes", success=True),
            _row("3", "bo", "s1", "No / Not sure", success=False)]
    result = training.review(_write(tmp_path, rows), tmp_path, dry_run=True)
    assert (result.rows, result.subjects, result.volunteers) == (3, 2, 2)
    assert result.accuracy == pytest.approx(2 / 3)


def test_the_set_check_is_off_unless_a_set_is_named(tmp_path):
    """It is the only part that signs in, so it cannot happen by accident."""
    rows = [_row("1", "ana", "s1", "Yes", success=True)]

    def explode():
        raise AssertionError("signed in without being asked to")

    result = training.review(_write(tmp_path, rows), tmp_path, dry_run=True,
                             connect=explode)
    assert result.queues is None


def test_the_set_check_names_the_subjects_nobody_has_been_shown(tmp_path):
    """The one thing the export cannot know: a subject with no
    classifications leaves no rows, so it cannot be told from one that is
    not in the set at all."""
    rows = [_row("1", "ana", "seen", "Yes", success=True)]
    signed = []
    result = training.review(
        _write(tmp_path, rows), tmp_path, dry_run=True,
        subject_set_ids="138298",
        connect=lambda: signed.append(True),
        lister=lambda _sid: {"seen", "never-shown-1", "never-shown-2"})
    assert signed == [True]
    assert result.queues.sets[0].members == 3
    assert result.queues.sets[0].unclassified == 2
    assert any("never shown to anybody" in w for w in result.warnings)


def test_a_training_subject_outside_the_named_set_is_still_counted(tmp_path):
    """Found by metadata, so one linked to another set is not lost."""
    rows = [_row("1", "ana", "elsewhere", "Yes", success=True)]
    result = training.review(
        _write(tmp_path, rows), tmp_path, dry_run=True,
        subject_set_ids="138298", connect=lambda: None,
        lister=lambda _sid: {"other"})
    assert result.rows == 1
    assert any("not in set 138298" in line for line in result.lines)


def test_a_set_that_cannot_be_listed_is_reported_not_raised(tmp_path):
    rows = [_row("1", "ana", "s1", "Yes", success=True)]

    def boom(_sid):
        raise RuntimeError("no such subject set")

    result = training.review(_write(tmp_path, rows), tmp_path, dry_run=True,
                             subject_set_ids="999", connect=lambda: None,
                             lister=boom)
    assert result.rows == 1
    assert any("no such subject set" in w for w in result.warnings)


def test_the_workbook_is_written_with_every_sheet(tmp_path):
    rows = [_row(str(i), f"v{i % 3}", f"s{i % 4}",
                 "Yes" if i % 5 else "No / Not sure", success=bool(i % 5))
            for i in range(40)]
    out = tmp_path / "reports"
    result = training.review(_write(tmp_path, rows), out, dry_run=False)
    assert result.ok
    assert result.output_xlsx.is_file()
    assert result.output_csv.is_file()
    assert set(result.sheet_rows) == set(training.SHEET_COLORS)
    assert result.sheet_rows["Every answer"] == 40


def test_the_full_table_goes_out_as_csv_even_when_the_sheet_is_capped(
        tmp_path):
    rows = [_row(str(i), f"v{i}", f"s{i}", "Yes", success=True)
            for i in range(30)]
    out = tmp_path / "reports"
    result = training.review(_write(tmp_path, rows), out, dry_run=False,
                             max_detail_rows=10)
    assert result.sheet_rows["Every answer"] == 30
    with result.output_csv.open(encoding="utf-8-sig") as fh:
        assert sum(1 for _ in csv.DictReader(fh)) == 30
    assert any("All of them are in" in w for w in result.warnings)


def test_a_cancel_stops_without_writing(tmp_path):
    import threading

    rows = [_row("1", "ana", "s1", "Yes", success=True)]
    event = threading.Event()
    event.set()
    result = training.review(_write(tmp_path, rows), tmp_path, dry_run=False,
                             cancel=event)
    assert result.cancelled
    assert result.output_xlsx is None


# --------------------------------------------------------------------------
#  Helper
# --------------------------------------------------------------------------


def _scored(tmp_path, rows):
    """(records, key) for the sheet builders, from rows on disk."""
    records = training.scan(_write(tmp_path, rows))
    key, _notes = training.learn_key(records)
    return records, key
