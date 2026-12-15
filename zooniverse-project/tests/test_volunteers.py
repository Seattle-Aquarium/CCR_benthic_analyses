"""
That one volunteer is scored against the others, and not against themselves.

Built on a tiny hand-written export rather than a real one: the point of each
test is a vote pattern -- four others agreeing, an expert overruling a crowd,
a volunteer who is the only one to have seen a patch -- and those are clearer
written out than hunted for in 50 MB of real classifications.

The workflow ids are the project's real ones, since the module takes its
groupings and thresholds from the analysis script and those are keyed on them.
"""

from __future__ import annotations

import csv
import json
import sys
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))

pytest.importorskip("pandas")

from kelpquest import volunteers  # noqa: E402

YESNO = 30787
YESNO_EXPERT = 31534
MULTI = 30752
MULTI_EXPERT = 31535

COLUMNS = ["classification_id", "user_name", "user_id", "user_ip",
           "workflow_id", "workflow_name", "workflow_version", "created_at",
           "gold_standard", "expert", "metadata", "annotations",
           "subject_data", "subject_ids"]


def _annotation(workflow: int, answer: str, group: str = "") -> str:
    """One classification's annotations cell.

    Multiple choice answers as the real workflow does: the broad group in T0
    and the species in the follow-up task that group routes to.
    """
    if workflow in (MULTI, MULTI_EXPERT):
        tasks = [{"task": "T0", "task_label": "Choose the group", "value": group}]
        if answer and answer != group:
            tasks.append({"task": "T3", "task_label": "If substrate, is it",
                          "value": answer})
        return json.dumps(tasks)
    return json.dumps([{"task": "T0", "task_label": "Does the label…",
                        "value": answer}])


def write_export(path: Path, rows: list[tuple]) -> Path:
    """rows: (user, workflow, subject, answer, group, seconds)."""
    with path.open("w", newline="", encoding="utf-8") as fh:
        writer = csv.DictWriter(fh, fieldnames=COLUMNS)
        writer.writeheader()
        for i, (user, workflow, subject, answer, group, seconds) in enumerate(rows):
            writer.writerow({
                "classification_id": 1000 + i,
                "user_name": user,
                "user_id": 1,
                "user_ip": "",
                "workflow_id": workflow,
                "workflow_name": ("Yes/No" if workflow in (YESNO, YESNO_EXPERT)
                                  else "Multiple Choice"),
                "workflow_version": "1.1",
                "created_at": "2026-06-01 12:00:00 UTC",
                "gold_standard": "",
                "expert": "",
                "metadata": json.dumps({
                    "started_at": "2026-06-01T12:00:00.000Z",
                    "finished_at": f"2026-06-01T12:00:{seconds:02d}.000Z",
                    "user_agent": "Mozilla/5.0", "user_group_ids": []}),
                "annotations": _annotation(workflow, answer, group),
                "subject_data": json.dumps({str(subject): {
                    "retired": None, "filename": f"patch_{subject}.jpg",
                    "source_image": "2024_10_11_13-38-39",
                    "transect_id": "EBM_W25_T6",
                    "model_pred_name": "Kelp - Sugar"}}),
                "subject_ids": subject,
            })
    return path


def review(tmp_path: Path, rows: list[tuple], user: str, **kw):
    export = write_export(tmp_path / "export.csv", rows)
    return volunteers.review(export, user, tmp_path / "out",
                             dry_run=False, **kw)


def detail(result) -> list[dict]:
    import pandas as pd

    return pd.read_csv(result.output_csv).to_dict("records")


# --------------------------------------------------------------------------
#  The reference
# --------------------------------------------------------------------------


def test_a_volunteer_is_not_scored_against_their_own_vote(tmp_path):
    """The whole point of the tool.

    Five votes retire a Yes/No subject, so a volunteer is a fifth of the
    consensus. Here four say No and our volunteer says Yes: counting their own
    vote in would make the majority 4-1 against them either way, but the number
    that matters -- how many of the *others* agreed -- has to be 4 of 4, not
    4 of 5.
    """
    rows = [("target", YESNO, 1, "Yes", "", 5)]
    rows += [(f"other{i}", YESNO, 1, "No / Not sure", "", 5) for i in range(4)]
    result = review(tmp_path, rows, "target")

    row = detail(result)[0]
    assert row["Verdict"] == "Disagreed"
    assert row["Other votes counted"] == 4
    assert row["Agreement among the others"] == "100.0%"
    assert result.agreement == 0.0


def test_agreeing_with_everyone_is_not_automatically_right(tmp_path):
    """A rubber-stamper scores on the others' votes, never on their own."""
    rows = [("target", YESNO, 1, "Yes", "", 5)]
    rows += [(f"other{i}", YESNO, 1, "Yes", "", 5) for i in range(4)]
    result = review(tmp_path, rows, "target")

    row = detail(result)[0]
    assert row["Verdict"] == "Agreed"
    assert row["Other votes counted"] == 4


def test_an_expert_outranks_the_crowd(tmp_path):
    """Where an expert has looked, the crowd is not the measure.

    The volunteer agrees with four other volunteers and disagrees with the
    expert. That is a disagreement: the expert answer is the one the project
    treats as settled.
    """
    rows = [("target", YESNO, 1, "Yes", "", 5)]
    rows += [(f"other{i}", YESNO, 1, "Yes", "", 5) for i in range(4)]
    rows += [("the_expert", YESNO_EXPERT, 1, "No / Not sure", "", 20)]
    result = review(tmp_path, rows, "target")

    row = detail(result)[0]
    assert row["Reference came from"] == "Expert review"
    assert row["Reference answer"] == "No / Not sure"
    assert row["Verdict"] == "Disagreed"


def test_a_patch_nobody_else_saw_is_not_held_against_them(tmp_path):
    """No reference is not the same as a wrong answer."""
    result = review(tmp_path, [("target", YESNO, 1, "Yes", "", 5)], "target")

    row = detail(result)[0]
    assert row["Verdict"] == "Not scored"
    assert row["Other votes counted"] == 0
    assert result.scored == 0
    assert result.agreement is None


def test_a_thin_reference_is_marked_as_thin(tmp_path):
    """Two other votes do not settle a Yes/No patch, and the row says so."""
    rows = [("target", YESNO, 1, "Yes", "", 5),
            ("other1", YESNO, 1, "No / Not sure", "", 5),
            ("other2", YESNO, 1, "No / Not sure", "", 5)]
    result = review(tmp_path, rows, "target")

    row = detail(result)[0]
    assert row["Verdict"] == "Disagreed"
    assert row["How solid the reference is"].startswith("Weak")
    assert "2 of 2" in row["How solid the reference is"]


def test_the_consensus_threshold_marks_a_settled_vote(tmp_path):
    rows = [("target", YESNO, 1, "Yes", "", 5)]
    rows += [(f"other{i}", YESNO, 1, "No / Not sure", "", 5) for i in range(5)]
    result = review(tmp_path, rows, "target")

    row = detail(result)[0]
    assert row["How solid the reference is"].startswith("Strong")


def test_not_sure_counts_as_a_no_the_way_consensus_counts_it(tmp_path):
    """"No / Not sure" is one option, and the project counts it as a No.

    Scoring has to agree, or a volunteer could be marked as disagreeing with a
    consensus their own answer is part of.
    """
    rows = [("target", YESNO, 1, "No", "", 5)]
    rows += [(f"other{i}", YESNO, 1, "No / Not sure", "", 5) for i in range(4)]
    result = review(tmp_path, rows, "target")

    assert detail(result)[0]["Verdict"] == "Agreed"


# --------------------------------------------------------------------------
#  Multiple choice
# --------------------------------------------------------------------------


def test_a_sub_answer_is_read_from_whichever_task_was_answered(tmp_path):
    """The answer comes from whichever task the volunteer actually answered.

    The analysis script used to stop at T3 and drop the T4-T6 branches, and
    inheriting that would have marked a volunteer wrong for having been more
    specific. Both scripts read every task now -- see
    tests/test_multi_label_rule.py, which holds the three copies of this rule
    to the same answer.
    """
    answer, group = volunteers._parse_answer(
        json.dumps([
            {"task": "T0", "value": "Green algae"},
            {"task": "T5", "value": "Ulva"},
        ]), is_multi=True, clean=lambda s: s.strip())
    assert answer == "Green algae - Ulva"
    assert group == "Green algae"


def test_the_same_species_name_under_two_groups_is_two_answers(tmp_path):
    """"Filamentous" is an option under red algae and under brown algae.

    Compared as bare labels they match, and the volunteer is credited with
    agreeing to an answer they did not give.
    """
    rows = [("target", MULTI, 1, "Filamentous", "Brown algae", 9)]
    rows += [(f"other{i}", MULTI, 1, "Filamentous", "Red algae", 9)
             for i in range(4)]
    result = review(tmp_path, rows, "target")

    row = detail(result)[0]
    assert row["They answered"] == "Brown algae - Filamentous"
    assert row["Reference answer"] == "Red algae - Filamentous"
    assert row["Verdict"] == "Disagreed"
    assert row["Group verdict"] == "Different group"


def test_the_right_group_and_the_wrong_species_is_a_near_miss(tmp_path):
    rows = [("target", MULTI, 1, "Cobble", "Substrate", 9)]
    rows += [(f"other{i}", MULTI, 1, "Pebble", "Substrate", 9)
             for i in range(4)]
    result = review(tmp_path, rows, "target")

    row = detail(result)[0]
    assert row["Verdict"] == "Disagreed"
    assert row["Group verdict"] == "Same group"


def test_a_group_with_no_species_question_keeps_the_group_as_the_answer(tmp_path):
    """"Mobile species" and "Not sure" have no follow-up task by design."""
    rows = [("target", MULTI, 1, "Mobile species", "Mobile species", 9)]
    rows += [(f"other{i}", MULTI, 1, "Mobile species", "Mobile species", 9)
             for i in range(4)]
    result = review(tmp_path, rows, "target")

    row = detail(result)[0]
    assert row["They answered"] == "Mobile species"
    assert row["Verdict"] == "Agreed"


def test_the_two_stages_are_scored_separately(tmp_path):
    """A subject's Yes/No votes say nothing about its Multiple-choice answer.

    The same patch goes through both, and mixing the two pools would score
    "Yes" against "Substrate - Cobble".
    """
    rows = [("target", YESNO, 1, "Yes", "", 5),
            ("target", MULTI, 1, "Cobble", "Substrate", 9)]
    rows += [(f"other{i}", YESNO, 1, "Yes", "", 5) for i in range(4)]
    rows += [(f"other{i}", MULTI, 1, "Cobble", "Substrate", 9)
             for i in range(4)]
    result = review(tmp_path, rows, "target")

    rows_out = detail(result)
    assert len(rows_out) == 2
    assert {r["Stage"] for r in rows_out} == {"Yes/No", "Multiple choice"}
    assert all(r["Verdict"] == "Agreed" for r in rows_out)
    assert all(r["Other votes counted"] == 4 for r in rows_out)


# --------------------------------------------------------------------------
#  Finding people, and the output
# --------------------------------------------------------------------------


def test_the_user_name_is_matched_whatever_the_capitals(tmp_path):
    rows = [("ReidTosa", YESNO, 1, "Yes", "", 5),
            ("other", YESNO, 1, "Yes", "", 5)]
    result = review(tmp_path, rows, "reidtosa")
    assert result.rows == 1


def test_a_name_that_is_not_there_says_so_rather_than_failing(tmp_path):
    export = write_export(tmp_path / "export.csv",
                          [("someone", YESNO, 1, "Yes", "", 5)])
    result = volunteers.review(export, "nobody", tmp_path / "out",
                               dry_run=False)
    assert not result.ok
    assert "No classifications by 'nobody'" in result.errors[0]
    assert result.output_xlsx is None


def test_the_volunteer_list_counts_rows_and_subjects(tmp_path):
    export = write_export(tmp_path / "export.csv", [
        ("busy", YESNO, 1, "Yes", "", 5),
        ("busy", YESNO, 2, "Yes", "", 5),
        ("busy", MULTI, 2, "Cobble", "Substrate", 9),
        ("quiet", YESNO, 1, "No", "", 5),
    ])
    found = volunteers.users_in(export)
    assert found[0] == ("busy", 3, 2)
    assert found[1] == ("quiet", 1, 1)


def test_a_check_writes_nothing(tmp_path):
    export = write_export(tmp_path / "export.csv", [
        ("target", YESNO, 1, "Yes", "", 5),
        ("other", YESNO, 1, "Yes", "", 5),
    ])
    out = tmp_path / "out"
    result = volunteers.review(export, "target", out, dry_run=True)
    assert result.ok
    assert result.output_xlsx is None
    assert not out.exists()


def test_the_run_writes_a_workbook_and_the_full_csv(tmp_path):
    rows = [("target", YESNO, 1, "Yes", "", 5)]
    rows += [(f"other{i}", YESNO, 1, "Yes", "", 5) for i in range(4)]
    result = review(tmp_path, rows, "target")

    assert result.ok
    assert result.output_xlsx.is_file()
    assert result.output_csv.is_file()

    import pandas as pd

    sheets = pd.read_excel(result.output_xlsx, sheet_name=None, header=1)
    assert set(sheets) == {"Summary", "Every classification", "Disagreements",
                           "Answer pattern", "Where they differ",
                           "How they compare"}


def test_the_workbook_is_capped_but_the_csv_is_not(tmp_path):
    """A prolific volunteer runs past what Excel is comfortable with."""
    rows = [("target", YESNO, i, "Yes", "", 5) for i in range(30)]
    rows += [("other", YESNO, i, "Yes", "", 5) for i in range(30)]
    export = write_export(tmp_path / "export.csv", rows)
    result = volunteers.review(export, "target", tmp_path / "out",
                               dry_run=False, max_detail_rows=10)

    import pandas as pd

    assert len(pd.read_excel(result.output_xlsx, header=1,
                             sheet_name="Every classification")) == 10
    assert len(pd.read_csv(result.output_csv)) == 30
    assert any("first 10" in w for w in result.warnings)


def test_the_disagreements_sheet_puts_the_expert_ones_first(tmp_path):
    rows = [
        ("target", YESNO, 1, "Yes", "", 5),
        ("target", YESNO, 2, "Yes", "", 5),
        # Subject 2 has an expert verdict against them; subject 1 only a
        # crowd one, so subject 2 has to come first.
        ("the_expert", YESNO_EXPERT, 2, "No / Not sure", "", 20),
    ]
    rows += [(f"other{i}", YESNO, 1, "No / Not sure", "", 5) for i in range(4)]
    result = review(tmp_path, rows, "target")

    import pandas as pd

    sheet = pd.read_excel(result.output_xlsx, sheet_name="Disagreements",
                          header=1)
    assert list(sheet["Reference came from"])[0] == "Expert review"
    assert len(sheet) == 2


def test_everyone_on_the_same_patches_is_scored_the_same_way(tmp_path):
    """The comparison sheet is what makes the headline rate readable.

    Twenty-five subjects because the sheet leaves out anybody with fewer than
    twenty scored answers -- see the test below.
    """
    rows = []
    for subject in range(1, 26):
        rows.append(("good", YESNO, subject, "Yes", "", 5))
        rows.append(("bad", YESNO, subject, "No / Not sure", "", 5))
        rows += [(f"other{i}", YESNO, subject, "Yes", "", 5) for i in range(3)]
    result = review(tmp_path, rows, "bad")

    import pandas as pd

    sheet = pd.read_excel(result.output_xlsx, sheet_name="How they compare",
                          header=1)
    rates = dict(zip(sheet["Volunteer"], sheet["Agreement rate"]))
    assert rates["bad"] == "0.0%"
    assert rates["good"] == "100.0%"
    # And the volunteer being reviewed is pointed at, not left to be found.
    marked = sheet[sheet["Volunteer"] == "bad"].iloc[0]
    assert "reviewed" in str(marked.iloc[-1])


def test_a_volunteer_with_a_handful_of_answers_is_left_out_of_the_ranking(tmp_path):
    """Three answers at 100% is not a better record than three hundred at 85%.

    Somebody who looked at four patches would otherwise sit at the top of the
    comparison, and that table is read as "is this rate actually bad?".
    The person being reviewed always appears, however little they have done,
    because the sheet is about them.
    """
    rows = []
    for subject in range(1, 26):
        rows.append(("reviewed", YESNO, subject, "Yes", "", 5))
        rows.append(("steady", YESNO, subject, "Yes", "", 5))
        rows += [(f"other{i}", YESNO, subject, "Yes", "", 5) for i in range(3)]
    # Saw two of the same patches and went away again.
    rows += [("passerby", YESNO, 1, "Yes", "", 5),
             ("passerby", YESNO, 2, "Yes", "", 5)]
    result = review(tmp_path, rows, "reviewed")

    import pandas as pd

    sheet = pd.read_excel(result.output_xlsx, sheet_name="How they compare",
                          header=1)
    listed = set(sheet["Volunteer"])
    assert "steady" in listed
    assert "reviewed" in listed, "the reviewed volunteer is always shown"
    assert "passerby" not in listed


def test_the_group_rate_is_paired_with_the_species_rate_over_the_same_rows(tmp_path):
    """Group level only means something next to species level.

    A volunteer who works on both stages gets a headline rate dominated by
    Yes/No -- a two-way question anybody scores well on. Putting the group
    figure under that headline made it read as the worse number when it was
    simply a different, harder subset, so the summary carries the species rate
    over exactly the rows the group rate covers.

    Here: ten Yes/No answers all right, and ten multiple-choice answers that
    are all the right group and all the wrong species. Species 0%, group 100%,
    and a headline somewhere above both.
    """
    rows = []
    for subject in range(1, 11):
        rows.append(("target", YESNO, subject, "Yes", "", 5))
        rows += [(f"other{i}", YESNO, subject, "Yes", "", 5) for i in range(4)]
    for subject in range(11, 21):
        rows.append(("target", MULTI, subject, "Cobble", "Substrate", 9))
        rows += [(f"other{i}", MULTI, subject, "Pebble", "Substrate", 9)
                 for i in range(4)]
    result = review(tmp_path, rows, "target")

    import pandas as pd

    sheet = pd.read_excel(result.output_xlsx, sheet_name="Summary", header=1)
    said = dict(zip(sheet["Measure"], sheet["Value"]))
    assert said["Multiple choice: exact species"] == "0.0%"
    assert said["GROUP-LEVEL AGREEMENT"] == "100.0%"
    # The species rate counts the ten multiple-choice answers, not all twenty.
    meaning = dict(zip(sheet["Measure"], sheet["What it means"]))
    assert "10 multiple-choice answers" in meaning["Multiple choice: exact species"]
    # And the headline, over both stages, is higher than either.
    assert said["AGREEMENT RATE"] == "50.0%"
