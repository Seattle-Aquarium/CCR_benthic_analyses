"""
The report tool: finding the analysis script, and narrowing to one transect.

The transect filter is the part worth testing properly. The multiple-choice
and expert subject sets are shared by the whole project, so an export of them
carries every transect's subjects -- a report built without the filter
silently summarises twenty transects when somebody asked about one. These
build a two-transect export and check the filter actually narrows it.

The workbook itself is not written here: that is openpyxl's job and it is slow.
What is checked is the row count after filtering, which is what every sheet is
then built from.
"""

from __future__ import annotations

import csv
import json
import sys
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))

from kelpquest import report

MULTI_CROWD = 30752


# --------------------------------------------------------------------------
#  finding the tool
# --------------------------------------------------------------------------


def test_the_analysis_tool_is_found_under_the_name_it_actually_has():
    """It shipped as ``analyze_``; the README and its own docstring say
    ``analyse_``. Looking for one spelling only reported the tool missing
    while it sat in the scripts folder."""
    assert report.available(), (
        f"not found as any of {report.ANALYSER_NAMES} in {report.SCRIPTS_DIR}")
    assert report.analyser_path().is_file()


def test_both_spellings_are_looked_for():
    assert set(report.ANALYSER_NAMES) == {"analyze_classifications.py",
                                          "analyse_classifications.py"}


def test_the_sheet_list_matches_the_tools_builders():
    """A builder named here that the module does not have is skipped with a
    warning, so a typo would cost a whole sheet silently."""
    analyser = report._load_analyser()
    missing = [fn for _name, fn in report.SHEETS
               if not hasattr(analyser, fn)]
    assert not missing, f"no such builder(s): {missing}"


def test_the_transect_sheet_is_included():
    """It is the per-transect completion table -- the sheet somebody opens to
    ask how far along a transect is."""
    assert "Transect Completion" in [name for name, _fn in report.SHEETS]


# --------------------------------------------------------------------------
#  naming the workbook
# --------------------------------------------------------------------------


def test_the_filename_says_what_was_filtered():
    """A whole-project report and one narrowed to a transect are different
    documents; telling them apart by timestamp means opening both."""
    name = report.default_xlsx_name("30752", "", "EBM_W25_T6")
    assert "wf30752" in name
    assert "EBM_W25_T6" in name
    assert name.endswith(".xlsx")


def test_several_transects_still_give_one_usable_filename():
    name = report.default_xlsx_name("", "", "EBM_W25_T6, PKB_S25_T1")
    assert " " not in name
    assert "," not in name


# --------------------------------------------------------------------------
#  the transect filter
# --------------------------------------------------------------------------


HEAD = ["classification_id", "user_name", "user_id", "workflow_id",
        "workflow_name", "workflow_version", "created_at", "subject_ids",
        "metadata", "annotations", "subject_data"]


def _export(path: Path, rows: list[tuple[str, str, int]]) -> Path:
    """rows: (subject id, transect id, how many classifications)."""
    cid = 1
    with path.open("w", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=HEAD)
        w.writeheader()
        for subject_id, transect_id, times in rows:
            for _ in range(times):
                w.writerow({
                    "classification_id": cid,
                    "user_name": f"volunteer{cid}",
                    "user_id": cid,
                    "workflow_id": MULTI_CROWD,
                    "workflow_name": "Multiple Choice",
                    "workflow_version": "1.1",
                    "created_at": "2025-02-01 00:00:00 UTC",
                    "subject_ids": subject_id,
                    "metadata": json.dumps({
                        "started_at": "2025-02-01T00:00:00.000Z",
                        "finished_at": "2025-02-01T00:00:08.000Z",
                        "user_agent": "Mozilla/5.0"}),
                    "annotations": json.dumps([{"task": "T1",
                                                "value": "Silt"}]),
                    "subject_data": json.dumps({subject_id: {
                        "source_image": f"{transect_id}_still",
                        "transect_id": transect_id,
                        "row": 10, "column": 20,
                        "filename": f"{transect_id}_r10_c20.jpg",
                        "retired": None}}),
                })
                cid += 1
    return path


@pytest.fixture
def two_transects(tmp_path: Path) -> Path:
    return _export(tmp_path / "export.csv", [
        ("s1", "EBM_W25_T6", 3),
        ("s2", "EBM_W25_T6", 3),
        ("s3", "PKB_S25_T1", 4),
    ])


def test_without_a_filter_every_transect_is_in_the_report(two_transects, tmp_path):
    result = report.build(two_transects, tmp_path / "out", dry_run=True)
    assert result.ok, result.errors
    assert result.rows == 10
    assert any("2 transect(s)" in line for line in result.lines), result.lines


def test_the_filter_narrows_the_report_to_one_transect(two_transects, tmp_path):
    result = report.build(two_transects, tmp_path / "out",
                          transect_id="EBM_W25_T6", dry_run=True)
    assert result.ok, result.errors
    assert result.rows == 6
    assert any("EBM_W25_T6" in line for line in result.lines)
    assert not any("PKB_S25_T1" in line for line in result.lines)


def test_several_transects_can_be_asked_for_at_once(two_transects, tmp_path):
    result = report.build(two_transects, tmp_path / "out",
                          transect_id="EBM_W25_T6, PKB_S25_T1", dry_run=True)
    assert result.rows == 10


def test_a_filter_that_matches_nothing_is_a_sentence_not_a_dead_thread(
        two_transects, tmp_path):
    """The tool calls sys.exit on an empty filter. Inside a GUI worker that
    would raise SystemExit through the thread and leave the bar spinning."""
    result = report.build(two_transects, tmp_path / "out",
                          transect_id="EBM_T6", dry_run=True)
    assert not result.ok
    assert result.errors
    assert "EBM_T6" in result.errors[0]
    # And it says what a transect id has to look like, since the usual cause
    # is the prefix being left off.
    assert "EBM_W25_T6" in result.errors[0]


def test_untagged_subjects_are_reported_before_anybody_filters(tmp_path):
    """Subjects uploaded before transect_id was stamped have none, so a
    filtered report cannot see them. Said on the unfiltered run, which is the
    only run where the number is knowable."""
    path = _export(tmp_path / "export.csv", [("s1", "EBM_W25_T6", 2)])
    rows = list(csv.DictReader(path.open(newline="", encoding="utf-8")))
    older = dict(rows[0])
    older["classification_id"] = "99"
    older["subject_data"] = json.dumps({"s9": {
        "source_image": "old_still", "row": 1, "column": 2,
        "filename": "old.jpg", "retired": None}})
    with path.open("w", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=HEAD)
        w.writeheader()
        w.writerows([*rows, older])

    result = report.build(path, tmp_path / "out", dry_run=True)
    assert any("no transect_id" in w for w in result.warnings), result.warnings


def test_a_check_writes_no_workbook(two_transects, tmp_path):
    out = tmp_path / "out"
    result = report.build(two_transects, out, dry_run=True)
    assert result.ok
    assert result.output_xlsx is None
    assert not out.exists() or not list(out.glob("*.xlsx"))


def test_a_missing_export_is_raised_before_anything_is_loaded(tmp_path):
    with pytest.raises(FileNotFoundError):
        report.build(tmp_path / "nope.csv", tmp_path / "out")


# --------------------------------------------------------------------------
#  Is the whole pipeline in the file?
# --------------------------------------------------------------------------
#
# The failure these guard against is not a crash. An export built from the
# Yes/No subject set alone produces a workbook full of confident zeros --
# "Verified -- Multi-choice: 0", "Active subjects: 0" -- which read as
# findings about the project rather than as gaps in the file.


def _frame(rows):
    import pandas as pd
    return pd.DataFrame(rows)


def _analyser():
    return report._load_analyser()


def test_a_yes_no_only_export_says_the_multi_choice_set_is_missing():
    a = _analyser()
    flat = _frame([
        {"subject_ids": "1", "workflow_id": 32022,
         "consensus_status": "pending_multi_review"},
        {"subject_ids": "2", "workflow_id": 32022,
         "consensus_status": "pending_multi_review"},
        {"subject_ids": "3", "workflow_id": 32022,
         "consensus_status": "confirm_pred"},
    ])

    warnings = a.export_coverage_warnings(flat)

    assert len(warnings) == 1
    assert "Multiple Choice" in warnings[0]
    assert "2" in warnings[0]          # the count, so the scale is visible


def test_a_complete_export_says_nothing():
    """The warning has to stay rare, or it stops being read."""
    a = _analyser()
    flat = _frame([
        {"subject_ids": "1", "workflow_id": 32022,
         "consensus_status": "pending_multi_review"},
        {"subject_ids": "1", "workflow_id": 32023,
         "consensus_status": "pending_multi_review"},
    ])

    assert a.export_coverage_warnings(flat) == []


def test_nothing_denied_means_nothing_to_warn_about():
    """A transect whose subjects have all passed Yes/No has no business in
    the Multi-choice set yet, so its absence is not a gap."""
    a = _analyser()
    flat = _frame([
        {"subject_ids": "1", "workflow_id": 32022,
         "consensus_status": "confirm_pred"},
        {"subject_ids": "2", "workflow_id": 32022,
         "consensus_status": "needs_more_votes"},
    ])

    assert a.export_coverage_warnings(flat) == []


def test_the_warning_is_above_the_numbers_it_undermines():
    a = _analyser()
    flat = _frame([
        {"subject_ids": "1", "workflow_id": 32022, "workflow_name": "Yes/No",
         "consensus_status": "pending_multi_review",
         "consensus_outcome": "Zooniverse — Needs More Votes",
         "zooniverse_active": False, "zooniverse_retired_everywhere": True,
         "is_anonymous": False, "user_name": "someone",
         "created_at": None},
    ])

    overview = a.build_overview(flat, {})
    first = str(overview.iloc[0]["Metric"])

    assert "Check the export" in first
    assert "Multiple Choice" in str(overview.iloc[0]["Value"])


# --------------------------------------------------------------------------
#  Which workflows, by name
# --------------------------------------------------------------------------
#
# "Retired in every workflow seen" was true and useless: it did not say
# whether a subject was finished or sitting in an expert queue, which is the
# difference between Toolbox work and somebody else's work.


def test_each_workflow_gets_the_name_people_use():
    a = _analyser()
    assert a.stage_label(32022) == "Yes/No public"
    assert a.stage_label(31534) == "Yes/No expert"
    assert a.stage_label(32023) == "Multi-choice public"
    assert a.stage_label(31535) == "Multi-choice expert"


def test_an_unknown_workflow_is_listed_not_dropped():
    """A workflow added tomorrow should still appear, under its own name."""
    a = _analyser()
    assert a.stage_label(99999, "Brand New Workflow") == "Brand New Workflow"
    assert a.stage_label(99999) == "workflow 99999"


def test_retired_and_active_are_listed_separately():
    a = _analyser()
    rows = _frame([
        {"subject_ids": "1", "workflow_id": 32022,
         "workflow_name": "Yes/No - Part 2", "is_retired": True},
        {"subject_ids": "1", "workflow_id": 32023,
         "workflow_name": "Multiple Choice - Part 2", "is_retired": True},
        {"subject_ids": "1", "workflow_id": 31534,
         "workflow_name": "Yes/No - Expert review", "is_retired": False},
    ])

    retired, active = a.stages_named(rows)

    assert retired == "Yes/No public, Multi-choice public"
    assert active == "Yes/No expert"


def test_the_names_read_in_the_order_a_subject_meets_them():
    """Alphabetical would put Multi-choice before Yes/No, which is backwards
    and makes two subjects' rows hard to compare at a glance."""
    a = _analyser()
    rows = _frame([
        {"subject_ids": "1", "workflow_id": 31535,
         "workflow_name": "m-exp", "is_retired": True},
        {"subject_ids": "1", "workflow_id": 32022,
         "workflow_name": "yn", "is_retired": True},
        {"subject_ids": "1", "workflow_id": 32023,
         "workflow_name": "m", "is_retired": True},
        {"subject_ids": "1", "workflow_id": 31534,
         "workflow_name": "yn-exp", "is_retired": True},
    ])

    retired, _active = a.stages_named(rows)

    assert retired == ("Yes/No public, Yes/No expert, "
                       "Multi-choice public, Multi-choice expert")


def test_nothing_retired_says_so_rather_than_leaving_a_blank():
    a = _analyser()
    rows = _frame([{"subject_ids": "1", "workflow_id": 32022,
                    "workflow_name": "Yes/No - Part 2", "is_retired": False}])

    retired, active = a.stages_named(rows)

    assert retired == "\u2014"
    assert active == "Yes/No public"


# --------------------------------------------------------------------------
#  Where was it classified, and what did each stage say?
# --------------------------------------------------------------------------
#
# A final-label decision does not turn on the one verdict -- it turns on
# whether the crowd was split, whether an expert disagreed, and where the
# votes came from. One "Total Classifications" cannot answer that.

SUBJ = dict(filename="p.png", source_image="s.jpg", transect_id="T1",
            model_pred_code="RA", model_pred_name="Red algae",
            consensus_outcome="Needs Toolbox Review", consensus_detail="d",
            zooniverse_retired_everywhere=True, retirement_reason="r",
            classifications_count_at_retire=1, retired_at="2026-11-01")


def vote(subject, workflow, name, answer, retired=True, at="2026-08-01"):
    return {**SUBJ, "subject_ids": subject, "workflow_id": workflow,
            "workflow_name": name, "answer": answer, "is_retired": retired,
            "created_at": at}


def test_each_stage_reports_its_own_votes_agreement_and_answer():
    a = _analyser()
    rows = _frame(
        [vote("1", 32022, "Yes/No - Part 2", "No / Not sure") for _ in range(5)]
        + [vote("1", 32022, "Yes/No - Part 2", "Yes") for _ in range(2)]
        + [vote("1", 32023, "Multi - Part 2", "Red algae - Leafy")
           for _ in range(4)])

    out = a.build_subject_summary(rows).iloc[0]

    assert out["Yes/No public — Votes"] == 7
    assert out["Yes/No public — Agreement (0-1)"] == 0.714
    assert out["Yes/No public — Top Answer"] == "No / Not sure"
    assert out["Multi-choice public — Votes"] == 4
    assert out["Multi-choice public — Agreement (0-1)"] == 1.0
    assert out["Multi-choice public — Top Answer"] == "Red algae - Leafy"


def test_a_stage_never_reached_is_blank_not_zero_and_still_sorts():
    """0% agreement and "never asked" are different claims, and a filter for
    weak agreement must not collect every subject that was never asked."""
    a = _analyser()
    rows = _frame([vote("1", 32022, "Yes/No - Part 2", "Yes")])

    out = a.build_subject_summary(rows)
    column = out["Multi-choice expert — Agreement (0-1)"]

    assert out.iloc[0]["Multi-choice expert — Votes"] == 0
    assert column.isna().all()
    assert column.dtype == "float64", "the column stopped being numeric"


def test_the_path_follows_the_dates_not_a_canonical_order():
    """There is no one order every subject follows -- denied subjects go to
    Multi-choice, stalled ones to expert review, some to both."""
    a = _analyser()
    rows = _frame([
        vote("1", 32022, "Yes/No - Part 2", "No / Not sure", at="2026-08-01"),
        vote("1", 31534, "Yes/No - Expert review", "Yes", at="2026-10-01"),
        vote("1", 32023, "Multi - Part 2", "Red algae - Leafy", at="2026-09-01"),
    ])

    path = a.build_subject_summary(rows).iloc[0]["Path Through The Workflows"]

    assert path.index("Yes/No public") < path.index("Multi-choice public")
    assert path.index("Multi-choice public") < path.index("Yes/No expert")


def test_without_dates_the_path_still_reads_in_pipeline_order():
    a = _analyser()
    rows = _frame([
        vote("1", 32023, "Multi - Part 2", "Substrate - Silt", at=None),
        vote("1", 32022, "Yes/No - Part 2", "Yes", at=None),
    ])

    path = a.build_subject_summary(rows).iloc[0]["Path Through The Workflows"]

    assert path.index("Yes/No public") < path.index("Multi-choice public")


def test_the_path_says_what_each_stage_said_and_whether_it_is_done():
    a = _analyser()
    rows = _frame(
        [vote("1", 32022, "Yes/No - Part 2", "No / Not sure") for _ in range(4)]
        + [vote("1", 32023, "Multi - Part 2", "Red algae - Leafy",
                retired=False) for _ in range(3)])

    path = a.build_subject_summary(rows).iloc[0]["Path Through The Workflows"]

    assert '4 vote(s), 100% "No / Not sure" (retired)' in path
    assert '3 vote(s), 100% "Red algae - Leafy" (active)' in path


def test_an_unknown_workflow_still_appears_in_the_path():
    """A workflow nobody has told the script about should be visible, not
    quietly missing from a subject's history."""
    a = _analyser()
    rows = _frame([
        vote("1", 32022, "Yes/No - Part 2", "Yes", at="2026-08-01"),
        vote("1", 99999, "Pilot Workflow", "Maybe", at="2026-09-01"),
    ])

    path = a.build_subject_summary(rows).iloc[0]["Path Through The Workflows"]

    assert "Pilot Workflow" in path


def test_agreement_ignores_classifications_that_carried_no_answer():
    """A blank annotation is not a vote for anything; counting it would only
    dilute the fraction the threshold is read against."""
    a = _analyser()
    rows = _frame(
        [vote("1", 32022, "Yes/No - Part 2", "Yes") for _ in range(3)]
        + [vote("1", 32022, "Yes/No - Part 2", "")])

    out = a.build_subject_summary(rows).iloc[0]

    assert out["Yes/No public — Votes"] == 3
    assert out["Yes/No public — Agreement (0-1)"] == 1.0
    assert out["Total Classifications"] == 4, "the raw count still counts them"


def test_an_even_split_is_marked_as_a_tie():
    """Two experts voting one each leaves a "top answer" chosen by the
    alphabet. Read against the crowd's answer that looks like an expert
    overruling them, when nothing of the sort happened."""
    a = _analyser()
    rows = _frame([
        vote("1", 31534, "Yes/No - Expert review", "Yes"),
        vote("1", 31534, "Yes/No - Expert review", "No / Not sure"),
    ])

    out = a.build_subject_summary(rows).iloc[0]

    assert out["Yes/No expert — Agreement (0-1)"] == 0.5
    assert "tied" in out["Path Through The Workflows"]


def test_a_clear_winner_is_not_marked_as_a_tie():
    """The marker has to stay rare, or it is noise on every row."""
    a = _analyser()
    rows = _frame(
        [vote("1", 31534, "Yes/No - Expert review", "Yes") for _ in range(2)]
        + [vote("1", 31534, "Yes/No - Expert review", "No / Not sure")])

    out = a.build_subject_summary(rows).iloc[0]

    assert out["Yes/No expert — Top Answer"] == "Yes"
    assert "tied" not in out["Path Through The Workflows"]


def test_a_three_way_tie_counts_as_tied_too():
    """Not just two-way: the question is whether the winner actually won."""
    a = _analyser()
    rows = _frame([
        vote("1", 32023, "Multi - Part 2", "Red algae - Leafy"),
        vote("1", 32023, "Multi - Part 2", "Substrate - Silt"),
        vote("1", 32023, "Multi - Part 2", "Kelp - Sugar"),
    ])

    out = a.build_subject_summary(rows).iloc[0]

    assert out["Multi-choice public — Agreement (0-1)"] == 0.333
    assert "tied" in out["Path Through The Workflows"]


# --------------------------------------------------------------------------
#  leaving a volunteer out
# --------------------------------------------------------------------------
#
# The ordering is the whole feature. Dropping somebody's rows from the
# finished table would hide their answers while every Verified / Needs
# Toolbox Review verdict still rested on the votes they cast -- which is the
# one question anybody asks this for. So the tests below check where the
# exclusion happens, not just that the rows went.


YESNO_CROWD = 32022


def _yesno_export(path: Path, votes: list[tuple[str, str, str]]) -> Path:
    """votes: (subject id, user name, answer) per classification."""
    cid = 1
    with path.open("w", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=HEAD)
        w.writeheader()
        for subject_id, user_name, answer in votes:
            w.writerow({
                "classification_id": cid,
                "user_name": user_name,
                "user_id": cid,
                "workflow_id": YESNO_CROWD,
                "workflow_name": "Yes or No",
                "workflow_version": "2.1",
                "created_at": "2025-02-01 00:00:00 UTC",
                "subject_ids": subject_id,
                "metadata": json.dumps({
                    "started_at": "2025-02-01T00:00:00.000Z",
                    "finished_at": "2025-02-01T00:00:08.000Z",
                    "user_agent": "Mozilla/5.0"}),
                "annotations": json.dumps([{"task": "T0", "value": answer}]),
                "subject_data": json.dumps({subject_id: {
                    "source_image": "EBM_W25_T6_still",
                    "transect_id": "EBM_W25_T6",
                    "row": 10, "column": 20,
                    "filename": f"{subject_id}.jpg",
                    "retired": None}}),
            })
            cid += 1
    return path


@pytest.fixture
def one_vote_short(tmp_path: Path) -> Path:
    """13 yes to 5 no: 72.2%, just under the 75% the crowd needs.

    Taking one 'no' out makes it 13 of 17 -- 76.5%, over the line. This is
    the real shape of the thing: a patch does not need many bad votes to be
    pushed off a verdict, it needs one in the wrong place.
    """
    votes = [("s1", f"yes{i}", "Yes") for i in range(13)]
    votes += [("s1", f"no{i}", "No / Not sure") for i in range(4)]
    votes += [("s1", "clickbot", "No / Not sure")]
    return _yesno_export(tmp_path / "export.csv", votes)


def _flat(export_csv: Path, **kwargs):
    analyser = report._load_analyser()
    return analyser.load_and_flatten(str(export_csv), workflow_id=None,
                                     source_image_filter=None, **kwargs)


# ---- the name list -------------------------------------------------------


def test_a_name_list_splits_on_anything_somebody_would_paste():
    """A column copied out of the User Summary sheet arrives newline
    separated; a name typed by hand arrives comma separated."""
    parse = report._load_analyser().parse_user_list
    assert parse("thienphu, reidtosa") == ["thienphu", "reidtosa"]
    assert parse("thienphu\nreidtosa") == ["thienphu", "reidtosa"]
    assert parse("thienphu; reidtosa") == ["thienphu", "reidtosa"]
    assert parse("") == []
    assert parse(None) == []


def test_the_same_name_twice_is_one_volunteer():
    parse = report._load_analyser().parse_user_list
    assert parse("thienphu, Thienphu") == ["thienphu"]


def test_a_name_is_matched_whatever_the_capitals(one_vote_short, tmp_path):
    result = report.build(one_vote_short, tmp_path / "out",
                          exclude_users="ClickBot", dry_run=True)
    assert result.ok, result.errors
    assert result.rows == 17
    assert not result.excluded["missing"]


def test_a_name_that_matches_nothing_is_reported_not_ignored(
        one_vote_short, tmp_path):
    """A misspelt name otherwise looks exactly like a clean run: the report
    comes out unchanged and nothing says why."""
    result = report.build(one_vote_short, tmp_path / "out",
                          exclude_users="clickbott", dry_run=True)
    assert result.ok, result.errors
    assert result.rows == 18
    assert result.excluded["missing"] == ["clickbott"]
    assert any("clickbott" in w and "no classifications" in w
               for w in result.warnings), result.warnings


# ---- where the exclusion happens -----------------------------------------


def test_the_crowd_verdict_is_recomputed_without_them(one_vote_short):
    """The point of the whole thing. 13 of 18 is under the threshold and the
    patch is unresolved; 13 of 17 is over it and the patch is settled."""
    with_them = _flat(one_vote_short)
    assert with_them.loc[0, "consensus_status"] != "confirm_pred"
    assert not bool(with_them.loc[0, "zooniverse_verified"])

    without = _flat(one_vote_short, exclude_users="clickbot")
    assert without.loc[0, "consensus_status"] == "confirm_pred"
    assert bool(without.loc[0, "zooniverse_verified"])


def test_their_votes_are_gone_from_the_vote_counts_too(one_vote_short):
    """Not just from the row count: an answer breakdown or a per-subject vote
    tally built afterwards must not still see them."""
    without = _flat(one_vote_short, exclude_users="clickbot")
    assert len(without) == 17
    assert "clickbot" not in set(without["user_name"])


def test_what_was_left_out_travels_with_the_table(one_vote_short):
    """pandas drops `attrs` through concat and merge, so this is set on the
    frame handed back -- a sheet builder has no other way to know."""
    without = _flat(one_vote_short, exclude_users="clickbot")
    assert without.attrs["excluded_users"]["names"] == ["clickbot"]
    assert without.attrs["excluded_users"]["rows"] == 1


def test_the_overview_sheet_says_the_votes_are_missing(one_vote_short):
    """Whoever opens the workbook next week did not run it, and its consensus
    columns are the part that differs from the real report."""
    analyser = report._load_analyser()
    flat = _flat(one_vote_short, exclude_users="clickbot")
    overview = analyser.build_overview(flat, {"exclude_users": ["clickbot"]})
    values = " ".join(str(v) for v in overview["Value"])
    metrics = " ".join(str(v) for v in overview["Metric"]).lower()
    assert "clickbot" in values
    assert "dropped before any of this was counted" in values
    assert "left out" in metrics


# ---- how it is reported --------------------------------------------------


def test_the_report_says_whose_votes_are_missing(one_vote_short, tmp_path):
    result = report.build(one_vote_short, tmp_path / "out",
                          exclude_users="clickbot", dry_run=True)
    assert result.ok, result.errors
    assert result.excluded["rows"] == 1
    assert any("clickbot" in line for line in result.lines), result.lines
    assert any("not what Zooniverse" in w for w in result.warnings), (
        result.warnings)


def test_an_ordinary_report_warns_about_nothing_and_says_nothing(
        one_vote_short, tmp_path):
    """The warning has to mean something, so it cannot be on every run."""
    result = report.build(one_vote_short, tmp_path / "out", dry_run=True)
    assert result.ok, result.errors
    assert not result.excluded
    assert not any("left out" in w for w in result.warnings), result.warnings


def test_the_filename_says_who_was_left_out():
    """It looks like an ordinary report and its numbers say something else."""
    name = report.default_xlsx_name(exclude_users=["clickbot"])
    assert "without-clickbot" in name
    many = report.default_xlsx_name(exclude_users=["clickbot", "reidtosa"])
    assert "without-2-volunteers" in many
    assert "without" not in report.default_xlsx_name()


def test_leaving_everybody_out_is_a_sentence_not_a_dead_thread(
        one_vote_short, tmp_path):
    """load_and_flatten calls sys.exit when nothing is left."""
    everyone = ", ".join([f"yes{i}" for i in range(13)]
                         + [f"no{i}" for i in range(4)] + ["clickbot"])
    result = report.build(one_vote_short, tmp_path / "out",
                          exclude_users=everyone, dry_run=True)
    assert not result.ok
    assert result.errors
    assert "Nothing is left" in result.errors[0]
