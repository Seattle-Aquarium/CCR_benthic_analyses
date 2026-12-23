"""
Retiring subjects, against a fake Zooniverse.

Nothing here touches the network. ``retire.retire`` takes the sender as an
argument for exactly this reason: the batching, the log, the skip-what-is-done
path and the stop-early path all need testing, and testing them against the
real project would mean retiring real subjects to prove the code works.

The rule that matters most is the one about not retiring twice, because that
is what makes a half-finished run safe to repeat.
"""

from __future__ import annotations

import csv
import sys
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))

from kelpquest import retire  # noqa: E402
from kelpquest.config import AppConfig  # noqa: E402


class FakeZooniverse:
    """Records what would have been posted, and can be told to fail."""

    def __init__(self, fail_on: set[str] | None = None):
        self.calls: list[tuple[str, list[str], str]] = []
        self.fail_on = fail_on or set()

    def __call__(self, workflow_id: str, subject_ids: list[str],
                 reason: str) -> None:
        if workflow_id in self.fail_on:
            raise RuntimeError("panoptes said no")
        self.calls.append((workflow_id, list(subject_ids), reason))

    @property
    def retired(self) -> list[str]:
        return [s for _wf, ids, _r in self.calls for s in ids]


def candidates(n: int, workflow: str = "30787",
               rule: str = retire.SETTLED) -> list[retire.Candidate]:
    return [retire.Candidate(subject_id=str(1000 + i), workflow_id=workflow,
                             rule=rule, detail="test")
            for i in range(n)]


# --------------------------------------------------------------------------
#  The check sends nothing
# --------------------------------------------------------------------------


def test_a_check_posts_nothing_and_writes_no_log(tmp_path):
    fake = FakeZooniverse()
    result = retire.retire(candidates(5), tmp_path, dry_run=True, send=fake)

    assert result.ok
    assert fake.calls == []
    assert not (tmp_path / retire.RETIRE_LOG_NAME).exists()
    assert "would be retired" in result.summary()


def test_the_check_says_which_workflows_it_would_post_to(tmp_path):
    """Posting to the wrong workflow does nothing, silently, so say it first."""
    pairs = candidates(2, "30787") + candidates(2, "30752")
    result = retire.retire(pairs, tmp_path, dry_run=True, send=FakeZooniverse())
    assert any("30787" in line and "30752" in line for line in result.lines)


# --------------------------------------------------------------------------
#  The run
# --------------------------------------------------------------------------


def test_a_run_posts_every_subject_once(tmp_path):
    fake = FakeZooniverse()
    result = retire.retire(candidates(5), tmp_path, dry_run=False, send=fake)

    assert result.retired == 5
    assert result.failed == 0
    assert sorted(fake.retired) == sorted(str(1000 + i) for i in range(5))


def test_subjects_go_in_batches(tmp_path):
    """One call per batch, so progress moves and a cancel can land between."""
    fake = FakeZooniverse()
    retire.retire(candidates(retire.BATCH * 2 + 3), tmp_path, dry_run=False,
                  send=fake)

    assert len(fake.calls) == 3
    assert [len(ids) for _wf, ids, _r in fake.calls] == [
        retire.BATCH, retire.BATCH, 3]


def test_each_workflow_and_reason_is_posted_separately(tmp_path):
    """The API retires within one workflow and stores one reason per call."""
    pairs = (candidates(2, "30787", retire.SETTLED)
             + candidates(2, "30752", retire.SETTLED)
             + candidates(2, "31534", retire.DEAD_END))
    fake = FakeZooniverse()
    retire.retire(pairs, tmp_path, dry_run=False, send=fake)

    by_call = {(wf, reason) for wf, _ids, reason in fake.calls}
    assert by_call == {("30787", "consensus"), ("30752", "consensus"),
                       ("31534", "other")}


def test_the_settled_rule_is_recorded_as_consensus(tmp_path):
    """It shows up in the export's retirement_reason, so it should be true."""
    fake = FakeZooniverse()
    retire.retire(candidates(1, rule=retire.SETTLED), tmp_path,
                  dry_run=False, send=fake)
    assert fake.calls[0][2] == "consensus"


# --------------------------------------------------------------------------
#  The log, and not doing it twice
# --------------------------------------------------------------------------


def test_the_log_records_what_was_retired(tmp_path):
    retire.retire(candidates(3), tmp_path, dry_run=False,
                  send=FakeZooniverse())

    rows = list(csv.DictReader(
        (tmp_path / retire.RETIRE_LOG_NAME).open(encoding="utf-8")))
    assert len(rows) == 3
    assert {r["outcome"] for r in rows} == {"retired"}
    assert {r["workflow_id"] for r in rows} == {"30787"}
    assert all(r["retired_at"] for r in rows)


def test_running_it_again_retires_nothing(tmp_path):
    """The whole reason a half-finished run is safe to repeat."""
    pairs = candidates(4)
    first = FakeZooniverse()
    retire.retire(pairs, tmp_path, dry_run=False, send=first)

    second = FakeZooniverse()
    again = retire.retire(pairs, tmp_path, dry_run=False, send=second)

    assert second.calls == []
    assert again.retired == 0
    assert again.skipped == 4
    assert "Nothing to do." in again.lines


def test_the_same_subject_in_two_workflows_is_two_separate_jobs(tmp_path):
    """Retiring in yes/no says nothing about the multiple-choice workflow."""
    fake = FakeZooniverse()
    retire.retire(candidates(1, "30787"), tmp_path, dry_run=False, send=fake)
    second = FakeZooniverse()
    result = retire.retire(candidates(1, "30752"), tmp_path, dry_run=False,
                           send=second)

    assert result.retired == 1
    assert second.calls and second.calls[0][0] == "30752"


def test_a_failed_batch_is_logged_and_reported_not_raised(tmp_path):
    fake = FakeZooniverse(fail_on={"30752"})
    pairs = candidates(2, "30787") + candidates(2, "30752")
    result = retire.retire(pairs, tmp_path, dry_run=False, send=fake)

    assert result.retired == 2
    assert result.failed == 2
    assert result.errors and "panoptes said no" in result.errors[0]
    assert any("retries them" in w for w in result.warnings)

    rows = list(csv.DictReader(
        (tmp_path / retire.RETIRE_LOG_NAME).open(encoding="utf-8")))
    assert {r["outcome"] for r in rows} == {"retired", "failed"}


def test_a_failure_is_retried_next_time_and_a_success_is_not(tmp_path):
    pairs = candidates(2, "30787") + candidates(2, "30752")
    retire.retire(pairs, tmp_path, dry_run=False,
                  send=FakeZooniverse(fail_on={"30752"}))

    fake = FakeZooniverse()
    result = retire.retire(pairs, tmp_path, dry_run=False, send=fake)
    assert result.retired == 2
    assert result.skipped == 2
    assert {wf for wf, _ids, _r in fake.calls} == {"30752"}


def test_stopping_keeps_what_was_already_retired(tmp_path):
    import threading

    cancel = threading.Event()
    cancel.set()
    fake = FakeZooniverse()
    result = retire.retire(candidates(5), tmp_path, dry_run=False, send=fake,
                           cancel=cancel)

    assert result.cancelled
    assert fake.calls == []
    assert any("stays retired" in line for line in result.lines)


# --------------------------------------------------------------------------
#  Choosing what goes forward
# --------------------------------------------------------------------------


def test_pasted_ids_are_split_on_anything_reasonable():
    assert retire.parse_ids("1, 2\n3  4,5") == ["1", "2", "3", "4", "5"]


def test_pasted_ids_are_deduplicated():
    assert retire.parse_ids("7 7 8") == ["7", "8"]


def test_a_list_of_ids_needs_a_workflow():
    """Retiring in the wrong workflow does nothing at all, silently."""
    with pytest.raises(ValueError, match="workflow ID"):
        retire.from_ids("1 2 3", "")


def test_a_subject_set_needs_a_workflow():
    with pytest.raises(ValueError, match="workflow ID"):
        retire.from_subject_set("12345", "")


def test_collect_merges_the_rules_and_keeps_each_pair_once(tmp_path):
    """A subject named by two rules is retired once, under one reason."""
    cfg = AppConfig()
    cfg.retire.settled = False
    cfg.retire.dead_ends = False
    cfg.retire.workflow_id = "30787"
    cfg.retire.subject_ids = "1000 1001 1000"

    found = retire.collect(cfg)
    assert [c.subject_id for c in found] == ["1000", "1001"]
    assert {c.rule for c in found} == {retire.ID_LIST}


def test_collect_refuses_a_rule_it_has_no_export_for():
    cfg = AppConfig()
    cfg.retire.settled = True
    cfg.retire.export_csv = ""
    with pytest.raises(ValueError, match="classifications export"):
        retire.collect(cfg)


def test_the_question_names_the_count_and_says_it_is_reversible(tmp_path):
    """Nobody should click through this one without a number in front of them."""
    result = retire.RetireResult(candidates=candidates(12))
    result.by_rule = {retire.SETTLED: 12}
    question = result.question()

    assert "12" in question
    assert "Settled" in question
    assert "unretire_subjects" in question


# --------------------------------------------------------------------------
#  Reading the export
# --------------------------------------------------------------------------


def _flat(rows):
    """One flattened export, built by hand -- the columns from_export reads."""
    import pandas as pd
    return pd.DataFrame(rows)


def _stub_analyser(monkeypatch, flat):
    class Analyser:
        @staticmethod
        def load_and_flatten(path, **kwargs):
            return flat

    from kelpquest import report
    monkeypatch.setattr(report, "_load_analyser", lambda: Analyser)


def test_a_pair_is_retired_if_any_of_its_rows_says_so(monkeypatch, tmp_path):
    """One disagreeing row is enough to leave a pair alone.

    Real exports stamp one retirement state onto every row of a pair, so this
    case does not arise today. It is pinned because the tool's safety rests
    on never offering a pair Zooniverse has already retired, and that should
    not depend on a field staying uniform. Subject 1 has one row saying
    retired; only subject 2 is offered.
    """
    flat = _flat([
        {"subject_ids": "1", "workflow_id": "100",
         "consensus_status": "multi_consensus", "is_retired": False},
        {"subject_ids": "1", "workflow_id": "100",
         "consensus_status": "multi_consensus", "is_retired": False},
        {"subject_ids": "1", "workflow_id": "100",
         "consensus_status": "multi_consensus", "is_retired": True},
        {"subject_ids": "2", "workflow_id": "100",
         "consensus_status": "multi_consensus", "is_retired": False},
        {"subject_ids": "2", "workflow_id": "100",
         "consensus_status": "multi_consensus", "is_retired": False},
    ])
    _stub_analyser(monkeypatch, flat)

    found = retire.from_export(tmp_path / "export.csv", [retire.SETTLED])

    assert [c.subject_id for c in found] == ["2"]


def test_a_pair_retired_in_one_workflow_is_still_live_in_the_other(
        monkeypatch, tmp_path):
    """Retirement belongs to the workflow, so the two are judged apart."""
    flat = _flat([
        {"subject_ids": "1", "workflow_id": "100",
         "consensus_status": "confirm_pred", "is_retired": True},
        {"subject_ids": "1", "workflow_id": "200",
         "consensus_status": "confirm_pred", "is_retired": False},
    ])
    _stub_analyser(monkeypatch, flat)

    found = retire.from_export(tmp_path / "export.csv", [retire.SETTLED])

    assert [(c.subject_id, c.workflow_id) for c in found] == [("1", "200")]
