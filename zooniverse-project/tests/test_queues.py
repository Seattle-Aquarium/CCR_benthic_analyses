"""
Asking Zooniverse what is still queued, against a fake project.

The thing being tested is a subtraction, not a network call: of the subjects
the report would send to Toolbox, how many are sitting in a subject set
somebody named. ``check`` takes the sign-in and the set listing as arguments
so that subtraction -- and what happens when one set fails halfway through --
can be tested without a live project.

The number has to carry its scale. "3,214 queued" is a different fact
depending on whether the Toolbox pile is 3,500 or 300,000, so the sentence is
required to name both.
"""

from __future__ import annotations

import sys
import threading
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))

from kelpquest import queues  # noqa: E402

TOOLBOX = "Needs Toolbox Review"
VERIFIED = "Verified on Zooniverse"


def frame(rows):
    import pandas as pd
    return pd.DataFrame(rows)


def export(**outcomes):
    """One row per subject: id -> outcome."""
    return frame([{"subject_ids": sid, "consensus_outcome": outcome}
                  for sid, outcome in outcomes.items()])


class FakeProject:
    """Subject sets, and the option of one of them failing."""

    def __init__(self, sets: dict[str, set[str]], fail_on: set[str] = frozenset()):
        self.sets = sets
        self.fail_on = set(fail_on)
        self.listed: list[str] = []
        self.connected = 0

    def connect(self) -> str:
        self.connected += 1
        return "fake"

    def lister(self, set_id: str) -> set[str]:
        self.listed.append(set_id)
        if set_id in self.fail_on:
            raise RuntimeError("panoptes said no")
        return set(self.sets.get(set_id, set()))


# --------------------------------------------------------------------------
#  The subtraction
# --------------------------------------------------------------------------


def test_toolbox_subjects_sitting_in_a_set_are_counted():
    """The whole point: work the report calls yours is really Zooniverse's."""
    flat = export(a=TOOLBOX, b=TOOLBOX, c=TOOLBOX, d=VERIFIED)
    project = FakeProject({"77": {"a", "b", "d"}})

    result = queues.check(["77"], flat, connect=project.connect,
                          lister=project.lister)

    assert result.toolbox_total == 3
    assert result.waiting == 2            # a and b; d was never Toolbox work
    assert result.sets[0].members == 3


def test_a_set_holding_none_of_the_pile_is_not_a_warning():
    """It is reassurance, and reassurance that shouts stops being read."""
    flat = export(a=TOOLBOX, b=VERIFIED)
    project = FakeProject({"77": {"b"}})

    result = queues.check("77", flat, connect=project.connect,
                          lister=project.lister)

    assert result.waiting == 0
    assert "none of them" in result.sets[0].sentence()


def test_members_with_no_classifications_at_all_are_counted_separately():
    """A set full of subjects nobody has opened is a backlog, and worth
    saying even when none of it is in the Toolbox pile."""
    flat = export(a=TOOLBOX)
    project = FakeProject({"77": {"a", "never_seen_1", "never_seen_2"}})

    result = queues.check("77", flat, connect=project.connect,
                          lister=project.lister)

    assert result.sets[0].unclassified == 2
    assert "no classifications in this export" in result.sets[0].sentence()


def test_the_sentence_names_the_pile_it_is_a_share_of():
    """Without the denominator the count cannot be acted on."""
    flat = export(**{f"s{i}": TOOLBOX for i in range(10)})
    project = FakeProject({"77": {"s0", "s1", "s2"}})

    result = queues.check("77", flat, connect=project.connect,
                          lister=project.lister)
    sentence = result.sets[0].sentence()

    assert "3 of the 10" in sentence


# --------------------------------------------------------------------------
#  When something goes wrong
# --------------------------------------------------------------------------


def test_one_failing_set_does_not_lose_the_others():
    flat = export(a=TOOLBOX, b=TOOLBOX)
    project = FakeProject({"77": {"a"}, "88": {"b"}}, fail_on={"77"})

    result = queues.check("77, 88", flat, connect=project.connect,
                          lister=project.lister)

    assert len(result.errors) == 1
    assert "panoptes said no" in result.errors[0]
    assert result.waiting == 1            # 88 was still asked and still counted
    assert project.listed == ["77", "88"]


def test_no_subject_sets_is_a_sentence_not_a_crash():
    with pytest.raises(ValueError, match="subject set ID"):
        queues.check("", export(a=TOOLBOX))


def test_an_export_without_a_verdict_column_says_so():
    flat = frame([{"subject_ids": "a"}])
    with pytest.raises(ValueError, match="consensus_outcome"):
        queues.check("77", flat)


def test_stopping_leaves_the_sets_already_checked():
    flat = export(a=TOOLBOX, b=TOOLBOX)
    project = FakeProject({"77": {"a"}, "88": {"b"}})
    cancel = threading.Event()
    cancel.set()

    result = queues.check("77, 88", flat, connect=project.connect,
                          lister=project.lister, cancel=cancel)

    assert result.cancelled
    assert project.listed == []


def test_ids_are_split_on_anything_reasonable_and_deduplicated():
    assert queues.parse_ids("77, 88\n99  77") == ["77", "88", "99"]


def test_it_only_signs_in_once_however_many_sets():
    flat = export(a=TOOLBOX)
    project = FakeProject({"77": {"a"}, "88": set(), "99": set()})

    queues.check("77, 88, 99", flat, connect=project.connect,
                 lister=project.lister)

    assert project.connected == 1
