"""
What is still queued on Zooniverse, as against what the export can see.

An export only contains classifications. A subject sitting in a subject set
that nobody has opened yet has no classifications, so it leaves no rows at
all -- and a workflow with no rows is indistinguishable, from the file alone,
from a workflow the subject was never in. The report therefore reads such a
subject as finished with that stage, and if it never reached a threshold it
lands in "Needs Toolbox Review": work to do by hand, when in fact an expert
is queued to look at it.

That gap cannot be closed with better arithmetic. The only authority on what
is in a subject set is the subject set, so this asks it.

The question it answers is deliberately narrow: *of the subjects this report
would send to Toolbox, how many are sitting in a set you have named?* Not
"which stage is this set part of" -- that would need a map from sets to
workflows which nothing maintains, and which would be wrong the first time
somebody linked a set to a second workflow. Set membership and the report's
own verdict are both known, and their overlap is the number that changes what
anybody does next.

Nothing here writes to Zooniverse. It reads subject sets, and it is the only
part of the report that goes to the network at all, so it is off unless asked
for.
"""

from __future__ import annotations

import threading
from collections.abc import Callable
from dataclasses import dataclass, field

from .logging_setup import get_logger

log = get_logger("queues")

#: Report outcomes that mean "Zooniverse is finished, this is yours now".
#: Taken from analyze_classifications.CONSENSUS_OUTCOME_MAP; a subject with
#: one of these is in the pile the queue check is about.
TOOLBOX_OUTCOME = "Needs Toolbox Review"

#: Progress is reported every this many subjects while listing a set. Large
#: sets run to tens of thousands and the client pages them, so a listing can
#: take minutes; without this the app looks hung.
TICK = 200


@dataclass
class SetQueue:
    """One subject set, as Zooniverse currently has it."""

    set_id: str
    name: str = ""
    members: int = 0
    #: Members that this report would otherwise send to Toolbox.
    waiting: int = 0
    #: Members with no classifications in the export at all.
    unclassified: int = 0
    #: The Toolbox pile this is a share of, for scale. A bare "3,214 are
    #: queued" says nothing about whether that is most of the work or a
    #: rounding error.
    toolbox_of: str = "0"
    error: str = ""

    def sentence(self) -> str:
        if self.error:
            return f"Subject set {self.set_id}: {self.error}"
        who = f"'{self.name}' ({self.set_id})" if self.name else self.set_id
        # The unclassified count is said either way: on its own it means a
        # backlog nobody has started, which is worth knowing even when none
        # of it is in the Toolbox pile.
        tail = ""
        if self.unclassified:
            tail = (f" {self.unclassified:,} of its member(s) have no "
                    "classifications in this export at all.")
        if not self.waiting:
            return (f"{who}: {self.members:,} subject(s), none of them in "
                    f"Needs Toolbox Review.{tail}")
        return (f"{self.waiting:,} of the {self.toolbox_of} subject(s) this "
                f"report sends to Toolbox are in {who}, which holds "
                f"{self.members:,} subject(s). They are queued for review on "
                f"Zooniverse, so doing them by hand repeats that work.{tail}")


@dataclass
class QueueResult:
    sets: list[SetQueue] = field(default_factory=list)
    #: Subjects in the Toolbox pile, before any of this.
    toolbox_total: int = 0
    cancelled: bool = False
    errors: list[str] = field(default_factory=list)

    @property
    def waiting(self) -> int:
        """Toolbox subjects found in at least one named set."""
        return sum(s.waiting for s in self.sets)

    def lines(self) -> list[str]:
        return [s.sentence() for s in self.sets]

    def rows(self) -> list[tuple[str, str]]:
        """Metric/Value pairs, for the top of the Overview sheet."""
        out: list[tuple[str, str]] = []
        for s in self.sets:
            out.append(("\u26a0  Queued, not yet reviewed", s.sentence()))
        return out


def parse_ids(text: str) -> list[str]:
    """Ids from free text, so they can be pasted from anywhere."""
    out: list[str] = []
    seen: set[str] = set()
    for chunk in str(text or "").replace(",", " ").split():
        chunk = chunk.strip()
        if chunk and chunk not in seen:
            seen.add(chunk)
            out.append(chunk)
    return out


def _members(set_id: str, progress: Callable[[float, str], None] | None,
             cancel: threading.Event | None, base: float) -> set[str]:
    """Every subject id in one set, straight from Zooniverse."""
    from panoptes_client import SubjectSet

    found: set[str] = set()
    for i, subject in enumerate(SubjectSet(str(set_id)).subjects):
        if cancel is not None and i % TICK == 0:
            if cancel.is_set():
                break
            if progress and i:
                progress(base, f"Set {set_id}: listed {i:,} subject(s)…")
        found.add(str(subject.id))
    return found


def check(subject_set_ids, flat, connect: Callable[[], str] | None = None,
          lister: Callable[[str], set[str]] | None = None,
          progress: Callable[[float, str], None] | None = None,
          cancel: threading.Event | None = None) -> QueueResult:
    """Compare the report's Toolbox pile against what is still queued.

    ``connect`` and ``lister`` are the seams. The real ones sign in and page
    through a subject set; the tests pass fakes, because every rule here --
    which subjects count, what happens when one set fails, what a cancel
    leaves behind -- is worth testing without a live project.
    """
    ids = subject_set_ids if isinstance(subject_set_ids, list) \
        else parse_ids(subject_set_ids)
    result = QueueResult()
    if not ids:
        raise ValueError(
            "Give at least one subject set ID — the last number in a subject "
            "set's Zooniverse URL. Several can be separated by commas.")

    if "consensus_outcome" not in getattr(flat, "columns", []):
        raise ValueError(
            "This export has no consensus_outcome column, so there is no "
            "Toolbox pile to compare against.")

    subjects = flat.drop_duplicates("subject_ids")
    toolbox = set(subjects.loc[
        subjects["consensus_outcome"].astype(str) == TOOLBOX_OUTCOME,
        "subject_ids"].astype(str))
    in_file = set(subjects["subject_ids"].astype(str))
    result.toolbox_total = len(toolbox)
    log.info(f"{len(toolbox):,} subject(s) in '{TOOLBOX_OUTCOME}' before "
             f"checking {len(ids)} subject set(s)")

    if connect is not None:
        connect()

    for i, set_id in enumerate(ids):
        if cancel is not None and cancel.is_set():
            result.cancelled = True
            return result
        entry = SetQueue(set_id=str(set_id))
        base = (i + 1) / (len(ids) + 1)
        try:
            if lister is not None:
                members = lister(str(set_id))
            else:
                entry.name = _name(str(set_id))
                members = _members(str(set_id), progress, cancel, base)
        except Exception as exc:          # noqa: BLE001 - reported, not raised
            entry.error = str(exc)[:200]
            result.errors.append(entry.sentence())
            log.warning(f"Subject set {set_id}: {exc}")
        else:
            entry.members = len(members)
            entry.waiting = len(members & toolbox)
            entry.unclassified = len(members - in_file)
            entry.toolbox_of = f"{len(toolbox):,}"
        result.sets.append(entry)
        if progress:
            progress(base, f"Checked subject set {set_id}.")
    return result


def _name(set_id: str) -> str:
    from panoptes_client import SubjectSet

    return str(SubjectSet.find(str(set_id)).display_name)
