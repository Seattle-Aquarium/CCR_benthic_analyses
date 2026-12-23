[← All documentation](README.md)

# Retire in Zooniverse

Zooniverse retires a subject on its own rules, usually a classification count.
Those rules do not know what this project knows: that a patch reached the
confirmation threshold three hundred votes ago, or that the crowd voted "not
sure" and the decision has already moved to Toolbox. Until something says
otherwise those patches stay in the queue, and volunteers spend their evening
on answers that are not in doubt.

One rule holds across all four modes, and it is what makes this safer than it
sounds: **a (subject, workflow) pair is only ever retired if Zooniverse has not
retired it already.** The modes differ only in which subjects they put forward.

| Mode | What it puts forward | Needs |
| --- | --- | --- |
| Settled, but still being shown | Reached the confirmation threshold — crowd or expert — and Zooniverse still has it out | an export |
| Dead ends | Voted "not sure", or retired from a stage without reaching a threshold; the decision is Toolbox's now | an export |
| Everything in a subject set | A transect finished in Toolbox and needing no more Zooniverse work | set ID + workflow ID |
| A list of subject IDs | A one-off cleanup the export cannot work out | workflow ID |

The two export modes use the same vote thresholds as the report and the Toolbox
rejoin, so "settled" here means what **Verified** means there — one definition
of consensus, not three. They can be narrowed to one transect; unlike a
workflow filter that is safe to apply before consensus, because `transect_id`
comes off the subject, so every vote on a kept subject is kept with it.

## Retirement belongs to a workflow

Not to a subject. A subject passes through several workflows in its life, and
`Workflow.retire_subjects` is a workflow method — retiring in the wrong one
does nothing at all, silently. The two export modes read the workflow out of
the data, which is the one the subject is still live in. The two manual modes
cannot know it, so they ask, and refuse to run without it.

## Before anything is sent

The check lists exactly what would go and retires nothing. Using the two export
rules alone it does not even sign in; naming a subject set does, because only
Zooniverse knows what is in one. The real run then asks once, with the count in
the question and the rules broken out, because a number in front of somebody is
the difference between a decision and a reflex.

Then it posts in batches, writing every subject to `retire_log.csv` in the log
folder as it goes. A pair already in that log is skipped, so running it twice
costs nothing and a run that stopped half way can simply be run again — a
failed batch is retried, a successful one is not.

None of this is permanent. `unretire_subjects` on the same workflow puts a
subject back, and classifications already made are untouched either way.

## On a very large export

The two export modes flatten the whole CSV, the same way the report does: a
257 MB export measured 5 seconds and 515 MB of memory, so the 1.7 GB project
export wants a few GB. Narrowing to a transect does not help with that — the
filter is applied after the flatten, deliberately, because consensus has to be
counted over every vote before anything is filtered out. For the whole project
at once, prefer the subject-set mode, or work from a per-transect export.
