[← All documentation](README.md)

# The Excel report

What the workbook can and cannot know, which is most of what there
is to say about reading it.

## One transect, several, or all of them

The report's **Transect IDs** box takes a comma-separated list, and the workbook's
per-transect sheet then carries a row each — which is how two transects get
compared. **List the transects in this export** says what is actually in the
file, with classification and subject counts, because an export of the shared
sets holds whichever transects happened to be in them and that is not something
anybody can recall. It streams the CSV rather than flattening it: three seconds
against twenty on a 250 MB export.

Left empty, every transect in the export is summarised. The filter matches the
`transect_id` stamped on each subject, so it has to be exact — `EBM_W25_T6`,
not `EBM_T6` — and subjects uploaded before that field existed carry none, so a
filtered report cannot see them. An unfiltered run says how many those are.

## Where a subject was classified, and what each stage said

Deciding a final label does not turn on the one verdict. It turns on whether
the crowd was split, whether an expert disagreed, and where the votes came
from — and `Total Classifications: 14` answers none of that. So each stage gets
three columns of its own in **Subject Summary**:

| Column | |
|---|---|
| `<stage> — Votes` | classifications in that stage that carried an answer |
| `<stage> — Agreement (0-1)` | the winning answer's share of them |
| `<stage> — Top Answer` | that answer, as text — `Yes`, `No / Not sure`, `Red algae - Leafy` |

for all four stages, twelve columns, always in the same order so two subjects'
rows line up. They are **blank, not zero**, for a stage the subject never
reached: 0% agreement and "never asked" are different claims, and a filter for
weak agreement should not collect every subject that was never asked.

Alongside them, `Path Through The Workflows` says the same thing as one line
you can read:

> Yes/No public: 12 vote(s), 67% "Yes" (retired)  →  Yes/No expert: 2 vote(s), 50% "No / Not sure", tied (retired)

The columns are for sorting and filtering; the line is for reading one
subject's history without tracking twelve cells across a screen. It is ordered
by **when each stage first saw the subject**, not by a canonical order, because
there isn't one — a subject denied in Yes/No goes to Multi-choice, one that
stalled goes to expert review, and some go to both.

**Watch the ties.** Where a stage's votes split evenly, the winning answer is
settled by the alphabet, so `Top Answer` there is not a verdict — two experts
voting one each is a tie, not an expert overruling the crowd. The path marks
those `tied`, and they are the rows with agreement at or below 0.5. Filter on
that before reading two stages' answers as a disagreement.

It is worth knowing how often that actually matters. On PKB_S25_T1, 1,110
subjects were seen in both Yes/No stages and 347 of them have a different top
answer in each. Only **5** of those 347 are ties; the other **342** are a real
expert majority against the crowd — which is exactly the pile worth opening in
Toolbox first.

## What "retired" means in the workbook

Retirement on Zooniverse belongs to a **workflow**, not to a subject and not to
a subject set. `Workflow.retire_subjects(...)` is a workflow method: a subject
retired in Yes/No is untouched in Multi-choice. There is no such thing as being
"retired from a subject set", and the export never shows set membership at all
— only workflows.

So the workbook's rows say what they can actually support:

| Row | Means |
|---|---|
| Retired in every workflow it has been classified in | Every workflow with rows in this file has retired it |
| Still active in a workflow it has been classified in | At least one such workflow has not |

`Still Active In` being `—` therefore means "nothing in this file is still
collecting votes", not "nothing anywhere is".

Per subject, the **Subject Summary** sheet names them rather than counting
them. `Retired In` and `Still Active In` list the workflows a subject has been
classified in, split by whether each has retired it, in the order a subject
meets them:

| Retired In | Still Active In | Means |
|---|---|---|
| Yes/No public, Multi-choice public | Yes/No expert | Denied by the crowd, scored in Multi-choice, now with an expert |
| Yes/No public | — | Zooniverse is finished with everything it has seen |
| — | Yes/No public | Still collecting votes in the first stage |

The four names come from the workflow IDs, not from the workflow titles, which
carry a version (`Yes/No - Part 2`) and read badly in a list. A workflow in
none of the four groups is listed under its own title rather than dropped.

Both are read off `subject_data.retired`, which Zooniverse stamps as it stands
when the export is built — the same value on every row for that subject and
workflow, checked across two real exports and 9,717 subject-workflow pairs
without one disagreeing with itself. For any workflow a subject has been
classified in, the file is accurate as of the download.

**The gap is workflows with no classifications.** A subject sitting in a queue
nobody has opened has no classifications, so it leaves no rows whatsoever, and
from the file alone that is indistinguishable from a workflow the subject was
never in. The report therefore reads it as finished with that stage. A subject
that stalled in Yes/No, was escalated to Expert review and has not been looked
at yet reads as **Needs Toolbox Review** — work to do by hand, when an expert
is queued to do it.

## Still queued on Zooniverse

That gap cannot be closed with arithmetic, because the file does not contain
the fact. The only authority on what is in a subject set is the subject set, so
the report can ask it. Tick **Ask which of the Toolbox pile is still in a
subject set** and name the sets — the review sets, normally, not the
transect's own, since the transect set is where subjects start and nothing
there is waiting on anybody.

It answers one narrow question: *of the subjects this report would send to
Toolbox, how many are sitting in a set you named?* Not "which stage is this set
part of" — that would need a map from sets to workflows which nothing
maintains, and which would be wrong the first time a set was linked to a second
workflow. Set membership and the report's own verdict are both known, and their
overlap is the number that changes what anybody does next:

> ⚠ **Queued, not yet reviewed** — 3,214 of the 8,736 subject(s) this report
> sends to Toolbox are in 'Yes/No - Expert review - Part 2' (137142), which
> holds 11,000 subject(s). They are queued for review on Zooniverse, so doing
> them by hand repeats that work. 4,100 of its member(s) have no
> classifications in this export at all.

That last sentence is said whether or not any of the set is in the Toolbox pile,
because a set full of subjects nobody has opened is a backlog worth knowing
about on its own — and, sometimes, a sign the export is missing that set.

This is the only part of the report that goes to the network, so it is **off
unless asked for**, and the page says so. It reads subject sets and writes
nothing, so it runs on a check as well as a real run — a check is where you are
deciding whether the Toolbox number is worth acting on, which is the question it
answers. Large sets take a few minutes to list; the progress bar counts them and
**Stop** leaves the sets already checked.

## Is the whole pipeline in the file?

Subjects move between sets, so a report built from the transect sets alone
holds no Multi-choice votes — and "Verified — Multi-choice: 0" reads the same
whether the votes are absent or the subjects genuinely failed. The workbook now
says which it is, in a row above the numbers rather than a footnote beneath
them:

> ⚠ **Check the export** — No Multiple Choice classifications are in this file,
> yet 6,804 subject(s) were denied in Yes/No and go to that stage next.

It is checked against the one thing that implies the stage should hold data —
subjects denied in Yes/No, which is the only way into the Multi-choice set — so
it stays quiet on a complete export, and quiet on a fresh transect where
nothing has been denied yet.
