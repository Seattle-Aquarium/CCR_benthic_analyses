[← All documentation](README.md)

# Leaving a volunteer out

Both the report and the Toolbox rejoin have a **Volunteers to leave out** box.
Name an account and its classifications are dropped from the export before
anything counts them — before the vote thresholds most of all. Normally empty.

It exists because of one real case. An account cast 2,223 classifications on
transect `SOS_S25_T5` in a single evening, median 1.2 seconds each, answering
`No / Not sure` every time but ten. On the training subjects, where the answer
is known, it scored 0 of 741. Measured against the crowd instead it looked 79%
right, because most patches genuinely are "no" — which is exactly why the
training check exists.

The question that mattered was not whether the account was careless but
whether it had changed any label. Leaving it out and running the report again
answers that:

> 18 of the 2,188 subjects it touched change outcome, every one of them from
> **Needs Toolbox Review** to **Verified — Yes/No (crowd)**. Sixteen are the
> same arithmetic: 13 of 18 yes is 72.2%, under the 75% threshold; 13 of 17 is
> 76.5%, over it. One vote, on the wrong side of the line.

That is 0.8% of the subjects, and a 1% change in the Toolbox pile for that
transect — but it more than tripled the crowd-verified count among the
subjects involved, from 7 to 25. One account voting one way can only ever
destroy a verification, never create one, so the effect is entirely in one
direction.

**Where the exclusion happens is the whole feature.** The rows go before
`compute_consensus` sees them, so every *Verified* and *Needs Toolbox Review*
figure is recomputed without those votes. Dropping the rows from the finished
table instead would hide the person's answers while every verdict still rested
on the votes they cast — which is the one question anybody runs this for.
`tests/test_report.py` builds a patch sitting at 13 yes to 5 no and asserts it
is unresolved with the vote and settled without it.

**It is a comparison, not a correction.** Zooniverse counted those votes,
retired subjects on them, and has no idea they are being left out here. Two
reports side by side are the answer; neither on its own is. So the outputs are
renamed rather than overwritten:

| Run | Report | Rejoin |
| --- | --- | --- |
| Normal | `classification_report_<stamp>.xlsx` | `toolbox_import.csv` |
| Leaving `clickbot` out | `..._without-clickbot.xlsx` | `toolbox_import_without-clickbot.csv` |
| Leaving several out | `..._without-3-volunteers.xlsx` | `toolbox_import_without-3-volunteers.csv` |

`toolbox_import.csv` is a file somebody imports, and the rejoin's labels travel
into the percent cover, so a what-if run must not be able to land on top of the
real one. The workbook also carries a row above its numbers naming whoever was
left out, for whoever opens it next week without having run it.

Names are matched exactly bar case and surrounding spaces, and several are
separated with commas. A name that matches nothing is **said**, not ignored —
otherwise a typo looks exactly like a clean run.

## Can the classifications just be removed from Zooniverse?

Not by us, and this is worth knowing before anybody goes looking.

* **Deleting classifications.** The Panoptes API has
  `DELETE /api/classifications/:id`, but the documented permission is only
  *"A User may delete an incomplete classification"* — a volunteer abandoning
  one mid-answer. Nothing documents a project owner removing somebody's
  finished classifications. Zooniverse staff have done this for projects hit by
  vandalism, so the route is **email Zooniverse support and ask**, not an API
  call.
* **Un-retiring subjects.** `POST /api/workflows/:id/unretire_subjects`
  (`Workflow.unretire_subjects` in `panoptes_client`) does exist, and the app's
  retire tool is the mirror of it. But in the Panoptes source
  (`app/workers/unretire_subject_worker.rb`) it clears `retired_at` and
  `retirement_reason` and nothing else — `classifications_count` is untouched.
  The retirement check then runs again on the next classification, so a subject
  that retired on the count looks very likely to re-retire at once. Un-retiring
  on its own does not buy the subject fresh votes.
* **Making cast votes not count.** `classifications_count` is recalculated
  from the classification rows on every counted classification, and nothing in
  the API lets us write it. There is no documented way to make a vote already
  cast stop counting toward retirement.

So the practical position: the votes are in the record, the subjects stayed
retired on them, and what we can do is measure what they changed and decide
the affected patches ourselves. That is what the box above is for. If the
scale ever justifies it, support can be asked to remove an account's
classifications and reset the counts — that is their tooling, not ours.
