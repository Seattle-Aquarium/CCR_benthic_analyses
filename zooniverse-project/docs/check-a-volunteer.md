[← All documentation](README.md)

# Check a volunteer

The report says how the *project* is doing. This says whether one *person* can be
relied on: every answer they gave, each one next to what the other volunteers —
or an expert — said about the same patch.

Pick the export, press **List the volunteers in this export** to see the names
and how much each has done, copy one into the box, and run it. From a terminal,
the same review without the app:

```bash
python scripts/review_volunteer.py --export exports/....csv --list
python scripts/review_volunteer.py --export exports/....csv --user reidtosa
```

## Their own vote is taken out first

On a patch retired at five votes a volunteer is a fifth of the consensus they
would otherwise be measured against, so somebody who simply agrees with
everybody would score as right by definition. Every row carries how many of the
*others* voted and how much they agreed, so a solid reference can be told from
a thin one.

Where a patch went through expert review, the expert's answer is the reference
and the crowd is ignored — including when the crowd disagrees with it, which is
the thing being measured rather than the measure.

## Read the rate against the other volunteers, not against 100%

An agreement rate on its own says very little: 73% is good on patches everybody
finds hard and poor on obvious ones. So every volunteer who worked on the same
subjects is scored the same way, and the **How they compare** sheet ranks them.
The summary says where this one sits and what the typical rate is. On the
multiple-choice workflow the median volunteer agrees with the reference on
roughly a quarter of patches, which is worth knowing before reading anybody's
50% as a problem.

## Group level is the fairer read of multiple choice

Volunteers are asked for a species — `Red algae - Filamentous` — and hardly
anyone agrees at that level, so a species-level rate mostly measures how hard
the question is. The summary gives the species rate and the **group-level
agreement** side by side over the same answers: did they at least get kelp vs.
red algae vs. substrate right? That is the number to judge somebody on, and the
disagreements split into *near misses* (right group, wrong species) and *wrong
group* (worth retraining on).

Compare the two multiple-choice lines with each other, not with the headline
rate — the headline usually includes Yes/No, which is a two-way question and
scores higher for reasons that have nothing to do with the volunteer.

The answer carries its group for a reason: `Filamentous` and `Leafy` are both
options under red algae *and* under brown algae, so bare species labels from
two different groups compare as equal.

## What comes out

Six sheets, and the full per-classification table as a CSV beside the workbook
(a busy volunteer runs past what Excel is comfortable with, so the workbook
shows the first 20,000 rows and the CSV has all of them):

| Sheet | What it answers |
| --- | --- |
| Summary | The headline, in sentences: how much they did, how often they agreed, where they rank, how fast they answer |
| Every classification | One row per answer, with the reference answer, its source, how many voted and the verdict |
| Disagreements | Just the rows worth a second look, expert ones first |
| Answer pattern | What they reach for, against what the reference says on the same patches |
| Where they differ | Which answers they mix up — "said substrate when it was red algae, 14 times" |
| How they compare | Every volunteer on the same subjects, ranked |

Signed-out volunteers (`not-logged-in-<hash>`) are counted in the list but
cannot usefully be reviewed: the hash is a browser session, not a person.
