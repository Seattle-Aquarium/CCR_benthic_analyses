[← All documentation](README.md)

# Percent cover, the thing it was all for

The percent-cover tool turns the finalized point annotations into the table an analysis
actually reads: **one row per image**, a column per label holding that
image's share of points, and the ROV's depth, position, heading, width and
area for the second the image was taken, from the per-transect CSVs that
ROV Flight Operations (`rov_flight_ops`, in CCR_ROV_survey_methods) writes.

It delegates to `scripts/percent_cover_telemetry.py`, which already does both
halves, so there is one implementation rather than two to keep in step. Run
against the published `CNL_S24` table — Centennial's six 2024 transects — it
reproduces every column and every cell, bar one image that has gained a
`Review` point since.

Two details that matter more than they look:

- **Each image is divided by its own point total**, not by 50. An image that
  lost a point would otherwise read 2% short on everything.
- **Several files are concatenated before grouping.** A site-season table is
  six transects in one file; grouping each separately and stacking the
  results would give one row per image *per file*.

An image whose second has no telemetry row is kept, with empty telemetry
columns and a count in the warnings. Dropping it would quietly shrink the
transect.

## Every category, in every transect

Without a labelset the columns are whatever labels the annotations happened
to use. The published `CNL_S24` table has **26 of the labelset's 34**: no
`SG` column, because nobody saw seagrass at Centennial in 2024. Stack that
with a transect that did and pandas fills the gap with blanks — when the
honest value is zero. Every point was classified into exactly one category;
seagrass was looked for on all 22,948 of them and found on none. Absent means
"this file does not answer the question". Zero is the measurement.

So give the stage `labelset_toolbox_zooniverse.json` and every category in it
gets a column, zero where the transect recorded none:

```
445 point(s) folded into the labelset's spelling:
  GR_fil -> GR_filam (9), RE_fil -> RE_filam (436)
34 category column(s) from labelset_toolbox_zooniverse.json:
  29 recorded here, 5 written as zero.
  none in this transect: RE_encrust, BR_acid, BR_encrust, KE_ribbon, SG
```

Columns stay alphabetical among themselves, which is what the grouping
produced and so what the published tables already use — a filled column lands
in its place rather than at the end. The proportions are untouched: zeros add
nothing, and every row still sums to 1.

A label the run **excludes** gets no column either, not even a zero one. Half
a rule would be worse than none: the point is that every transect's table has
the same columns, and an excluded label is absent from all of them. So
ticking *leave out `Review`* removes it everywhere, and leaving it unticked
gives every table a `Review` column — 0.00 wherever the transect is clean.

A label in the annotations that the **labelset does not have** is kept,
counted, and reported as a warning. Dropping a point because a file is out of
date would change the denominator of every other class.

## The short spellings

Toolbox sessions have used both spellings of the filamentous classes, so
Centennial 2024 records 436 points as `RE_fil` and 9 as `GR_fil` where the
labelset says `RE_filam` and `GR_filam`. Left alone that is two columns each
reading half the truth, and a `RE_filam` column filled with zeros that are
only zero because the data says it differently.

A small alias table folds them, **before** the grouping so the counts merge:

| In the annotations | Counted as |
| --- | --- |
| `GR_fil` | `GR_filam` |
| `RE_fil` | `RE_filam` |
| `BR_fil` | `BR_filam` |

The run says how many it folded. Anything else the labelset does not have
still comes back as a warning rather than being folded silently — the table
is for spellings known to mean the same thing, not a place to bury a label
nobody has looked at.

## Where was this measured

A table of cover numbers that cannot say which transect it came from is hard
to use later, so every row carries `Site_name`, `Transect_number` and
`Transect_ID`.

Only the hand-renamed `CNL_S24_T*` telemetry has those columns. The
flight-ops output they were made from does not, and neither does any other
site — so the stage fills in whichever are missing:

- **`Transect_number`** is the `T<n>` the telemetry file's name ends with.
  `CNL_S24_T3`, `2025_01_06_S6_T1` and `2024_10_08_T1` all end the same way.
- **`Transect_ID`** is the prefix on the page plus that number —
  `CNL_S24` + `T3`. Without a prefix it is the file's own stem, which is at
  least unique and true.
- **`Site_name`** is the one on the page. A site-season table is one site by
  definition, so a single value does.

Each telemetry file is stamped as it is read, before they are stacked —
which is the moment the transect would otherwise be lost, and the reason six
transects can share one table and still say which row is which.

> Telemetry that already carries a column keeps its own values. Overwriting a
> published column on the strength of a file name would be a guess replacing
> a fact. Run against the raw flight-ops CSVs, the derivation reproduces
> Centennial's hand-made identity exactly: `CNL_S24_T1`–`T6`, Centennial Park.

## Cleaning: the points nobody has settled

`Review` is what the rules leave on a point no workflow could resolve. It is
not an observation, and counted as one it sits in the denominator and makes
every real class *on that image* read lower.

So the stage treats it as a cleaning step rather than a tickbox. A check lists
**which images are still waiting and how many points each**, and a run writes
`points_needing_review.csv` — image, row, column and the original path for
every one. From there the two ways out are:

- **label them in Toolbox** and export the annotations again, or
- **leave `Review` out**, which shares those images' remaining points over
  what is left.

Neither happens on its own; the table is written either way, and the page says
which choice is in force.

> `unknown` is **not** treated this way. "I looked, and it cannot be
> determined from the image" is a real finding about the seafloor, and it is
> always counted — on Centennial 2024 it appears on 152 of 398 images and
> averages 1.8% cover. Dropping it would inflate every other class.

## What the file is called

Percent cover is the one page routinely run on its own — months later, often for a
transect this copy of the app never patched or uploaded. So the name is taken
from **the annotation files chosen on this page**, not from the transect set
up back on the transect page:

| Chosen | Written |
| --- | --- |
| `FPR_S25_T1.csv` | `FPR_S25_T1_percent_cover_telemetry.csv` |
| `CNL_S24_T1` … `T6` | `CNL_S24_percent_cover_telemetry.csv` |

Several files collapse to what they share, whole `_`-separated parts only,
which is how six transects of one site-season become one site-season table
with a site-season name. The telemetry files are the fallback, and the transect page's
transect id the last resort.

It is an editable field, and once you type over it your name stays put even
if you pick different files. The note under it always says what will be
written and where, and if the name is yours it also says what the suggestion
would have been — so a table named for the wrong transect takes deliberate
effort rather than inattention.
