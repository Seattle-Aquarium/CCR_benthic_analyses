# Zooniverse Kelp Quest Project

This repository organizes everything for our Zooniverse citizen science project — from extracting annotated patches out of CoralNet-Toolbox through to uploading them to Zooniverse and downloading the volunteer classifications.

---

## Repository Structure

```
zooniverse-project/
├── README.md
├── tracker.xlsx                        ← master tracking spreadsheet
├── run_KelpQuest.bat                   ← double-click to start the desktop app
├── launch.py                           ← PyInstaller entry shim
├── kelpquest/                          ← the desktop app
│   ├── discovery.py                    ← read a transect folder
│   ├── telemetry.py                    ← the transect CSV: identity + per-still depth
│   ├── sampling.py                     ← scatter annotation points
│   ├── patches.py                      ← cut and draw the patch images
│   ├── classify.py                     ← run our YOLO classifier
│   ├── metadata.py                     ← write the Toolbox, Zooniverse and joined sheets
│   ├── zooniverse.py                   ← create subjects
│   ├── export.py                       ← download the classifications
│   ├── report.py                       ← the Excel summary
│   ├── pipeline.py                     ← the seven stages, and their contract
│   └── gui/                            ← window, stage rail and panels
├── scripts/                            ← the original command-line tools
│   ├── toolbox_to_subjects.py          ← extract patches from Toolbox annotations
│   ├── import_subjects.py              ← upload patches to Zooniverse
│   ├── export_subjectset.py            ← export classifications for one subject set
│   ├── analyze_classifications.py      ← generate Excel summary report
│   └── config.example.env              ← credentials template
├── tests/
└── exports/                            ← downloaded classification CSVs (git-ignored)
```

---

## Kelp Quest — the desktop app

`run_KelpQuest.bat` opens a window that carries one transect from a folder of
edited stills all the way to an Excel summary of what volunteers said about it.
It does not need CoralNet-Toolbox upstream: it scatters its own annotation
points, so the Toolbox sheet becomes something the run *produces*, ready to
import and verify.

Ten stages down the left, the selected stage's settings in the middle, one
shared log and progress bar along the bottom. Finishing a stage fills in the
next stage's inputs and moves the selection there, so paths are never retyped.

```
transect CSV ──────┐
                   ▼
transect folder ─► 1 · Transect folder    scan; identity read from the telemetry
                   │
                   ▼
                   2 · Cut patches        50 points a still, 224 px patch, 1008 px crop
                   │                      (classifies in the same pass by default)
                   ▼
                   3 · Classify patches   our YOLO model, top 5 suggestions
                   │
                   ▼
                   4 · Write metadata     Toolbox sheet · metadata.csv · telemetry join
                   │
                   ▼
                   5 · Upload to Zooniverse   one subject per patch, resumable
                   │
                   ▼       (volunteers classify; subjects move between sets)
                   6 · Export classifications  every set they passed through
                   │
                   ▼       (optional: finishing the rest in Toolbox instead?)
                   7 · Retire in Zooniverse   stop serving what has moved on
                   │
                   ▼
                   8 · Rejoin to Toolbox  the label rules + where every point stands
                   │
                   ▼
                   9 · Build the report   multi-sheet Excel summary
                   │
                   ▼       (Toolbox review finishes; annotations finalized)
                  10 · Percent cover      one row per image: cover + telemetry
```

Every stage runs on its own, so a step can be redone without redoing the
transect — re-classify with different weights, or rewrite a sheet after
correcting the site name.

### The check toggle

**"Check only" is ticked every time the app opens, and again after each stage
advances.** A check reports what *would* happen and writes nothing: how many
patches would be cut, which sheets would be written, what would be uploaded,
how big the subject set is. One stage writes thousands of JPEGs and another
creates subjects volunteers immediately start work on, so the first click on a
new set of paths is always the safe one. Untick it and the app names what it is
about to do before doing it.

Stage 1 only ever reads, so it has no check box.

### Telemetry does the identity work

Point the Transect page at the transect CSV for the transect — "Find it for
me" looks for it under the flight folder — and it supplies:

| From the CSV | Used for |
|---|---|
| `Transect_ID` | the transect ID prefix, e.g. `EBM_W25` |
| `Site_name`, `Transect_number`, `Date` | site, transect, survey date |
| `Depth`, `Altitude`, `Latitude`, `Longitude`, `Heading`, `Velocity_mps`, `Width`, `Area_m2` | per-still columns, joined on the timestamp in the filename |

The join is an exact second match between the still's name
(`2025_01_28_11-34-11.jpg`) and the CSV's `Date`/`Time` — the same join
`scripts/join_percent_cover_telemetry.py` does after the fact. On the transect
this was built against, 58 of 58 stills matched. Interpolating was deliberately
not attempted: a blank column is easier to notice than a plausible wrong
position.

Without a CSV, site, date and transect fall back to reading the folder names
and no telemetry columns are written.

### The transect ID

You give the **prefix** — the site and season, `EBM_W25` — and the transect
number is appended, giving `EBM_W25_T6`. The prefix comes from the telemetry
CSV when there is one; type it once otherwise. It is asked for as two halves on
purpose: a single free-text field is how transect 6's stills end up uploaded
under transect 1's identity.

### Starting it

Double-click `run_KelpQuest.bat`. The first run builds a private Python
environment in `%LOCALAPPDATA%\KelpQuest` and installs what it needs, which
takes several minutes; after that it starts straight away. From an environment
that already has the dependencies:

```bash
python -m kelpquest
```

### What a run writes

Everything lands in the output folder, `<transect>/zooniverse_patches` by
default:

| File | What it is |
|---|---|
| `<still>_r<row>_c<col>.jpg` | one patch per point — green box on the patch, red crosshair on the point, predicted label above |
| `patches.csv` | the manifest: every point, its top-5 suggestions and confidences |
| `<date>_<site>_<T#>_toolbox_annotations.csv` | import into CoralNet-Toolbox and verify point by point |
| `<date>_<site>_<T#>_annotations_telemetry.csv` | every point with the depth and position of its still — what a cover-versus-depth analysis needs |
| `metadata.csv` | what the upload reads; becomes each subject's metadata |
| `upload_log.csv` | every subject created, so a re-run skips it |
| `fail_log.csv` | anything skipped or refused, with the reason |

Keys prefixed `#` in `metadata.csv` — the model's confidence and all the
telemetry — are hidden from volunteers by Zooniverse. They are for the analysis
afterwards; a depth or a confidence score on screen is context nobody was asked
to weigh while deciding whether they agree with the model.

### Subjects move, so the export takes several sets

A subject does not sit still. It starts in the yes/no set; on retirement it may
move to the multiple-choice set, and from there to an expert set. Its
classifications stay with whichever set it was in at the time, so **exporting
only the set a transect was uploaded into makes every subject that has moved on
look like one nobody has classified.**

Stage 6 therefore takes a list of subject set IDs. **List the project's sets**
fetches them with names and subject counts, because which sets hold a
transect's subjects is not knowable from the upload log. It writes one CSV per
set plus a combined one, deduplicated on `classification_id` — a subject that
belongs to two sets comes back in both exports, and counting its votes twice
would push points over thresholds they had not earned.

### Don't download the same 200 MB twice

The multiple-choice and expert sets are shared by the whole project, so working
through transects one at a time **their exports are the same file every time**
— and the multiple-choice one runs to a couple of hundred megabytes that
Zooniverse takes minutes to build. Only the transect's own yes/no set is
genuinely new.

Tick **Reuse exports already in the folder** and a set whose export is already
there is taken from disk; the rest are generated. The combine still runs across
the mixture, so stage 8 gets the same complete combined CSV either way.

A set is matched to a file by `export_log.csv`, which stage 6 writes as it
downloads, and failing that by the sanitised subject-set name in the filename —
so exports downloaded before the log existed are reused too rather than being
fetched again once.

**Reuse trades a correct answer for a fast one.** A reused export has none of
the votes cast since it was downloaded, so a point that has reached consensus
in the meantime reads as still being classified. That is why it is off by
default, why every reused file is listed with its age, and why the run warns
with the age of the oldest. For a set that has collected votes since, name it
under **…but re-download** and it is fetched even so.

Give each transect's combined CSV its own name. It is the file that transect's
stage 8 reads, and the panel flags it when the stored name no longer matches
the transect stage 1 is pointed at.

### Taking a transect out of circulation

Exporting a transect's classifications does not stop volunteers working on
it. If the plan is now to finish the rest by hand in Toolbox, every subject
still being served is work that will be done twice — and the volunteers doing
it are spending their evening on points whose answer is already settled
somewhere they cannot see.

Stage 7 stops that. Two things decide what it has to do.

**Which subjects: the upload log, not the export.** `upload_log.csv` sits in
the patches folder, written by stage 5, one row per subject with the id
Zooniverse gave it. The classifications export only knows the subjects
volunteers actually reached — and those are the least of the problem. An
untouched subject is precisely the one that will be served tomorrow.

**Which workflows: ask all of them.** Retirement is recorded per workflow,
not per subject. A subject moves between subject sets as it retires — yes/no,
then multiple choice, then an expert set — and those sets hang off different
workflows, so retiring in one leaves it servable in the next. **Use all of
them** fills the box with every workflow in the project.

**Which subjects in which workflow — not the same question.** A workflow can
only serve a subject that is in one of *its* subject sets, and a project
accumulates workflows for other transects and earlier seasons entirely.
Zooniverse will accept a retirement for a subject a workflow has never held:
it writes the row and returns success. So asking for all of them and sending
everything everywhere produces a page of identical numbers that say nothing,
and leaves a retirement record in workflows the transect was never part of.

Each run therefore reads what every workflow holds first, and reports it:

```
workflow                               holds  retired would send
Multiple Choice (30752)                    0        0          0
Yes/No (30787)                             0        0          0
Yes/No - Expert review (31534)           641        0        641
Multiple Choice - Expert rev (31535)     154        1        153
Yes/No - Part 2 (32022)                3,000        -      3,000
Multiple Choice - Part 2 (32023)         467      455         12
```

That is a real transect against this project's six workflows. Two hold none
of it — their subject sets belong to other sites — and are left alone. One
holds all 3,000 because it is the transect's own set. The last holds the 467
that have retired out of yes/no and into multiple choice, of which 455 are
already done, so the run sends **12**. Sending 3,000 there instead would have
been accepted, reported as 3,000, and changed twelve things.

The `-` is honest too: that workflow's status endpoint returned a 502 on this
run, so the count is unknown and everything is sent rather than something
being skipped on a guess.

Reading the status is also how the stage knows a workflow holds a subject at
all — a `SubjectWorkflowStatus` row exists per subject per workflow that
holds it, and matches subject-set membership exactly. Asking the subject-set
endpoint the same question takes about forty minutes for a transect and
silently drops rows when more than fifty subjects are named at once; this
takes about a minute and a half. The one case a status row could miss — a set
just linked whose subjects nobody has been served yet — is covered by the
upload log, which records the set each subject was created in.

> **Also send to workflows that do not hold these subjects yet** does what the
> name says: a subject moved into one of those later arrives already retired.
> It is off by default, because a run that touches everything can no longer
> tell you what it changed.

#### It retires; it does not delete

Retiring tells Zooniverse to stop handing a subject to volunteers. Everything
else stays — the classifications already collected, the subject, its metadata,
its membership of every subject set — so exports keep working afterwards and
nothing has to be uploaded again.

That is what makes the page safe to attempt, and the undo is on it: **Put them
back instead** un-retires the same subjects. Every change is appended to
`retire_log.csv` next to the upload log — workflow, subject, action, time — so
there is a record, and so the undo has something to work from.

The check is worth running first, and reports exactly what the run will do —
the same `would send` numbers, workflow by workflow. A transect Zooniverse
finished with on its own needs no run at all.

> The reason sent is `other`. Zooniverse's vocabulary is fixed —
> classification_count, consensus, blank, flagged, other — and none of the
> first four happened here. Claiming consensus would put a number into the
> project's own statistics that no volunteer ever produced.

### Where every point stands

Stage 8 applies the label rules and then answers the question the rules do not:
how much is actually done. Every annotation point lands in exactly one of four
buckets, and the split that matters is the middle two.

| | Meaning |
|---|---|
| **Verified** | a rule resolved it; the label is settled. The card also says how many of these are retired on Zooniverse. |
| **Needs review in Toolbox** | unresolved *and* Zooniverse is finished with it — denied, voted "not sure", a consensus label the labelset does not have, or retired on count without agreement. No more votes are coming. |
| **Still being classified on Zooniverse** | unresolved, but not retired everywhere it lives. More votes are still arriving. |
| **No classifications found** | nothing in the exports given. Either never uploaded, or the set it moved to was not exported. |

"Retired but unresolved" versus "not retired and unresolved" is the whole point
of the column: the first is a job for a person, the second is a waiting game.

On the transect this was built against — Centennial T1, with only its original
subject set exported:

```
3,100 annotation point(s) in the transect
3,043 matched a classification

  Verified — label settled                   648   20.9%
    of which retired on Zooniverse           509
  Needs review in Toolbox                    151    4.9%
  Still being classified on Zooniverse     2,244   72.4%
  No classifications found                    57    1.8%

Why the unresolved ones are unresolved:
  waiting for more votes                   2,244
  denied in yes/no                           125
  retired without consensus                   26
```

Adding the multiple-choice and expert sets to stage 6 moves a large share of
those 2,244 into Verified or Needs Toolbox — they are not waiting, they are
waiting *somewhere that export could not see*.

### The rules

Stage 8 does not decide labels itself. It calls `link_annotations` in
`scripts/zooni_to_toolbox_annot.py`, which holds the determination rules that
mirror the Caesar configuration, so there is one copy of them rather than two
to keep in step. The panel shows them as configured:

| Workflow | Threshold | Effect |
|---|---|---|
| Multi-choice expert | n ≥ 1, ≥ 67% agree | label mapped from the labelset, Verified |
| Multi-choice crowd | n ≥ 3, ≥ 67% agree | same; expert wins if both reached consensus |
| Yes/No expert | n ≥ 1, ≥ 75% Yes | keeps the model's label, Verified |
| Yes/No crowd | n ≥ 5, ≥ 75% Yes | same, unless an expert denied |

Both multi-choice results override a yes/no denial. Anything else stays
`Review` / unverified. The four checkboxes let you drop a workflow — useful for
working out why a point resolved the way it did, not for a normal run.

Outputs land in the folder you choose:

| File | What it is |
|---|---|
| `toolbox_import.csv` | Toolbox's own columns, ready to import |
| `toolbox_import_annotations.json` | written when you supply the annotation JSON, so the pixel-level fields survive |
| `qaqc_classifications.csv` | every point with its vote counts and why it resolved as it did |
| `subject_status.csv` | every point with its status, reason, subject IDs and retirement |
| `unmapped_multi_consensus_labels.csv` | consensus labels the labelset could not name, with counts |

### Labels the labelset could not name

Sometimes the volunteers agree and the point still will not resolve, because
their answer is not a labelset code. A Zooniverse choice is written to be read
on a button — `Wood`, `Sugar`, `5-rib` — while the labelset calls those
`SU_wood`, `KE_sugar`, `KE_5rib`. An **expansions table** maps one to the
other, and a choice it does not cover comes back as
`zoon_status = multi_consensus_unmapped` and `Label = Review`.

Stage 8 lists those on the page, one row each with its point count and a
dropdown of the labelset's codes. Pick a label, press **Map these labels**, and
run the stage again — those points resolve. It writes
`scripts/label_expansions.json`, which is the same file
`zooni_to_toolbox_annot.py` reads, so a mapping made in the app is in force on
the command line too. Built-in defaults stay in `DEFAULT_EXPANSIONS` in that
script and the file holds only the additions, so a later correction to a
default is not shadowed by a stale copy of it.

A code the labelset does not have is refused rather than written. An expansion
pointing at a missing code resolves to nothing, so the next run would report
the very same label as unmapped with no hint as to why.

A check run lists the unmapped labels too, so they can be mapped before the run
that writes anything.

### Settings that matter

| Setting | Default | Why |
|---|---|---|
| Points per image | 50 | matches the finalized 2024–2025 transects |
| Patch size | 224 px | what the classifier was trained on |
| Edge margin | 224 px | no point lands within this of the frame edge — but see below: the crop usually needs more |
| Seed | 42 | the same seed on the same transect gives the same points |
| Crop scale | 4.5 | a 1,008 px crop around the 224 px patch |
| Classify in the same pass | on | cutting and classifying both need the still decoded, so doing both encodes each patch once instead of twice |
| Weights | — | `best.pt` from a run in `classification_model` |
| Labelset | shared Dropbox copy | turns a short code into a long label |

### Percent cover, the thing it was all for

Stage 10 turns the finalized point annotations into the table an analysis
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

#### Every category, in every transect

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

#### The short spellings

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

#### Where was this measured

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

#### Cleaning: the points nobody has settled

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

#### What the file is called

Stage 10 is the one stage routinely run on its own — months later, often for a
transect this copy of the app never patched or uploaded. So the name is taken
from **the annotation files chosen on this page**, not from the transect set
up back in stage 1:

| Chosen | Written |
| --- | --- |
| `FPR_S25_T1.csv` | `FPR_S25_T1_percent_cover_telemetry.csv` |
| `CNL_S24_T1` … `T6` | `CNL_S24_percent_cover_telemetry.csv` |

Several files collapse to what they share, whole `_`-separated parts only,
which is how six transects of one site-season become one site-season table
with a site-season name. The telemetry files are the fallback, and stage 1's
transect id the last resort.

It is an editable field, and once you type over it your name stays put even
if you pick different files. The note under it always says what will be
written and where, and if the name is yours it also says what the suggestion
would have been — so a table named for the wrong transect takes deliberate
effort rather than inattention.

### The edge margin, and why points sit further in than 224 px

Two things have to clear the frame edge, and the larger decides where the
nearest point may sit:

- **the margin** — no point within 224 px of the edge;
- **the crop** the volunteer sees, 224 × 4.5 = **1,008 px**, which has to fit
  inside the frame whole, so its centre is at least **504 px** in.

At our settings the crop wins, so the real inset is 504, not 224. The Cut
patches page says so next to the margin box, and stage 2 logs it.

**The inset is applied before the points are drawn, not after.** It used to
sample against the margin alone and then slide any crop that overhung back
inside the frame. That kept every crop square, but it moved the point
off the middle — so the green box the volunteer is judging sat in a corner
with context on only two sides. On a 4606 × 4030 still that was **17% of
patches, off centre by up to 167 px**. Now the safe area is worked out first
and the sample is uniform over it, so no correction is ever needed and the box
is always in the middle.

The sliding code is still there for a still too small for the inset, but it
records that it fired and stage 2 warns with a count, rather than handing over
an off-centre box silently.

A wider crop costs upload: at quality 100 a 1,008 px subject is about 537 KB
against 328 KB at 3.5, so a 2,800-point transect goes from roughly 0.9 GB to
1.4 GB.

> **Re-cutting a transect moves its points.** The sampling area changed, so
> the same seed now draws different coordinates. Already-uploaded subjects are
> unaffected — they are keyed on their filenames in `upload_log.csv` — but a
> transect re-cut from scratch will not match patches cut before this change.

### Things worth knowing

- **Stopping is safe.** Press Stop and the sheets are written for the patches
  that were actually cut, so what is on disk is uploadable rather than
  orphaned.
- **An interrupted upload resumes.** Every subject created is in
  `upload_log.csv`; run it again and those are skipped.
- **The export is generated fresh.** Zooniverse builds it server-side, which
  takes minutes, and the app waits. Asking without waiting hands back whatever
  export was generated last — quietly the wrong file on a set that has had new
  classifications since.
- **Online-only files are refused.** A OneDrive or Dropbox placeholder reads at
  network speed, which looks exactly like a hang. The app counts them and asks
  before starting.
- **Record the Subject Set ID.** It is shown on the Upload page after a run and
  goes in `tracker.xlsx`.
- **Credentials** are typed into the app — see below. An existing
  `scripts/.env` keeps working.
- **The report** delegates to `scripts/analyze_classifications.py`, and the
  rejoin to `scripts/zooni_to_toolbox_annot.py`, so the sheets and the rules
  each have one implementation rather than two to keep in step.

### Signing in to Zooniverse

Stages 5 and 6 are the two that talk to Zooniverse, and each carries the same
**Zooniverse account** card: username, password, project ID. Signing in on
either page signs in for both — the card holds no state of its own.

**Sign in and remember** checks the password with Zooniverse first and only
saves it if it is accepted, so a typo costs a retype now rather than the start
of a two-hour upload. The box is then cleared.

**The password goes to the Windows Credential Manager, not to a file.** Windows
encrypts it with the signed-in account's own key, so it is readable by you on
this machine and by nothing else. This matters more than it sounds: this
project's folder is inside OneDrive, so a password written into
`scripts/.env` — or into the app's own settings file — is synced to the cloud in
plain text. It is kept out of Git by `.gitignore`, which is not the same as
being private. `settings.json` holds the username and the project ID only, and
there is a test asserting the word "password" never appears in it.

The password box is never pre-filled, even once one is saved. A box that
renders the password puts it on screen for anyone walking past and into any
screen recording; empty means "unchanged", not "none". **Forget password**
removes it.

Three places can supply a password, and the status line always says which one
won, because an order nobody can see is what makes any order dangerous:

| | |
|---|---|
| The environment | `ZOONIVERSE_PASSWORD` exported for one run — most deliberate, so it wins |
| The credential store | What **Sign in and remember** saved |
| `scripts/.env`, `scripts/config.env` | Existing setups, and the scripts' own route |

The credential store beats the files so that signing in through the app takes
effect immediately, rather than being shadowed by a `config.env` holding the
password it was meant to replace.

Saving needs the `keyring` package. Without it the **Sign in** button is
disabled and says so, rather than appearing to work and forgetting between
runs — the app still reads `scripts/.env` in that case. `run_KelpQuest.bat`
checks for it on startup and installs it if an existing environment is missing
it.

The standalone scripts in `scripts/` still read `scripts/.env` directly; they
do not consult the credential store.

### One transect, several, or all of them

Stage 9's **Transect IDs** box takes a comma-separated list, and the workbook's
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

### If uploading and exporting refuse to start

The app checks whether `panoptes-client` can be imported *before* using it,
because on Windows it can crash the interpreter rather than raise: it pulls in
`python-magic`, which loads a native libmagic, and the plain wheel ships no
magic database. That is a segfault, so `try: import` cannot catch it and the
window would simply vanish the moment you pressed Upload.

The fix, once per environment:

```bash
pip install python-magic-bin
```

Everything except stages 5 and 6 works without it.

### Tests

```bash
python -m pytest tests/
```

Nothing in the suite needs Dropbox, a model checkpoint or a network — stills
and telemetry are synthesised.

---

## The command-line scripts

The original per-step scripts still work and are documented below. Use them for
a transect that already has Toolbox annotations you want to keep, which is the
one thing the app does not do.

### Full Workflow

```
CoralNet-Toolbox
    annotations.csv
        │
        ▼
 toolbox_to_subjects.py
        │  creates patch images + metadata.csv
        ▼
 import_subjects.py
        │  uploads to Zooniverse subject set
        ▼
   Zooniverse
   (volunteers classify)
        │
        ▼
 export_subjectset.py
     │  downloads classifications export for one subject set
        ▼
   exports/  *.csv
     │
     ▼
 analyze_classifications.py
     │  builds multi-sheet Excel summary report
     ▼
   reports/  *.xlsx
     │
     ▼
 zooni_to_toolbox_annot.py
     │  merges volunteer classifications back into Toolbox annotation files
     ▼
   toolbox_import.csv / toolbox_import_annotations.json
```

---

## Setup

Requires **Python 3.10+** 

### 1. Install dependencies

For the scripts:

```bash
pip install -r requirements.txt
```

For the desktop app as well (adds customtkinter, Pillow and ultralytics):

```bash
pip install -r requirements-app.txt
```

`run_KelpQuest.bat` does this for you into its own environment, and installs
the CPU build of PyTorch rather than the multi-gigabyte CUDA one.

### 2. Configure credentials

Copy the template and fill in your Zooniverse details:

```bash
cp scripts/config.example.env scripts/.env
```

Edit `scripts/.env`:

```
ZOONIVERSE_USERNAME=your_username
ZOONIVERSE_PASSWORD=your_password
ZOONIVERSE_PROJECT_ID=24397
```

> **Never commit `.env` to Git.** It is already listed in `.gitignore`.

---

## Scripts

### `toolbox_to_subjects.py` — Extract patches from CoralNet-Toolbox

Reads a `annotations.csv` exported from CoralNet-Toolbox and produces a folder of cropped patch images ready for Zooniverse, plus a `metadata.csv` for the import script.

Each output image is a larger crop centred on the annotation point with three overlays burned in:
- A **green rectangle** marking the original Toolbox patch boundary
- A **red crosshair** at the exact annotation centre point
- The **Toolbox model prediction label** as text

**Arguments**

| Argument | Required | Default | Description |
|---|---|---|---|
| `--annotations-csv` | ✅ | — | Path to `annotation.csv` from CoralNet-Toolbox |
| `--output-dir` | ✅ | — | Folder where patch images will be saved |
| `--metadata-csv` | ✅ | — | Output path for `metadata.csv` |
| `--scale` | | `4.5` | Crop size multiplier relative to Toolbox patch size |
| `--jpeg-quality` | | `100` | JPEG output quality (1–100) |
| `--dry-run` | | off | Validate inputs and count rows without writing files |

**Example**

```bash
# Standard run
python scripts/toolbox_to_subjects.py \
    --annotations-csv  /transects/T1/annotations.csv \
    --output-dir   /transects/T1/patches/ \
    --metadata-csv /transects/T1/patches/metadata.csv

# Larger crops and smaller file size
python scripts/toolbox_to_subjects.py \
    --annotations-csv  /transects/T1/annotations.csv \
    --output-dir   /transects/T1/patches/ \
    --metadata-csv /transects/T1/patches/metadata.csv \
    --scale 4 --jpeg-quality 80

# Check everything looks right before committing
python scripts/toolbox_to_subjects.py \
    --annotations-csv /transects/T1/annotations.csv \
    --output-dir  /transects/T1/patches/ \
    --metadata-csv /transects/T1/patches/metadata.csv \
    --dry-run
```

**Output files**

- `<output-dir>/<source_image>_r<row>_c<col>.jpg` — one image per annotation
- `<metadata-csv>` — columns: `filename`, `source_image`, `row`, `column`, `model_pred_code`, `model_pred_name`
- `toolbox_extract_log.txt` — run log

---

### `import_subjects.py` — Upload patches to Zooniverse

Reads the patch images and `metadata.csv` produced by the previous step and uploads them to a Zooniverse subject set. Keeps a local `upload_log.csv` so re-runs safely skip anything already uploaded.

**Arguments**

| Argument | Required | Default | Description |
|---|---|---|---|
| `--transect-id` | ✅ | — | Internal transect ID, e.g. `EBM_W25_T1` |
| `--image-dir` | ✅ | — | Folder containing patch images and `metadata.csv` |
| `--subject-set-name` | ✅ * | — | Name for a **new** subject set to create |
| `--subject-set-id` | ✅ * | — | ID of an **existing** subject set to add into |
| `--filename-column` | | `filename` | Column in `metadata.csv` that holds the image filename |
| `--upload-log` | | `<image-dir>/upload_log.csv` | CSV recording successfully uploaded subjects |
| `--fail-log` | | `<image-dir>/fail_log.csv` | CSV recording skipped or failed subjects |
| `--checkpoint-every` | | `100` | Flush subjects to the set every N uploads |
| `--sleep` | | `0.1` | Seconds between subject saves (reduces API pressure) |
| `--limit` | | — | Only process the first N rows (useful for testing) |
| `--check-server-duplicates` | | off | Check Zooniverse server for duplicates (slow) |
| `--skip-missing` | | on | Skip rows where the image file is not found |
| `--dry-run` | | off | List images with ✓/✗ MISSING without uploading |

\* Provide exactly one of `--subject-set-name` (creates new) or `--subject-set-id` (adds to existing).

**Example**

```bash
# New subject set
python scripts/import_subjects.py \
    --transect-id EBM_W25_T1 \
    --subject-set-name "2025_01_28_EBM_T1" \
    --image-dir /transects/T1/patches/

# Add to an existing subject set
python scripts/import_subjects.py \
    --transect-id EBM_W25_T1 \
    --subject-set-id 135009 \
    --image-dir /transects/T1/patches/

# Test with first 10 images only
python scripts/import_subjects.py \
    --transect-id  \
    --subject-set-name "Test" \
    --image-dir /transects/T1/patches/ \
    --limit 10 --dry-run
```

**After upload:** the script prints the Subject Set ID — record this in `tracker.xlsx`.

**Output files**

- `<image-dir>/upload_log.csv` — `subject_id`, `filename`, `source_id`, `transect_id`, `subject_set_id`, `uploaded_at`
- `<image-dir>/fail_log.csv` — skipped or failed rows with reason
- `import_log.txt` — run log

**Re-running safely:** if a run is interrupted, just run the same command again. The script reads `upload_log.csv` and skips anything already uploaded.

---

### `export_subjectset.py` — Export classifications for one subject set

Requests a classifications export for a single subject set and saves the CSV to the path you choose.

Current script behavior uses a GUI form for inputs.

**GUI inputs**

- Subject set ID (required)
- Save CSV path (required)

**Example**

```bash
python scripts/export_subjectset.py
```

**Output files**

- CSV at the path selected in the GUI (subject set classifications export)

After export: add a row to the **Export Log** sheet in `tracker.xlsx` and set the transect status to `Complete`.

---

### `analyze_classifications.py` — Build an Excel summary report

Reads a raw or flattened Zooniverse classification export CSV and produces a formatted multi-sheet Excel report (overview, transect completion, workflow summary, subject summary, user summary, answer breakdown, source image summary, and time stats).

Current script behavior uses a GUI form for inputs.

**GUI inputs**

- Export CSV (required)
- Output folder
- Optional transect ID filter — **use this.** The multiple-choice and expert
  subject sets are shared by the whole project, so an export of them carries
  every transect's subjects. Without the filter a report meant for one
  transect summarises all of them.
- Optional workflow ID filter
- Optional source image filter
- Optional date range

**Output files**

- `reports/classification_report_<timestamp>.xlsx` (filename includes selected filters)

Use this as the analysis step after running `export_subjectset.py`.

---

### `zooni_to_toolbox_annot.py` — Merge Zooniverse classifications back into Toolbox

Reads the raw Zooniverse classifications export alongside a CoralNet-Toolbox `annotation.csv` (and optionally the Toolbox annotation JSON) and writes updated annotation files with labels and verification status assigned from the volunteer and expert votes.

Launches a GUI — no command-line arguments required. The GUI remembers the last-used file paths between runs.

**GUI inputs**

| Field | Required | Description |
|---|---|---|
| Toolbox annotation.csv | ✅ | Exported from CoralNet-Toolbox |
| Zooniverse export CSV | ✅ | Full classifications export downloaded from Zooniverse |
| Labelset JSON | ✅ | Toolbox labelset JSON (list of label objects with `short_label_code` / `long_label_code`) |
| Toolbox annotation JSON | | Optional — if provided, an updated annotation JSON is also written |
| Output directory | ✅ | Folder where output files will be saved |
| Workflows to include | ✅ | Checkboxes for each of the four workflows (all on by default) |

**Workflows**

| ID | Name | Type |
|---|---|---|
| 30787 | Yes/No | Crowd confirm/deny |
| 31534 | Yes/No Expert | Expert confirm/deny |
| 30752 | Multi-choice | Crowd species classification |
| 31535 | Multi-choice Expert | Expert species classification |

**Label determination rules**

All points start as `Label = "Review"`, `Verified = FALSE`. Rules are applied in priority order — the first rule that fires wins.

1. **Multi expert consensus** (workflow 31535)
   Threshold: n ≥ 1 classification, top label agreement ≥ 67%
   → Label mapped from labelset. `Verified = TRUE`.
   A single expert classification is sufficient.

2. **Multi crowd consensus** (workflow 30752)
   Threshold: n ≥ 3 classifications, top label agreement ≥ 67%
   → Label mapped from labelset. `Verified = TRUE`.
   Expert result (step 1) takes precedence if both reached consensus.
   Both steps 1–2 override an expert yes/no denial.

   *Label mapping for steps 1–2:*
   - Zooniverse choice text is cleaned: image markdown (`![img](url) Label`) is reduced to the trailing text; if no text follows the image, the alt text is used instead.
   - Cleaned text is looked up in the labelset JSON, then in a built-in expansions table (common alt-text shortcuts → short label codes).
   - Ambiguous or project-specific mappings can be added to `manual_overrides` in `main()`.
   - If the label cannot be mapped → `Review`, `Verified = FALSE`, `zoon_status = multi_consensus_unmapped` (reported in `unmapped_multi_consensus_labels.csv`).
   - If the consensus label is a known "not sure" response (e.g. `"Not sure (needs expert review)"`) → `Review`, `Verified = FALSE`, `zoon_status = voted_review`.

3. **Expert yes/no confirmed** (workflow 31534)
   Threshold: n ≥ 1 classification, ≥ 75% voted Yes
   → Original Toolbox label kept unchanged. `Verified = TRUE`.
   Only applies when no multi consensus exists.

4. **Crowd yes/no confirmed** (workflow 30787)
   Threshold: n ≥ 5 classifications, ≥ 75% voted Yes
   → Original Toolbox label kept unchanged. `Verified = TRUE`.
   Only applies when no multi consensus exists AND expert did not deny.

5. **Review (fallback)**
   Point remains `Label = "Review"`, `Verified = FALSE` if:
   - Expert denied (≥ 75% voted No, n ≥ 1), or
   - Crowd denied (≥ 75% voted No, n ≥ 5), or
   - Insufficient votes in all workflows, or
   - Multi consensus label could not be mapped to the labelset, or
   - Multi consensus label is a known "not sure" response.

**Output files**

| File | Description |
|---|---|
| `toolbox_import.csv` | Updated annotation CSV ready to import into CoralNet-Toolbox |
| `toolbox_import_annotations.json` | Updated annotation JSON (only if input JSON was provided) |
| `qaqc_classifications.csv` | Full QA/QC report with vote counts, agreement, status, and review reasons for every point |
| `unmapped_multi_consensus_labels.csv` | Labels that reached multi consensus but could not be mapped to the labelset — add these to `expansions` or `manual_overrides` in the script |

**Adding new label mappings**

If the unmapped labels report shows labels that should map to a known Toolbox code, add them to the `expansions` dict inside `map_to_toolbox_codes()`. Keys must be the normalized form of the cleaned label text (lowercase, spaces and punctuation replaced by underscores):

```python
expansions = {
    "brown_algae": "BR_sarg",   # "![img](url) Brown algae" → BR_sarg
    "silt":        "SU_silt",   # "![img](url) Silt"        → SU_silt
    # ...
}
```

For labels that should always map to `"Review"` (e.g. volunteer "not sure" options), add them to `manual_overrides` in `main()`:

```python
manual_overrides: dict = {
    "Not sure (needs expert review)": ("Review", "Review"),
}
```

---

## Tracking Spreadsheet (`tracker.xlsx`)

| Sheet | Purpose |
|---|---|
| **Subject Set Tracker** | One row per transect — subject set name & ID, image counts, upload/export dates, script versions, status |
| **Script Version Log** | Every script version with Git commit/tag reference |
| **Export Log** | Every classification export download |
| **Summary Dashboard** | Auto-calculated totals and status breakdown |

### Finding your Subject Set ID

After a subject set is created, the ID appears in the Zooniverse URL:

```
https://www.zooniverse.org/lab/24397/subject-sets/135054
                                                   ^^^^^^
                                             Subject Set ID
```

### Status values

| Status | Meaning |
|---|---|
| `Not Uploaded` | Images exist locally, not yet sent to Zooniverse |
| `Uploaded` | Images uploaded, subject set active |
| `In Progress` | Being classified by volunteers |
| `Awaiting Export` | Classification complete, export not yet downloaded |
| `Complete` | Exported and saved |
| `On Hold` | Paused |

