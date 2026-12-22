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
│   ├── telemetry.py                    ← the UTC transect CSV: identity + per-still depth
│   ├── sampling.py                     ← scatter annotation points
│   ├── patches.py                      ← cut and draw the patch images
│   ├── classify.py                     ← run our YOLO classifier
│   ├── metadata.py                     ← write the Toolbox, Zooniverse and joined sheets
│   ├── zooniverse.py                   ← create subjects
│   ├── export.py                       ← download the classifications
│   ├── report.py                       ← the Excel summary
│   ├── queues.py                       ← what is still queued, as against what the export sees
│   ├── rejoin.py                       ← the label rules, back onto Toolbox
│   ├── volunteers.py                   ← check one volunteer against the rest
│   ├── training.py                     ← how everyone does on the known-answer subjects
│   ├── retire.py                       ← retire settled subjects on Zooniverse
│   ├── pipeline.py                     ← the seven stages, the tools, and their contract
│   └── gui/                            ← window, stage rail and panels
├── scripts/                            ← the original command-line tools
│   ├── toolbox_to_subjects.py          ← extract patches from Toolbox annotations
│   ├── import_subjects.py              ← upload patches to Zooniverse
│   ├── export_subjectset.py            ← export classifications for one subject set
│   ├── analyze_classifications.py      ← generate Excel summary report
│   ├── review_volunteer.py             ← check one volunteer's answers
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

**Start here**, then six stages down the left and the extra tools below
them; the selected page's settings in the middle; one shared log and progress
bar along the bottom. Finishing a stage fills in the next stage's inputs and
moves the selection there, so paths are never retyped.

```
                   · Start here          what the app does, and the words it uses

UTC transect CSV ──┐
                   ▼
transect folder ─► 1 · Choose the transect    scan; identity from the telemetry
                   │
                   ▼
                   2 · Cut and classify   50 points a still, 224 px patch, 784 px crop
                   │                      our YOLO model labels each one as it is cut
                   ▼
                   3 · Write the sheets   Toolbox sheet · metadata.csv · telemetry join
                   │
                   ▼
                   4 · Upload to Zooniverse   one subject per patch, resumable
                   │
                   ▼       (volunteers classify; subjects move between sets)
                   5 · Download the answers    every set they passed through
                   │
                   ▼
                   6 · Decide the final labels  the vote rules + where each point stands

                   EXTRA TOOLS
                   · Re-score the patches re-run the model without re-cutting
                   · Build the report     multi-sheet Excel summary
                   · Check a volunteer    one person's answers vs. everyone else's
                   · Retire in Zooniverse take settled patches out of the queue
```

### Cutting and classifying are one step

They were two, and the split cost something every time: a patch and its label
both need the same photo decoded, and a photo is 4,600 px square — decoding one
costs thousands of times what the crops taken from it cost. So step 2 always
had a **Classify in the same pass** tick, on by default, and the real behaviour
was already fused.

The seam leaked, too. Ticking that box silently completed step 3, so the rail
showed a stage nothing had visibly done, and the window carried two
differently-named pages doing one job — a *Classification* card on step 2 and
a *Run the model* page after it.

They are now one step. The model's settings live on it, and **Label the patches
as they are cut** can be unticked if there is no model yet — the patches then
go out unlabelled and say so.

The one job the old step 3 did that cutting cannot is running the model again
over patches that are **already cut**, with different weights, without
re-cutting or renumbering them. That is something you reach for, not something
a transect passes through, so it is now the **Re-score the patches** tool. The
code behind it is unchanged.

That tool also carries the **Redraw each patch image with its new label** tick,
which is where it belongs: on the cutting step the images are always written,
because that step is what creates them. Leave it ticked unless the patches are
staying on this machine — unticked, the spreadsheets carry the new label while
the patch images still show the old one, and the image is what a volunteer is
actually asked to agree with.

The stages used to be named after what their code does — *Transect folder*,
*Classify patches*, *Write metadata*, *Rejoin to Toolbox*. Those were precise and told a
newcomer nothing: the one page where a transect actually finishes was the one
whose name said least about it. They now say what the step is **for**, and the
project's own words for the artefacts — patches, subjects, subject sets,
Toolbox — are defined on **Start here** instead of assumed.

Every stage runs on its own, so a step can be redone without redoing the
transect — re-classify with different weights, or rewrite a sheet after
correcting the site name.

Under the seven stages sit the **extra tools**: pages that read an export but
are not steps on the way to one. They are unnumbered and carry no tick, because
nothing hands work to them and they hand work to nothing.

The report is one of them. Rejoin is where a transect finishes — that is the
stage that writes the Toolbox import and decides where every point stands. A
report summarises an export over any transect or all of them, whenever somebody
wants to know how the project is going, and it changes nothing; counting it as
a stage made a transect look unfinished until a workbook had been built for it.

Two of the three only read. **Retire in Zooniverse** is the exception, and the
only page besides Upload that changes anything off this machine — see below.

### Start here

The first page the app opens on, and the only one that runs nothing. It says
what KelpQuest is for, draws the arc from a photograph to a label, defines the
nine words every other page assumes, and states the two habits that hold
everywhere: nothing happens until you press the button, and every page will
check before it changes anything.

It exists because the app could not previously be understood from the inside.
Someone opening it met a folder picker and a vocabulary — patches, subjects,
subject sets, retirement — that was defined nowhere in the window.

### Every page says what it does in one line

The pages explain themselves, and that is most of why the app can be trusted:
each number shows its consequence, and each step says what it cannot undo. But
the explanations had grown to three or four sentences standing between the
reader and the first control, which is read by nobody — so the detail was
costing the very clarity it was written for.

Each page now leads with a single line saying what it does. The reasoning sits
behind a **▸ Why this step matters** heading, shut by default: one click away
for whoever wants it, out of the way of whoever already knows. Every page is
meant to make sense without ever opening one.

### The check toggle

**"Check only" is ticked every time the app opens, and again after each stage
advances.** A check reports what *would* happen and writes nothing: how many
patches would be cut, which sheets would be written, what would be uploaded,
how big the subject set is. One stage writes thousands of JPEGs and another
creates subjects volunteers immediately start work on, so the first click on a
new set of paths is always the safe one. Untick it and the app names what it is
about to do before doing it.

Choosing the transect only ever reads, so it has no check box. The wording is
the same on every page — *Check only — change nothing* — rather than six
variations on the idea, so the tick means one thing wherever you meet it.

### Telemetry does the identity work

Point the Transect page at the UTC transect CSV for the transect — "Find it for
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

Step 5, *Download the answers*, therefore takes a list of subject set IDs. **List the project's sets**
fetches them with names and subject counts, because which sets hold a
transect's subjects is not knowable from the upload log. It writes one CSV per
set plus a combined one, deduplicated on `classification_id` — a subject that
belongs to two sets comes back in both exports, and counting its votes twice
would push points over thresholds they had not earned.

`classification_id` is Zooniverse's id for one act of classifying, so what the
combine step drops is **literally the same record arriving twice**, not two
similar ones. In particular it does *not* drop one person voting twice on the
same subject: those are two separate classifications with two ids, and both are
kept and both count toward the thresholds.

That case is rare but real. On the December multi-choice export, 849
(subject, named person) pairs carried more than one vote — 1,504 extra votes
out of 142,613, from 187 people, with one person reaching 17 votes on a single
subject. Collapsing each person to one vote per subject moves the multi-choice
verdict for 14 subjects out of 17,547: four lose consensus, ten gain it, and
none changes which label won. So it is worth knowing about and not worth
correcting for. Anonymous rows are left out of that calculation on purpose —
`not-logged-in-<hash>` is an IP hash, so two rows sharing one can be two
different people, and collapsing them would be the bigger error.

### Don't download the same 200 MB twice

The multiple-choice and expert sets are shared by the whole project, so working
through transects one at a time **their exports are the same file every time**
— and the multiple-choice one runs to a couple of hundred megabytes that
Zooniverse takes minutes to build. Only the transect's own yes/no set is
genuinely new.

Tick **Reuse exports already in the folder** and a set whose export is already
there is taken from disk; the rest are generated. The combine still runs across
the mixture, so step 6 gets the same complete combined CSV either way.

A set is matched to a file by `export_log.csv`, which step 5 writes as it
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
step 6 reads, and the panel flags it when the stored name no longer matches
the transect step 1 (Choose the transect) is pointed at.

### Where every point stands

Step 6, *Decide the final labels*, applies the vote rules and then answers the question the rules do not:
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

Adding the multiple-choice and expert sets to step 5 moves a large share of
those 2,244 into Verified or Needs Toolbox — they are not waiting, they are
waiting *somewhere that export could not see*.

### The rules

Step 6 does not decide labels itself. It calls `link_annotations` in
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

Volunteers can be left out of the vote rules here as well as in the report —
see [Leaving a volunteer out](#leaving-a-volunteer-out). It goes further here
than it does there: the report only changes numbers, while this changes the
label that travels to Toolbox and into the percent cover, so every output is
renamed when it is used.

### Labels the labelset could not name

Sometimes the volunteers agree and the point still will not resolve, because
their answer is not a labelset code. A Zooniverse choice is written to be read
on a button — `Wood`, `Sugar`, `5-rib` — while the labelset calls those
`SU_wood`, `KE_sugar`, `KE_5rib`. An **expansions table** maps one to the
other, and a choice it does not cover comes back as
`zoon_status = multi_consensus_unmapped` and `Label = Review`.

Step 6 lists those on the page, one row each with its point count and a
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
| Edge margin | 224 px | one patch width, so the patch is always wholly inside the frame |
| Seed | 42 | the same seed on the same transect gives the same points |
| Crop scale | 4.5 | a 1008 px crop around a 224 px patch — 392 px of surrounding photo on each side |
| Classify in the same pass | on | cutting and classifying both need the still decoded, so doing both encodes each patch once instead of twice |
| Weights | — | `best.pt` from a run in `classification_model` |
| Labelset | shared Dropbox copy | turns a short code into a long label |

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

### Where a subject was classified, and what each stage said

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

### What "retired" means in the workbook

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

### Still queued on Zooniverse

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

### Is the whole pipeline in the file?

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

### Leaving a volunteer out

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

### Can the classifications just be removed from Zooniverse?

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

## Check a volunteer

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

### Their own vote is taken out first

On a patch retired at five votes a volunteer is a fifth of the consensus they
would otherwise be measured against, so somebody who simply agrees with
everybody would score as right by definition. Every row carries how many of the
*others* voted and how much they agreed, so a solid reference can be told from
a thin one.

Where a patch went through expert review, the expert's answer is the reference
and the crowd is ignored — including when the crowd disagrees with it, which is
the thing being measured rather than the measure.

### Read the rate against the other volunteers, not against 100%

An agreement rate on its own says very little: 73% is good on patches everybody
finds hard and poor on obvious ones. So every volunteer who worked on the same
subjects is scored the same way, and the **How they compare** sheet ranks them.
The summary says where this one sits and what the typical rate is. On the
multiple-choice workflow the median volunteer agrees with the reference on
roughly a quarter of patches, which is worth knowing before reading anybody's
50% as a problem.

### Group level is the fairer read of multiple choice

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

### What comes out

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

## Check the training set

The volunteer check scores one person against the crowd, because on an ordinary
patch the crowd is the only reference there is. **Training subjects** are the
exception: their answer was decided before anybody saw them. Zooniverse salts
them into the Yes/No queue, tells the volunteer there and then whether they got
it right, and in this project's export there are 12,028 such answers on 633
subjects by 749 volunteers.

That makes them the only place where a volunteer can be marked rather than
compared. This page does the marking, and answers three things:

* **Is a volunteer reliable?** Their score against a known answer, owing nothing
  to what anybody else said.
* **Is a training subject sound?** A patch most people get wrong is likelier to
  be labelled wrong itself than to have defeated three hundred people.
* **Are volunteers learning?** Accuracy by how many training subjects they have
  already seen — the thing a training set exists for, and the only measure of it
  anywhere in the project.

Point it at a **project export**, or at the export of a set the training
subjects are in. A per-transect export will have none: the training subjects
live in their own set (138298), and the per-set exports of the transect sets
contain nothing with feedback metadata at all.

### The answer is "Yes" — but that is read, not assumed

Each training subject carries its answer key in hidden metadata, which the
export keeps:

```
'#training_subject':          'true'
'#feedback_1_id':             '1'
'#feedback_1_answer':         '0'
'#feedback_1_successMessage': 'You got it!'
'#feedback_1_failureMessage': "Not quite... but don't give up!"
```

`#feedback_1_answer` is **an index into the task's answers, not the answer's
words** — `'0'`, not `'Yes'`. Nothing in the export maps one to the other, so
taking `0` to mean "Yes" would be a guess, and a guess in the wrong direction
marks every volunteer wrong at once.

So the mapping is read off the data instead. Zooniverse writes its own verdict
into most classifications, and every answer it marked a success says what the
text at that index is:

```json
{"id": "1", "answer": "0", "success": true, "strategy": "singleAnswerQuestion"}
```

On this export that recovers `task T0, rule 1, index 0 = "Yes"` — in the public
Yes/No workflow and the expert one alike — from 8,824 classifications, with no
contradiction anywhere in them:

| Answer given | Marked a success | Marked a failure |
| --- | --- | --- |
| `Yes` | 7,361 | 0 |
| `No / Not sure` | 0 | 1,463 |

**So yes, the correct answer is "Yes".** Confirmed from the project's own
classifications rather than from the configuration or the help pages.

### A quarter of the answers carry no verdict

3,173 of the 11,975 public Yes/No training answers have an empty `feedback`
object. That is not a date range and not a workflow version — every one of them
is version 2.1, spread across all four months. They are the classifications
whose `source` and `classifier_version` are unset too: a different client, which
recorded the answer but not the verdict. The volunteer was most likely never
shown whether they were right.

Those are scored with the key recovered above. Where a recorded verdict and the
key both exist they agree on **all 8,824 rows**, so applying it to the remaining
3,184 is reading the same rule, not substituting a different one.

Where no verdict was ever recorded for a task, nothing is assumed. Those answers
are left as *Not scored* and the summary says how many and in which workflow —
on this export, the 20 answers given to training subjects that strayed into the
Multiple Choice workflow, where a Yes/No answer key means nothing and the
volunteer got no feedback either.

### What comes out

| Sheet | What it answers |
| --- | --- |
| Summary | The headline in sentences, the answer key and where it came from, and what the numbers cannot tell you |
| Each volunteer | One row each: seen, answered, correct, accuracy — weakest first, among those with enough to judge |
| Each training subject | One row each, the ones most people get wrong at the top, flagged for checking |
| Are they learning | Accuracy by how many training subjects somebody had already seen |
| Every answer | One row per answer, with the correct one beside it and where the verdict came from |
| Wrong answers | Just those |

The full table also goes out as a CSV beside the workbook.

### Reading the two rates honestly

**A rate under five answers is withheld, not printed.** One wrong out of two is
50% and means nothing; 287 of the 741 volunteers with any scored answer are in
that position. They are still listed, with the accuracy cell left blank — blank
as a number, so the column still sorts.

**The learning curve is part selection.** It rises, on this export, from 75% on
somebody's first training subject to 86% by their twenty-sixth:

| Training subject | Volunteers | Answers | Accuracy |
| --- | --- | --- | --- |
| 1st | 741 | 741 | 75% |
| 2nd | 622 | 622 | 74% |
| 3rd | 549 | 549 | 80% |
| 4th–5th | 497 | 951 | 79% |
| 6th–10th | 414 | 1,787 | 81% |
| 11th–25th | 285 | 2,610 | 82% |
| 26th or later | 81 | 4,748 | 86% |

Read the headcount beside it. It falls from 741 to 81, because only the
volunteers who kept going reach the later buckets, and they were likely the
better ones to begin with. Some of the rise is teaching and some of it is who
stayed, and these columns cannot separate the two.

### The training subjects worth checking

18 training subjects are answered the *other* way by more than half of at least
ten people. The worst is answered "No / Not sure" by 14 of 18 — and the answer
key says "Yes".

A patch that most volunteers call wrong is more likely to be labelled wrong than
to have defeated all of them, and a training subject with a wrong answer teaches
the wrong lesson twice: it marks correct volunteers wrong, and it tells them so
at the moment they are most likely to believe it. They sort to the top of **Each
training subject** with the filename, so they can be looked at.

Ranking on the share wrong alone would bury them: a subject one person got wrong
once is also "100% wrong", and there are enough of those to fill the screen
above the rows that matter. Suspect subjects sort first, and only then by how
badly they went.

### Naming the subject set is optional

Training subjects are found by their **metadata**, not by their set — the export
does not record set membership at all, and the metadata is the better test
anyway: it keeps working when a training subject is linked to a second set, and
it finds one that was never in the set you thought it was in.

Ticking **Ask which training subjects nobody has been shown yet** adds the one
thing the export cannot know. A training subject nobody has met has no
classifications, so it leaves no rows, and from the file alone that is
indistinguishable from a subject which is not in the set. Naming set 138298
lists it from Zooniverse and says how many of its subjects have never been
shown to anybody. It is the only part of this page that signs in, and it is off
until asked for.

## Retire in Zooniverse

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

### Retirement belongs to a workflow

Not to a subject. A subject passes through several workflows in its life, and
`Workflow.retire_subjects` is a workflow method — retiring in the wrong one
does nothing at all, silently. The two export modes read the workflow out of
the data, which is the one the subject is still live in. The two manual modes
cannot know it, so they ask, and refuse to run without it.

### Before anything is sent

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

### On a very large export

The two export modes flatten the whole CSV, the same way the report does: a
257 MB export measured 5 seconds and 515 MB of memory, so the 1.7 GB project
export wants a few GB. Narrowing to a transect does not help with that — the
filter is applied after the flatten, deliberately, because consensus has to be
counted over every vote before anything is filtered out. For the whole project
at once, prefer the subject-set mode, or work from a per-transect export.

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
- Optional **Leave out volunteers** — comma-separated user names, dropped
  before consensus is computed. See
  [Leaving a volunteer out](#leaving-a-volunteer-out); the app's report page
  is the friendlier way in.

**Output files**

- `reports/classification_report_<timestamp>.xlsx` (filename includes selected filters)

Use this as the analysis step after running `export_subjectset.py`.

---

### `review_volunteer.py` — Check one volunteer's answers

```bash
# who is in the export, busiest first
python scripts/review_volunteer.py --export exports/....csv --list

# review one of them
python scripts/review_volunteer.py --export exports/....csv --user reidtosa

# see what it would write, without writing it
python scripts/review_volunteer.py --export ... --user ... --check
```

Writes a six-sheet workbook and a CSV of every classification they made, to a
`reports` folder beside the export unless `--out` says otherwise. The same
review the app runs under **Extra tools** — both call `kelpquest.volunteers`,
so the two cannot drift apart. Thresholds and workflow groupings come from
`analyze_classifications.py`, so "consensus" means the same thing here, in the
report and in the Toolbox rejoin.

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
   Expert result (rule 1) takes precedence if both reached consensus.
   Both rules 1–2 override an expert yes/no denial.

   *Label mapping for rules 1–2:*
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

