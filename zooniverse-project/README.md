# Zooniverse Kelp Quest Project

Everything for our Zooniverse citizen science project: scatter annotation points
over a transect's stills, cut a patch around each one, let our classifier label
it, ask volunteers whether they agree, and decide the final label from their
votes.

**[KelpQuest](#start-the-app) is the way in.** Double-click `run_KelpQuest.bat`.
The [command-line scripts](docs/command-line-scripts.md) still work and are for
the one thing the app does not do: a transect that already has CoralNet-Toolbox
annotations you want to keep.

---

## Start the app

Double-click **`run_KelpQuest.bat`**. The first run builds a private Python
environment in `%LOCALAPPDATA%\KelpQuest` and installs what it needs, which
takes several minutes; after that it starts straight away.

From an environment that already has the dependencies:

```bash
python -m kelpquest
```

One window: **Start here** and six stages down the left with the extra tools
below them, the selected page's settings in the middle, and one shared log and
progress bar along the bottom. Finishing a stage fills in the next stage's
inputs and moves the selection there, so paths are never retyped.

## The six stages

```
                   · Start here          what the app does, and the words it uses

  transect CSV ────┐
                   ▼
transect folder ─► 1 · Choose the transect    scan; identity from the telemetry
                   │
                   ▼
                   2 · Cut and classify   50 points a still, 224 px patch, 1008 px crop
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
                   · Re-score the patches   re-run the model without re-cutting
                   · Build the report       multi-sheet Excel summary
                   · Check a volunteer      one person's answers vs. everyone else's
                   · Check the training set everyone's score on the known-answer patches
                   · Retire in Zooniverse   take settled patches out of the queue
                   · Percent cover          the finished points as cover per image
```

Every stage runs on its own, so a step can be redone without redoing the
transect. The extra tools read an export but are not steps on the way to one —
nothing hands work to them and they hand work to nothing.

## Six things to know before your first run

1. **"Check only" is ticked every time the app opens**, and again after each
   stage advances. A check reports what *would* happen and writes nothing. One
   stage writes thousands of JPEGs and another creates subjects volunteers
   immediately start work on, so the first click on a new set of paths is always
   the safe one. → [the check toggle](docs/the-app.md#the-check-toggle)

2. **Point step 1 at the transect CSV.** "Find it for me" looks for it under the
   flight folder. It supplies the site, date, transect number and the per-still
   depth and position; without it those fall back to the folder names and no
   telemetry columns are written. →
   [the transect and its identity](docs/transect-and-telemetry.md)

3. **Step 5 takes a *list* of subject sets, not one.** A subject moves between
   sets as it is classified, so exporting only the set a transect was uploaded
   into makes every subject that has moved on look like one nobody has
   classified. **List the project's sets** fetches them.
   → [downloading the answers](docs/exports.md)

4. **Record the Subject Set ID.** It is shown on the Upload page after a run and
   goes in [`tracker.xlsx`](docs/tracker.md).

5. **Stopping is safe, and an interrupted upload resumes.** The sheets are
   written for the patches actually cut, and every subject created is in
   `upload_log.csv`, so a re-run skips it.

6. **Your Zooniverse password goes to the Windows Credential Manager, not to a
   file.** This project's folder is inside OneDrive, so a password in
   `scripts/.env` is synced to the cloud in plain text.
   → [signing in](docs/the-app.md#signing-in-to-zooniverse)

## Settings that matter

| Setting | Default | Why |
|---|---|---|
| Points per image | 50 | matches the finalized 2024–2025 transects |
| Patch size | 224 px | what the classifier was trained on |
| Edge margin | 224 px | no point lands within this of the frame edge — but see below: the crop usually needs more |
| Seed | 42 | the same seed on the same transect gives the same points |
| Crop scale | 4.5 | a 1008 px crop around a 224 px patch — 392 px of surrounding photo on each side |
| Label the patches as they are cut | on | cutting and labelling both need the still decoded, so doing both encodes each patch once instead of twice |
| Weights | — | `best.pt` from a run in `classification_model` |
| Labelset | shared Dropbox copy | turns a short code into a long label |

## Setup

Requires **Python 3.10+**. `run_KelpQuest.bat` does all of this for you into its
own environment, and installs the CPU build of PyTorch rather than the
multi-gigabyte CUDA one. To do it by hand:

```bash
pip install -r requirements.txt      # the scripts
pip install -r requirements-app.txt  # the desktop app as well
```

Stages 4 and 5 also need `python-magic-bin` on Windows —
[why](docs/the-app.md#if-uploading-and-exporting-refuse-to-start).

Credentials are typed into the app. For the standalone scripts, copy
`scripts/config.example.env` to `scripts/.env` and fill in
`ZOONIVERSE_USERNAME`, `ZOONIVERSE_PASSWORD` and `ZOONIVERSE_PROJECT_ID`.
**Never commit `.env`** — it is already in `.gitignore`.

## Tests

```bash
python -m pytest tests/
```

Nothing in the suite needs Dropbox, a model checkpoint or a network — stills
and telemetry are synthesised.

---

## More detail

The [`docs/`](docs/) folder has the long version of every stage — what it
actually does, and why it does it that way.

| Page | |
| --- | --- |
| [How the app is put together, and why](docs/the-app.md) | the stages, the check toggle, signing in |
| [The transect, its identity, and what a run writes](docs/transect-and-telemetry.md) | the telemetry join, and every output file |
| [Downloading the answers](docs/exports.md) | several subject sets, duplicate votes, reusing an export |
| [Deciding the final labels](docs/final-labels.md) | the vote rules, and where every point stands |
| [The Excel report](docs/report.md) | reading the workbook, and what it cannot know |
| [Leaving a volunteer out](docs/leaving-a-volunteer-out.md) | the **Volunteers to leave out** box |
| [Check a volunteer](docs/check-a-volunteer.md) | one person against the crowd |
| [Check the training set](docs/training-set.md) | the known-answer subjects |
| [Retire in Zooniverse](docs/retire.md) | taking settled patches out of the queue |
| [Percent cover](docs/percent-cover.md) | the finished points as cover per image, with telemetry |
| [The command-line scripts](docs/command-line-scripts.md) | the original per-step tools |
| [Tracking spreadsheet](docs/tracker.md) | `tracker.xlsx` |

## Repository structure

```
zooniverse-project/
├── README.md
├── docs/                      ← the long version of everything above
├── tracker.xlsx               ← master tracking spreadsheet
├── run_KelpQuest.bat          ← double-click to start the desktop app
├── launch.py                  ← PyInstaller entry shim
├── kelpquest/                 ← the desktop app
│   ├── discovery.py           ← read a transect folder
│   ├── telemetry.py           ← the transect CSV: identity + per-still depth
│   ├── sampling.py            ← scatter annotation points
│   ├── patches.py             ← cut and draw the patch images
│   ├── classify.py            ← run our YOLO classifier
│   ├── metadata.py            ← write the Toolbox, Zooniverse and joined sheets
│   ├── zooniverse.py          ← create subjects
│   ├── export.py              ← download the classifications
│   ├── report.py              ← the Excel summary
│   ├── queues.py              ← what is still queued, as against what the export sees
│   ├── rejoin.py              ← the label rules, back onto Toolbox
│   ├── volunteers.py          ← check one volunteer against the rest
│   ├── training.py            ← how everyone does on the known-answer subjects
│   ├── retire.py              ← retire settled subjects on Zooniverse
│   ├── percent_cover.py       ← the finished points as cover per image
│   ├── pipeline.py            ← the stages, the tools, and their contract
│   └── gui/                   ← window, stage rail and panels
├── scripts/                   ← the original command-line tools
├── tests/
└── exports/                   ← downloaded classification CSVs (git-ignored)
```

