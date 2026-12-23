[← All documentation](README.md)

# The transect, its identity, and what a run writes

Where the site, date and transect number come from, and every file
steps 2 and 3 leave in the output folder.

## Telemetry does the identity work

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

## The transect ID

You give the **prefix** — the site and season, `EBM_W25` — and the transect
number is appended, giving `EBM_W25_T6`. The prefix comes from the telemetry
CSV when there is one; type it once otherwise. It is asked for as two halves on
purpose: a single free-text field is how transect 6's stills end up uploaded
under transect 1's identity.

## What a run writes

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

## The edge margin, and why points sit further in than 224 px

Two things have to clear the frame edge, and the larger decides where the
nearest point may sit:

- **the margin** — no point within 224 px of the edge;
- **the crop** the volunteer sees, 224 × 4.5 = **1,008 px**, which has to fit
  inside the frame whole, so its centre is at least **504 px** in.

At our settings the crop wins, so the real inset is 504, not 224. The Cut
patches page says so next to the margin box, and the cutting step logs it.

**The inset is applied before the points are drawn, not after.** It used to
sample against the margin alone and then slide any crop that overhung back
inside the frame. That kept every crop square, but it moved the point
off the middle — so the green box the volunteer is judging sat in a corner
with context on only two sides. On a 4606 × 4030 still that was **17% of
patches, off centre by up to 167 px**. Now the safe area is worked out first
and the sample is uniform over it, so no correction is ever needed and the box
is always in the middle.

The sliding code is still there for a still too small for the inset, but it
records that it fired and the cutting step warns with a count, rather than handing over
an off-centre box silently.

A wider crop costs upload: at quality 100 a 1,008 px subject is about 537 KB
against 328 KB at 3.5, so a 2,800-point transect goes from roughly 0.9 GB to
1.4 GB.

> **Re-cutting a transect moves its points.** The sampling area changed, so
> the same seed now draws different coordinates. Already-uploaded subjects are
> unaffected — they are keyed on their filenames in `upload_log.csv` — but a
> transect re-cut from scratch will not match patches cut before this change.
