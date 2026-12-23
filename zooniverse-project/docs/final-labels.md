[← All documentation](README.md)

# Deciding the final labels

What step 6 does: the vote rules, where every annotation point
stands, and what to do about a consensus the labelset cannot name.

## Where every point stands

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

## The rules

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
see [Leaving a volunteer out](leaving-a-volunteer-out.md). It goes further here
than it does there: the report only changes numbers, while this changes the
label that travels to Toolbox and into the percent cover, so every output is
renamed when it is used.

## Labels the labelset could not name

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
