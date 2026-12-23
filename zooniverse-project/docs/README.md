# Documentation

The [main README](../README.md) is the short version: how to start the app, the
six stages, and the handful of things you have to know to run one. These pages
are the long version — what each stage actually does, and why it does it that
way.

| Page | What it covers |
| --- | --- |
| [How the app is put together, and why](the-app.md) | Why the stages are the stages, what "Check only" guarantees, where the Zooniverse password is kept, and the one install that stages 4–5 need |
| [The transect, its identity, and what a run writes](transect-and-telemetry.md) | Where the site, date and transect number come from, the transect-CSV join, and every file the output folder ends up with |
| [Downloading the answers](exports.md) | Why step 5 takes a list of subject sets, how duplicate votes are handled, and what reusing an export on disk costs |
| [Deciding the final labels](final-labels.md) | The vote rules, the four buckets every annotation point lands in, and mapping a consensus the labelset cannot name |
| [The Excel report](report.md) | The per-stage columns, ties, what "retired" means in the workbook, and the two gaps the export cannot fill |
| [Leaving a volunteer out](leaving-a-volunteer-out.md) | The **Volunteers to leave out** box, what it changes, and why the classifications cannot be removed from Zooniverse |
| [Check a volunteer](check-a-volunteer.md) | Scoring one person against the crowd, and how to read the rate honestly |
| [Check the training set](training-set.md) | The known-answer subjects: scoring volunteers against a real answer key, and finding training subjects that are themselves wrong |
| [Retire in Zooniverse](retire.md) | Taking settled patches out of the volunteer queue, in four modes |
| [Percent cover](percent-cover.md) | The finished annotations as cover per image, joined to the telemetry — what the whole pipeline was for |
| [The command-line scripts](command-line-scripts.md) | The original per-step scripts, their arguments and their outputs |
| [Tracking spreadsheet](tracker.md) | What goes in `tracker.xlsx`, and the status values |
