[← All documentation](README.md)

# Downloading the answers

Why step 5 takes a list of subject sets rather than one, and what
reusing an export on disk costs.

## Subjects move, so the export takes several sets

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

## Don't download the same 200 MB twice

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
