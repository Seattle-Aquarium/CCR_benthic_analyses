[← All documentation](README.md)

# Check the training set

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

## The answer is "Yes" — but that is read, not assumed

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

## A quarter of the answers carry no verdict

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

## What comes out

| Sheet | What it answers |
| --- | --- |
| Summary | The headline in sentences, the answer key and where it came from, and what the numbers cannot tell you |
| Each volunteer | One row each: seen, answered, correct, accuracy — weakest first, among those with enough to judge |
| Each training subject | One row each, the ones most people get wrong at the top, flagged for checking |
| Are they learning | Accuracy by how many training subjects somebody had already seen |
| Every answer | One row per answer, with the correct one beside it and where the verdict came from |
| Wrong answers | Just those |

The full table also goes out as a CSV beside the workbook.

## Reading the two rates honestly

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

## The training subjects worth checking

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

## Naming the subject set is optional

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
