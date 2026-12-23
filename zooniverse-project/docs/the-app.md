[← All documentation](README.md)

# How the app is put together, and why

Design notes for [KelpQuest](../README.md): why the stages are the
stages, what the check toggle guarantees, and how it signs in.

## Cutting and classifying are one step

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
only page besides Upload that changes anything off this machine — see
[Retire in Zooniverse](retire.md).

## Start here

The first page the app opens on, and the only one that runs nothing. It says
what KelpQuest is for, draws the arc from a photograph to a label, defines the
nine words every other page assumes, and states the two habits that hold
everywhere: nothing happens until you press the button, and every page will
check before it changes anything.

It exists because the app could not previously be understood from the inside.
Someone opening it met a folder picker and a vocabulary — patches, subjects,
subject sets, retirement — that was defined nowhere in the window.

## Every page says what it does in one line

The pages explain themselves, and that is most of why the app can be trusted:
each number shows its consequence, and each step says what it cannot undo. But
the explanations had grown to three or four sentences standing between the
reader and the first control, which is read by nobody — so the detail was
costing the very clarity it was written for.

Each page now leads with a single line saying what it does. The reasoning sits
behind a **▸ Why this step matters** heading, shut by default: one click away
for whoever wants it, out of the way of whoever already knows. Every page is
meant to make sense without ever opening one.

## The check toggle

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

## Things worth knowing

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

## Signing in to Zooniverse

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

## If uploading and exporting refuse to start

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
