"""
Run settings, and where they are remembered between sessions.

Defaults here are the ones our finished transects were actually built with, so
a first run on a new transect matches the existing ones without anybody having
to remember the numbers. Anything a person would plausibly want to change is
reachable from the GUI rather than only from this file.
"""

from __future__ import annotations

import json
import os
from dataclasses import asdict, dataclass, field, fields
from pathlib import Path

#: Settings live beside the project, in the same dotfile style the classifier
#: and the older scripts already use.
CONFIG_PATH = Path(__file__).resolve().parent.parent / ".kelpquest_config.json"


# --------------------------------------------------------------------------
#  Stage settings
# --------------------------------------------------------------------------


@dataclass
class SampleSettings:
    """How annotation points are scattered over each source image.

    50 points an image on a 224 px patch, and a 224 px band around the edge of
    the frame that no point lands in -- one whole patch width, so the patch
    itself is always fully inside the image. The Zooniverse crop is wider than
    that (4.5x the patch, so 504 px either side of the point), and the crops
    that would overhang are slid back inside rather than clipped.

    The margin is deliberately narrower than half the crop. Widening it to
    504 px would centre every crop, but it would also push every point into
    the middle of the frame, and the edges of a photo are as much a part of
    the transect as the middle. A slid crop still shows the point, outlined
    and marked; a point never sampled shows nothing.
    """

    points_per_image: int = 50
    patch_size: int = 224
    #: One patch width. Kept separate from patch_size so it can be widened
    #: without changing what the classifier sees.
    margin: int = 224
    #: Fixed so a re-run of the same transect lands on the same points. Change
    #: it to draw a genuinely different sample.
    seed: int = 42


@dataclass
class PatchSettings:
    """The crop that a volunteer actually sees."""

    #: Crop side as a multiple of the patch size. 4.5 -- a 1008 px crop
    #: around a 224 px patch, so 392 px of surrounding photo on each side of
    #: it. Wide enough to judge what the point is sitting on: a kelp blade
    #: and the rock it is attached to rarely both fit in less.
    scale: float = 4.5
    jpeg_quality: int = 100
    #: Classify inside the cutting pass. Both halves need the same decoded
    #: still and the finished JPEG carries the label, so doing them together
    #: encodes each patch once instead of twice. Untick to cut unlabelled
    #: patches and score them as a separate step.
    classify_in_same_pass: bool = True


@dataclass
class ClassifySettings:
    """Our own classifier, run over the tight patch at each point."""

    weights: str = ""
    labelset: str = ""
    imgsz: int = 256
    batch: int = 32
    #: "cpu", or "0" for the first CUDA device. Left on CPU by default because
    #: that is what every laptop here has.
    device: str = "cpu"
    #: Burn the predicted label onto the patch image, as the Toolbox-sourced
    #: patches did. Volunteers are asked to agree or disagree with it.
    burn_label: bool = True


@dataclass
class UploadSettings:
    """Zooniverse subject creation."""

    subject_set_name: str = ""
    subject_set_id: str = ""
    checkpoint_every: int = 100
    #: Seconds between subject saves, to keep API pressure down.
    sleep: float = 0.1
    #: 0 = no limit. Small numbers are for testing against a scratch set.
    limit: int = 0


@dataclass
class ExportSettings:
    """Downloading the volunteers' classifications back out again.

    Several subject sets, not one: a subject moves as it retires -- yes/no,
    then multiple choice, then an expert set -- and its classifications stay
    with whichever set it was in at the time. Exporting only the set a
    transect was uploaded into makes every subject that has moved on look
    like one nobody has classified.
    """

    #: Free text, so ids can be pasted from a spreadsheet column. Commas,
    #: spaces and newlines all separate; see export.parse_ids.
    subject_set_ids: str = ""
    output_dir: str = ""
    combined_csv: str = ""
    #: Take a set's export from the folder when it is already there,
    #: instead of asking Zooniverse to build the same thing again. The
    #: multiple-choice and expert sets are shared by the whole project,
    #: so working through transects one at a time their exports are the
    #: same file every time, and the big one takes minutes to build.
    #: Off by default: a reused export is as stale as its file, and a
    #: point that reached consensus since will read as still being
    #: classified -- a wrong answer rather than a slow one.
    reuse_existing: bool = False
    #: Ids to download even so, for a set that has collected votes since.
    refresh_ids: str = ""


@dataclass
class AccountSettings:
    """Which Zooniverse account, and which project.

    The password is deliberately not here. This file is plain JSON in a folder
    that OneDrive syncs, so anything written to it is on somebody's cloud
    storage; the password goes to the OS credential store instead, keyed on
    this username. See `zooniverse.save_credentials`.
    """

    username: str = ""
    project_id: str = ""


@dataclass
class RejoinSettings:
    """Bringing the answers back to the Toolbox annotations."""

    toolbox_csv: str = ""
    classifications_csv: str = ""
    annotations_json: str = ""
    output_dir: str = ""
    #: Which of the four logical workflows to count. All four by default --
    #: leaving one out is for diagnosing a disagreement, not for normal runs.
    use_yesno: bool = True
    use_yesno_expert: bool = True
    use_multi: bool = True
    use_multi_expert: bool = True
    #: Volunteers whose votes the rules should not see. Free text, comma
    #: separated. Empty for every normal run: leaving somebody out produces a
    #: what-if label set, written to its own filenames, not a correction of
    #: what Zooniverse decided.
    exclude_users: str = ""


@dataclass
class ReportSettings:
    """The Excel summary built from an export."""

    export_csv: str = ""
    output_dir: str = ""
    workflow_id: str = ""
    source_image: str = ""
    #: Which transect(s) to summarise. Not cosmetic: the multiple-choice
    #: and expert subject sets are shared across the whole project, so an
    #: export of them carries every transect's subjects. Left empty, a
    #: report meant for one transect quietly summarises all of them.
    transect_id: str = ""
    #: Ask Zooniverse which of the Toolbox pile is still sitting in a
    #: subject set. Off by default, and the only part of the report that
    #: goes to the network: an export cannot see a queue nobody has
    #: opened, so without this the report counts those as yours to do.
    check_queues: bool = False
    #: The sets to ask about -- the review sets, normally, not the
    #: transect's own.
    queue_set_ids: str = ""
    #: Volunteers to leave out of the counts, and out of consensus. Free
    #: text, comma separated. Empty for a normal report: this answers "what
    #: would we have without this account?", which is a different document
    #: and gets its own filename.
    exclude_users: str = ""


@dataclass
class VolunteerSettings:
    """Checking one volunteer's answers against everyone else's.

    Not a pipeline stage: it reads an export and writes a workbook, and is
    reached from the tools section of the rail, like the report.
    """

    export_csv: str = ""
    output_dir: str = ""
    #: The Zooniverse user name, exactly as it appears in the export.
    user_name: str = ""


@dataclass
class TrainingSettings:
    """How the volunteers are doing on the subjects with a known answer.

    Like the volunteer check, a tool rather than a stage: it reads an export
    and writes a workbook. Training subjects are found by their own metadata,
    so no set has to be named for it to work.
    """

    export_csv: str = ""
    output_dir: str = ""
    #: Optionally ask Zooniverse which subjects are in the training set, to
    #: find the ones nobody has been shown yet. Off by default, and the only
    #: part of this that goes to the network.
    check_set: bool = False
    #: The training subject set. 138298 is this project's; it is only used
    #: for that cross-check, never to decide what counts as a training
    #: subject.
    subject_set_ids: str = "138298"


@dataclass
class RetireSettings:
    """Retiring subjects on Zooniverse, so settled patches leave the queue.

    Four rules, any combination of them. The first two are worked out from an
    export; the other two are given by hand and need a workflow ID, because
    retirement belongs to a workflow and nothing else can say which.
    """

    export_csv: str = ""
    output_dir: str = ""
    #: Narrow the two export rules to one transect, or several. Safe to apply
    #: before consensus, unlike a workflow filter: transect_id comes off the
    #: subject, so every vote on a kept subject is kept with it.
    transect_id: str = ""
    #: Reached the confirmation threshold, but Zooniverse still has them out.
    settled: bool = True
    #: Voted "not sure", or stalled -- the decision has moved to Toolbox.
    dead_ends: bool = False
    subject_set_id: str = ""
    subject_ids: str = ""
    #: Which workflow the two manual rules retire in.
    workflow_id: str = ""


@dataclass
class AppConfig:
    transect_folder: str = ""
    telemetry_csv: str = ""
    output_dir: str = ""
    site_name: str = ""
    survey_date: str = ""
    transect_number: str = ""
    #: Everything but the transect number -- "EBM_W25". Asked for once; the
    #: number is appended, so transect 6 cannot be uploaded as transect 1
    #: because somebody edited half the id.
    transect_id_prefix: str = ""

    account: AccountSettings = field(default_factory=AccountSettings)
    sample: SampleSettings = field(default_factory=SampleSettings)
    patch: PatchSettings = field(default_factory=PatchSettings)
    classify: ClassifySettings = field(default_factory=ClassifySettings)
    upload: UploadSettings = field(default_factory=UploadSettings)
    export: ExportSettings = field(default_factory=ExportSettings)
    report: ReportSettings = field(default_factory=ReportSettings)
    rejoin: RejoinSettings = field(default_factory=RejoinSettings)
    volunteer: VolunteerSettings = field(default_factory=VolunteerSettings)
    training: TrainingSettings = field(default_factory=TrainingSettings)
    retire: RetireSettings = field(default_factory=RetireSettings)

    theme: str = "dark"

    @property
    def transect_id(self) -> str:
        """`EBM_W25` + `T6` -> `EBM_W25_T6`, the id stamped on every subject."""
        prefix = (self.transect_id_prefix or "").strip().rstrip("_")
        number = (self.transect_number or "").strip()
        if prefix and number:
            return f"{prefix}_{number}"
        return prefix or number

    # ---- persistence -------------------------------------------------

    def save(self, path: Path | None = None) -> None:
        """Best effort: a settings file we cannot write is not a failed run."""
        target = Path(path or CONFIG_PATH)
        try:
            target.write_text(json.dumps(asdict(self), indent=2), encoding="utf-8")
        except OSError:
            pass

    @classmethod
    def load(cls, path: Path | None = None) -> AppConfig:
        source = Path(path or CONFIG_PATH)
        try:
            raw = json.loads(source.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            return cls()
        return _from_dict(cls, raw)


#: Which AppConfig fields hold a nested settings dataclass. `field.type` is a
#: string here (the module uses postponed annotations), so the mapping is
#: written out rather than inferred.
_NESTED = {
    "account": AccountSettings,
    "sample": SampleSettings,
    "patch": PatchSettings,
    "classify": ClassifySettings,
    "upload": UploadSettings,
    "export": ExportSettings,
    "report": ReportSettings,
    "rejoin": RejoinSettings,
    "volunteer": VolunteerSettings,
    "training": TrainingSettings,
    "retire": RetireSettings,
}


def _from_dict(cls, raw: dict):
    """Rebuild a dataclass from JSON, ignoring keys it no longer has.

    Settings files outlive the code that wrote them. A field that was renamed
    or dropped should cost the stale value, not the whole file -- otherwise one
    old key resets every other setting the user had tuned.
    """
    if not isinstance(raw, dict):
        return cls()
    kwargs = {}
    for f in fields(cls):
        if f.name not in raw:
            continue
        value = raw[f.name]
        sub = _NESTED.get(f.name) if cls is AppConfig else None
        kwargs[f.name] = _from_dict(sub, value) if sub and isinstance(value, dict) else value
    try:
        return cls(**kwargs)
    except TypeError:
        return cls()


# --------------------------------------------------------------------------
#  Paths
# --------------------------------------------------------------------------


def cache_root() -> Path:
    """Scratch space, kept out of the Dropbox-synced transect folders.

    Finished patches belong beside the transect they came from -- they are the
    product, and the upload log has to travel with them. Everything disposable
    goes here instead, so nothing temporary is pushed to the whole team.
    """
    base = Path(os.environ.get("LOCALAPPDATA") or os.path.expanduser("~"))
    return base / "kelpquest_cache"


def log_path() -> Path:
    return cache_root() / "kelpquest_log.txt"


def default_output_dir(transect_folder: str | Path) -> Path:
    """Where patches land when the user has not chosen somewhere else.

    A subfolder of the transect, so patches stay with the stills they were cut
    from and a second transect cannot overwrite the first one's upload log.
    """
    return Path(transect_folder) / "zooniverse_patches"
