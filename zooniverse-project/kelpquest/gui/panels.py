"""
One panel per stage.

Each panel is a view onto the run config: ``load()`` fills the widgets from it,
``collect()`` writes them back. Nothing else in the GUI knows what a stage's
settings are, and no stage knows a GUI exists.

Every panel's action is guarded by the footer's check toggle, which is on by
default, so the first click on a new set of paths always reports what *would*
happen. Given that one stage writes thousands of JPEGs and another creates
subjects that volunteers immediately start work on, the default is worth the
extra click.
"""

from __future__ import annotations

from pathlib import Path

import customtkinter as ctk

from .. import (
    classify,
    export,
    labelset,
    metadata,
    percent_cover,
    rejoin,
    report,
    retire,
    sampling,
    telemetry,
    volunteers,
    zooniverse,
)
from .. import pipeline
from ..config import DEFAULT_SCALE, default_output_dir
from . import theme as T
from .widgets import (
    Disclosure,
    Card,
    Field,
    FileListField,
    PathField,
    button,
    checkbox,
    combobox,
    hint,
    label,
    set_text,
    textbox,
)


class StagePanel(ctk.CTkScrollableFrame):
    """Base class: a scrolling column of cards for one stage.

    Scrolling rather than fixed, because a laptop lid at 1366x768 is the
    smallest screen these run on and a card should never be unreachable.
    """

    key = ""
    #: Left empty: filled in from pipeline.TITLES when the page is built, so a
    #: name is written down once rather than here and in the rail both.
    title = ""
    subtitle = ""
    run_text = "Run"
    #: One wording everywhere. It used to be phrased per page -- "do not
    #: upload", "write no sheets", "do not write the workbook" -- which made
    #: six different-looking promises out of one habit, and left the reader
    #: checking each page for what its tick meant.
    check_text = "Check only — change nothing"
    #: Some stages only ever read. Their check box is meaningless and is hidden.
    can_check = True
    #: A page that only explains has nothing to run, and shows no Run button.
    can_run = True

    def __init__(self, master, app):
        super().__init__(master, fg_color=T.BG)
        self.grid_columnconfigure(0, weight=1)
        self.app = app
        self.cfg = app.cfg
        self._row = 0
        self.title = self.title or pipeline.heading(self.key)
        self.build()
        self.load()

    # ---- subclass hooks ------------------------------------------

    def build(self) -> None: ...
    def load(self) -> None: ...
    def collect(self) -> None: ...

    def validate(self) -> str | None:
        """A message to show instead of running, or None to proceed."""
        return None

    def confirm(self) -> str | None:
        """A yes/no question to ask before committing, or None to just go."""
        return None

    def on_result(self, result) -> None:
        """Called on the Tk thread once a run of this stage lands."""

    # ---- helpers -------------------------------------------------

    def card(self, title: str, subtitle: str = "") -> Card:
        c = Card(self, title, subtitle)
        c.grid(row=self._row, column=0, sticky="ew", pady=(0, T.PAD), padx=(0, 4))
        self._row += 1
        return c

    def about(self, text: str,
              title: str = "Why this step matters") -> Disclosure:
        """Fold a page's reasoning away above its first card.

        Call it first in build(). The subtitle then only has to say what the
        page does; everything about what it costs, what it cannot undo and
        why it is arranged the way it is goes in here, one click away instead
        of standing between the reader and the first control.
        """
        d = Disclosure(self, text, title)
        d.grid(row=self._row, column=0, sticky="ew", pady=(0, 10), padx=(2, 4))
        self._row += 1
        return d

    def why(self, card: Card, text: str,
            title: str = "Why this matters") -> Disclosure:
        """Fold the reasoning behind a card away under a one-line heading."""
        d = Disclosure(card.body, text, title)
        d.grid(row=card.body.grid_size()[1], column=0, sticky="ew",
               pady=(10, 0))
        return d

    def stack(self, card: Card, *widgets) -> None:
        for i, w in enumerate(widgets):
            w.grid(row=i, column=0, sticky="ew", pady=3)


class ModelCard:
    """The model's settings, on the page that cuts and the tool that re-scores.

    Both need exactly the same five controls over exactly the same config, so
    they hold one of these rather than each growing its own copy -- the same
    arrangement the Zooniverse account card already uses across Upload and
    Download. Setting the weights once therefore sets them for both.
    """

    def __init__(self, panel: StagePanel, card: Card, show_burn: bool = False):
        self.panel = panel
        body = card.body
        self.weights = PathField(
            body, "Weights", kind="file", title="Select the model weights",
            filetypes=(("PyTorch weights", "*.pt"), ("All files", "*.*")),
            on_change=self._weights_changed)
        self.weights.grid(row=0, column=0, sticky="ew")
        self.labelset = PathField(
            body, "Labelset", kind="file",
            title="Select the Toolbox labelset",
            filetypes=(("Labelset JSON", "*.json"), ("All files", "*.*")),
            on_change=self._labelset_changed)
        self.labelset.grid(row=1, column=0, sticky="ew", pady=(8, 0))

        self.device = Field(body, "Device", width=80, hint_text="cpu",
                            caption_width=150, validate=self._check_device)
        self.imgsz = Field(body, "Image size", width=80, caption_width=150,
                           validate=_check_int("match the training size"))
        self.batch = Field(body, "Batch", width=80, caption_width=150,
                           validate=_check_int("patches scored at a time"))
        for i, field in enumerate((self.device, self.imgsz, self.batch)):
            field.grid(row=2 + i, column=0, sticky="ew", pady=3)

        self.burn = ctk.BooleanVar(value=True)
        self.burn_box = None
        if show_burn:
            self.burn_box = checkbox(
                body, "Redraw each patch image with its new label",
                variable=self.burn)
            self.burn_box.grid(row=5, column=0, sticky="w", pady=(10, 0))

    # ---- state ------------------------------------------------------

    def load(self) -> None:
        c = self.panel.cfg.classify
        self.weights.set(c.weights)
        found = labelset.find_default()
        self.labelset.set(c.labelset or (str(found) if found else ""))
        self.device.set(c.device)
        self.imgsz.set(c.imgsz)
        self.batch.set(c.batch)
        self.burn.set(c.burn_label)

    def collect(self) -> None:
        c = self.panel.cfg.classify
        c.weights = self.weights.get()
        c.labelset = self.labelset.get()
        c.device = self.device.get() or "cpu"
        c.imgsz = self.imgsz.int_value(c.imgsz)
        c.batch = self.batch.int_value(c.batch)
        if self.burn_box is not None:
            c.burn_label = bool(self.burn.get())

    def refresh(self) -> None:
        self._weights_changed(self.weights.get())
        self._labelset_changed(self.labelset.get())

    def validate(self) -> str | None:
        """Why the model could not be run, or None."""
        if not classify.available():
            return ("ultralytics is not installed in this environment, so "
                    "nothing can be classified. Install it with:\n\n"
                    "pip install -r requirements-app.txt")
        if not self.weights.get():
            return "Choose the model weights \u2014 the Weights box on this page."
        if not Path(self.weights.get()).is_file():
            return f"There is no file at {self.weights.get()}."
        return None

    # ---- notes ------------------------------------------------------

    def _check_device(self, text: str) -> tuple[bool, str]:
        if text.strip().lower() == "cpu":
            return True, "slower, but works everywhere"
        return True, "a CUDA device index \u2014 falls back to CPU if absent"

    def _weights_changed(self, path: str) -> None:
        if not classify.available():
            self.weights.note("ultralytics is not installed in this "
                              "environment", ok=False)
            return
        if not path:
            self.weights.note("without weights the patches go out unlabelled",
                              ok=False)
            return
        f = Path(path)
        if not f.is_file():
            self.weights.note("no file at that path", ok=False)
            return
        self.weights.note(f"{f.name} \u00b7 {f.stat().st_size / 1e6:.0f} MB",
                          ok=True)

    def _labelset_changed(self, path: str) -> None:
        if not path:
            self.labelset.note("without one, long labels fall back to the "
                               "short code", ok=False)
            return
        try:
            ls = labelset.Labelset.load(path)
        except (OSError, ValueError) as exc:
            self.labelset.note(str(exc), ok=False)
            return
        self.labelset.note(f"{len(ls)} labels", ok=True)


# --------------------------------------------------------------------------
#  Start here
# --------------------------------------------------------------------------


#: Term, then one line saying what it is. Kept as data rather than as prose
#: because a glossary is looked things up in, not read: a reader arrives
#: knowing which word they did not understand, and wants only that row.
GLOSSARY = (
    ("Transect",
     "One dive's run along the seabed, and the folder of photos from it."),
    ("Still", "A single photograph from that run."),
    ("Patch",
     "A small square cut out of a still, centred on one sample point. "
     "This is the thing that gets a label."),
    ("Subject", "A patch once it is on Zooniverse, where volunteers see it."),
    ("Subject set",
     "A batch of subjects uploaded together — usually one transect."),
    ("Workflow",
     "One question Zooniverse asks about a subject. This project asks two: "
     "'is this label right?' and, when the answer is no, 'what is it then?'"),
    ("Retired",
     "Zooniverse has stopped showing a subject, because it has enough "
     "answers."),
    ("Labelset", "The list of species codes a label is allowed to be."),
    ("Toolbox",
     "CoralNet-Toolbox, the program the finished labels are imported into."),
)

#: Drawn rather than described. The arc is the one thing worth knowing before
#: anything else, and six lines of diagram carry it better than a paragraph.
ARC = """  photographs of one transect
      |
      |  cut a small patch at each sample point
      v
  patches, a few hundred per still
      |
      |  the model guesses each one
      v
  a label on every patch, right or wrong
      |
      |  volunteers agree or disagree
      v
  answers from Zooniverse
      |
      |  apply this project's vote rules
      v
  one final label per point, ready for Toolbox"""


class StartPanel(StagePanel):
    """What this app is, before any of it is asked for.

    Everything else in the window assumes the vocabulary: patches, subjects,
    subject sets, retirement, Toolbox. Somebody opening KelpQuest for the
    first time has none of it, and used to meet 'Transect folder' with no way
    to find out what a transect folder was for. This page is that way.
    """

    key = "start"
    subtitle = ("What this app does, and the words it uses. Nothing on this "
                "page changes anything.")
    can_check = False
    can_run = False

    def build(self) -> None:
        c1 = self.card(
            "What KelpQuest is for",
            "Turning photographs of the seabed into a labelled data point "
            "every few centimetres — more points than anyone could label by "
            "hand, and more trustworthy than a model labelling them alone.")
        hint(c1.body,
             "The model does the first pass and volunteers check it, so every "
             "label has either a person's agreement behind it or a flag "
             "saying nobody could agree. Pages 1 to 7 take one transect "
             "through that, start to finish."
             ).grid(row=0, column=0, sticky="ew")

        c2 = self.card("How a photograph becomes a label")
        ctk.CTkLabel(c2.body, text=ARC, font=T.FONT_MONO,
                     text_color=T.TEXT_MUTED, justify="left", anchor="w"
                     ).grid(row=0, column=0, sticky="ew")

        c3 = self.card(
            "The words this app uses",
            "Every page assumes these. This is the only place they are "
            "written down.")
        for i, (term, meaning) in enumerate(GLOSSARY):
            row = ctk.CTkFrame(c3.body, fg_color="transparent")
            row.grid(row=i, column=0, sticky="ew", pady=2)
            row.grid_columnconfigure(1, weight=1)
            ctk.CTkLabel(row, text=term, font=T.FONT_H2, text_color=T.TEXT,
                         anchor="nw", width=112, justify="left"
                         ).grid(row=0, column=0, sticky="nw", padx=(0, 12))
            hint(row, meaning).grid(row=0, column=1, sticky="ew")

        c4 = self.card(
            "How every page works",
            "The same two habits everywhere, so a page you have not used "
            "before still behaves the way you expect.")
        hint(c4.body,
             "**Nothing happens until you press the button.** Typing in a "
             "field changes no files.\n\n"
             "**Every page checks first.** Leave 'Check only' ticked and "
             "press the button: it reports exactly what it would do and "
             "writes nothing. Untick it to let it happen.\n\n"
             "Marks in the list on the left say where a transect has got to — "
             "\u25cb not yet, \u25cf in progress, \u2713 done, ! stopped on "
             "something."
             ).grid(row=0, column=0, sticky="ew")
        self.why(c4,
                 "Two pages reach off this machine: Upload to Zooniverse, and "
                 "Retire in Zooniverse. Both name a count and ask before they "
                 "go, because volunteers see the result immediately and a "
                 "subject set cannot be un-created. Everything else writes "
                 "only inside the transect's output folder.\n\n"
                 "The extra tools at the bottom of the list are not part of "
                 "the seven. They read an export whenever you want them and "
                 "are not waiting on anything, so they carry no tick.",
                 "What leaves this machine")


# --------------------------------------------------------------------------
#  1 - Transect
# --------------------------------------------------------------------------


class TransectPanel(StagePanel):
    key = "transect"
    subtitle = "Point at one transect's photos, and confirm what was found."
    run_text = "Scan the folder"
    can_check = False

    def build(self) -> None:
        self.about(
            "The site, the date and the transect ID set here are stamped on "
            "every subject and written into every sheet this transect "
            "produces. Nothing downstream checks them, so a wrong one "
            "is not discovered until the patches are already on "
            "Zooniverse under the wrong name \u2014 which is why this "
            "page asks you to confirm what it found rather than just "
            "getting on with it.")
        c1 = self.card("Where the stills are",
                       "Usually the 'edited' folder under transects/T#.")
        self.folder = PathField(c1.body, "Transect folder", kind="folder",
                                title="Select the transect folder",
                                on_change=self._folder_changed)
        self.folder.grid(row=0, column=0, sticky="ew")
        self.output = PathField(c1.body, "Output folder", kind="folder",
                                title="Where should the patches be written?")
        self.output.grid(row=1, column=0, sticky="ew", pady=(8, 0))
        hint(c1.body, "Patch images, both sheets and the upload log all land in "
                      "the output folder. Keeping it inside the transect means "
                      "a second transect cannot overwrite this one's upload log."
             ).grid(row=2, column=0, sticky="ew", pady=(6, 0))

        c2 = self.card("Telemetry", "The transect CSV for this transect, from "
                                    "MCAP to CSV. It carries a row per second, "
                                    "so each still gets its depth and "
                                    "position, and on a recent flight the "
                                    "transect ID, site and date as well.")
        self.telemetry = PathField(
            c2.body, "Transect CSV", kind="file",
            title="Select the transect CSV",
            filetypes=(("CSV", "*.csv"), ("All files", "*.*")),
            on_change=self._telemetry_changed)
        self.telemetry.grid(row=0, column=0, sticky="ew")
        button(c2.body, "Find it for me", self._find_telemetry, "ghost",
               width=130).grid(row=1, column=0, sticky="w", pady=(8, 0))

        c3 = self.card("What was found")
        self.found = textbox(c3.body, height=132)
        self.found.grid(row=0, column=0, sticky="ew")

        c4 = self.card("Identity",
                       "Read from the telemetry CSV where there is one. The "
                       "transect ID prefix is the site and season — the "
                       "transect number is added to it.")
        self.prefix = Field(c4.body, "Transect ID prefix", width=140,
                            hint_text="EBM_W25", caption_width=150,
                            validate=self._check_prefix,
                            on_change=self._compose)
        self.site = Field(c4.body, "Site", width=110, hint_text="EBM",
                          caption_width=150)
        self.date = Field(c4.body, "Survey date", width=130,
                          hint_text="YYYY-MM-DD", caption_width=150,
                          validate=_check_date)
        self.number = Field(c4.body, "Transect number", width=80,
                            hint_text="T6", caption_width=150,
                            validate=self._check_number, on_change=self._compose)
        self.stack(c4, self.prefix, self.site, self.date, self.number)

    # ---- reactions -------------------------------------------------

    def _folder_changed(self, text: str) -> None:
        """Offer an output folder as soon as a transect folder is chosen."""
        if text and not self.output.get():
            self.output.set(default_output_dir(text))

    def _telemetry_changed(self, path: str) -> None:
        if not path:
            self.telemetry.note("without one, site and date come from the "
                                "folder names")
            return
        if not Path(path).is_file():
            self.telemetry.note("no file at that path", ok=False)
            return
        try:
            tel = telemetry.load(path)
        except (OSError, ValueError) as exc:
            self.telemetry.note(str(exc), ok=False)
            return
        self.telemetry.note(tel.summary(), ok=True)

    def _find_telemetry(self) -> None:
        folder = self.folder.get()
        if not folder:
            self.app.warn("Choose the transect folder first.")
            return
        found = telemetry.find_for(folder, self.number.get())
        if found:
            self.telemetry.set(found)
            return
        options = telemetry.candidates(folder)
        if options:
            self.app.warn(
                f"{len(options)} transect CSVs sit near that folder and none "
                "matches the transect number on its own:\n\n"
                + "\n".join(p.name for p in options[:8])
                + "\n\nPick one with Browse, or set the transect number first.")
        else:
            self.app.warn("No transect CSVs found near that folder. They "
                          "normally live under the flight folder in "
                          "logs/transects. MCAP to CSV writes them wherever "
                          "you point its save location, so they may be "
                          "somewhere else entirely \u2014 pick one with "
                          "Browse.")

    def _compose(self) -> None:
        """Show the composed transect id whenever either half changes.

        notify=False matters: the prefix field's own change handler is this
        method, so refreshing it the normal way would call straight back in.
        """
        if hasattr(self, "prefix"):
            self.prefix.refresh(notify=False)

    def _check_prefix(self, text: str) -> tuple[bool, str]:
        prefix = text.rstrip("_")
        number = self.number.get() if hasattr(self, "number") else ""
        composed = f"{prefix}_{number}" if number else prefix
        if number and prefix.upper().endswith(number.upper()):
            return False, ("the prefix already ends in the transect number — "
                           f"drop the '_{number}'")
        return True, f"subjects stamped '{composed}'"

    def _check_number(self, text: str) -> tuple[bool, str]:
        if not text.upper().startswith("T") or not text[1:].isdigit():
            return False, "like T6"
        return True, "appended to the prefix"

    # ---- config ----------------------------------------------------

    def load(self) -> None:
        cfg = self.cfg
        self.folder.set(cfg.transect_folder)
        self.output.set(cfg.output_dir)
        self.telemetry.set(cfg.telemetry_csv)
        self.prefix.set(cfg.transect_id_prefix)
        self.site.set(cfg.site_name)
        self.date.set(cfg.survey_date)
        self.number.set(cfg.transect_number)

    def collect(self) -> None:
        cfg = self.cfg
        cfg.transect_folder = self.folder.get()
        cfg.output_dir = self.output.get() or (
            str(default_output_dir(cfg.transect_folder))
            if cfg.transect_folder else "")
        cfg.telemetry_csv = self.telemetry.get()
        cfg.transect_id_prefix = self.prefix.get()
        cfg.site_name = self.site.get()
        cfg.survey_date = self.date.get()
        cfg.transect_number = self.number.get()

    def validate(self) -> str | None:
        if not self.folder.get():
            return "Choose the transect folder — the folder of edited stills."
        if not Path(self.folder.get()).is_dir():
            return f"There is no folder at {self.folder.get()}."
        return None

    def on_result(self, result) -> None:
        set_text(self.found, "\n".join(result.lines) or result.summary())
        t = result.advance.get("transect")
        if t is None:
            return
        # The scan is authoritative for what it found; a value the operator has
        # deliberately corrected is left alone.
        if t.transect_number:
            self.number.set(t.transect_number)
        if t.transect_id_prefix:
            self.prefix.set(t.transect_id_prefix)
        if t.site_name and not self.site.get():
            self.site.set(t.site_name)
        if t.survey_date and not self.date.get():
            self.date.set(t.survey_date)
        if t.telemetry is not None and not self.telemetry.get():
            self.telemetry.set(t.telemetry.path)
        self.folder.note(t.summary(), ok=t.ok or None)


# --------------------------------------------------------------------------
#  2 - Cut patches
# --------------------------------------------------------------------------


class PatchPanel(StagePanel):
    key = "patches"
    subtitle = ("Scatter sample points over every photo, cut the square a "
                "volunteer will see, and label it.")
    run_text = "Cut and classify"

    def build(self) -> None:
        self.about(
            "Cutting a patch and labelling it both need the same photo "
            "decoded, and a photo is 4,600 px square \u2014 decoding one costs "
            "thousands of times what the crops taken from it cost. Doing "
            "both here reads each photo once instead of twice, which is why "
            "this is one step and not two.\n\n"
            "None of the numbers mean much on their own, so each shows its "
            "consequence as you type: what the crop will measure, how close "
            "to the edge a point may fall, how big the file will be. The "
            "seed is the one worth knowing about \u2014 the same seed on the "
            "same transect gives the same points, so re-running this does "
            "not renumber everything already uploaded.\n\n"
            "The label goes in both spreadsheets and is drawn on the patch "
            "image itself, as the claim a volunteer is asked to agree or "
            "disagree with. The weights chosen here therefore decide what "
            "the subject set actually asks people.")
        c1 = self.card("Sampling",
                       "Random points, the way CoralNet-Toolbox scatters "
                       "them.")
        self.points = Field(c1.body, "Points per image", width=80,
                            caption_width=150, validate=self._check_points,
                            on_change=self._update)
        self.patch_size = Field(c1.body, "Patch size (px)", width=80,
                                caption_width=150, validate=self._check_patch,
                                on_change=self._update)
        self.margin = Field(c1.body, "Edge margin (px)", width=80,
                            caption_width=150, validate=self._check_margin)
        self.seed = Field(c1.body, "Seed", width=80, caption_width=150,
                          validate=_check_int("same seed, same points"))
        self.stack(c1, self.points, self.patch_size, self.margin, self.seed)

        c2 = self.card("The crop a volunteer sees",
                       "A square crop centred on the point, with the patch "
                       "outlined in green and the point marked in red.")
        self.scale = Field(c2.body, "Crop scale", width=80, caption_width=150,
                           validate=self._check_scale, on_change=self._update)
        self.quality = Field(c2.body, "JPEG quality", width=80,
                             caption_width=150, validate=self._check_quality)
        self.stack(c2, self.scale, self.quality)

        c3 = self.card(
            "The model",
            "A YOLO classification checkpoint \u2014 best.pt from a run in "
            "classification_model.")
        self.model = ModelCard(self, c3)
        self.fuse = ctk.BooleanVar(value=True)
        checkbox(c3.body, "Label the patches as they are cut",
                 variable=self.fuse, command=self._update).grid(
                     row=6, column=0, sticky="w", pady=(10, 0))
        self.fuse_note = hint(c3.body, "")
        self.fuse_note.grid(row=7, column=0, sticky="ew", pady=(6, 0))

        c4 = self.card("This run")
        self.plan = label(c4.body, "", muted=True)
        self.plan.grid(row=0, column=0, sticky="ew")

    # ---- inline validation -----------------------------------------

    def _check_points(self, text: str) -> tuple[bool, str]:
        try:
            n = int(text)
        except ValueError:
            return False, "whole number"
        if n < 1:
            return False, "at least 1"
        t = self.app.transect
        if t and t.images:
            return True, f"{n * len(t.images):,} patches over {len(t.images)} stills"
        return True, "points per still"

    def _check_patch(self, text: str) -> tuple[bool, str]:
        try:
            n = int(text)
        except ValueError:
            return False, "whole number"
        if n < 16:
            return False, "too small to classify"
        return True, "the size the model was trained on"

    def _check_margin(self, text: str) -> tuple[bool, str]:
        try:
            n = int(text)
        except ValueError:
            return False, "whole number"
        if n < 0:
            return False, "cannot be negative"
        patch = self.patch_size.int_value(224)
        if n < patch // 2:
            return False, f"below {patch // 2} the patch itself runs off the edge"
        # The crop field is built after this one, so on the first pass the
        # scale comes from the config rather than a widget that does not exist.
        scale = (self.scale.float_value(DEFAULT_SCALE) if hasattr(self, "scale")
                 else self.cfg.patch.scale)
        inset = sampling.safe_inset(patch, n, scale)
        if inset > n:
            # The crop is wider than the margin, so the crop is what actually
            # keeps points off the edge. Said plainly, because otherwise the
            # number typed here and the band actually cleared differ with no
            # explanation anywhere on screen.
            return True, (f"no point within {inset} px of the edge — the "
                          f"{int(round(patch * scale))} px crop needs more "
                          f"room than {n}")
        return True, f"no point within {inset} px of the edge"

    def _check_scale(self, text: str) -> tuple[bool, str]:
        try:
            v = float(text)
        except ValueError:
            return False, "a number like 4.5"
        if v < 1:
            return False, "at least 1"
        return True, f"{int(round(v * self.patch_size.int_value(224)))} px crop"

    def _check_quality(self, text: str) -> tuple[bool, str]:
        try:
            n = int(text)
        except ValueError:
            return False, "whole number"
        if not 1 <= n <= 100:
            return False, "between 1 and 100"
        return True, ("largest files, no visible loss" if n >= 95
                      else "smaller files, faster upload")

    def _update(self) -> None:
        if not hasattr(self, "plan"):
            return
        weights = self.cfg.classify.weights
        if not self.fuse.get():
            self.fuse_note.configure(
                text=f"Patches go out unlabelled. "
                     f"{pipeline.refer('rescore')} can label them later, at "
                     f"the cost of reading every photo a second time.")
        elif weights:
            self.fuse_note.configure(text=f"Using {Path(weights).name}.")
        else:
            self.fuse_note.configure(
                text="No weights chosen yet, so the patches go out "
                     "unlabelled \u2014 set them above.")
        t = self.app.transect
        if not t or not t.images:
            self.plan.configure(text="No transect scanned yet.")
            return
        n = len(t.images) * self.points.int_value(50)
        crop = int(round(self.scale.float_value(DEFAULT_SCALE)
                         * self.patch_size.int_value(224)))
        self.plan.configure(text=f"{n:,} patches at {crop}×{crop} px "
                                 f"into {self.cfg.output_dir or '(not set)'}")

    # ---- config ----------------------------------------------------

    def load(self) -> None:
        s, p = self.cfg.sample, self.cfg.patch
        self.points.set(s.points_per_image)
        self.patch_size.set(s.patch_size)
        self.margin.set(s.margin)
        self.seed.set(s.seed)
        self.scale.set(p.scale)
        self.quality.set(p.jpeg_quality)
        self.fuse.set(p.classify_in_same_pass)
        self.model.load()
        self._update()

    def refresh(self) -> None:
        """Re-validate against the transect the scan just found.

        The point count's note is "2,900 patches over 58 stills" only once
        there is a transect to count; built before the scan it can only say
        "points per still", and nothing would ever correct it.
        """
        self.points.refresh(notify=False)
        self.margin.refresh(notify=False)
        self.model.refresh()
        self._update()

    def collect(self) -> None:
        s, p = self.cfg.sample, self.cfg.patch
        s.points_per_image = self.points.int_value(s.points_per_image)
        s.patch_size = self.patch_size.int_value(s.patch_size)
        s.margin = self.margin.int_value(s.margin)
        s.seed = self.seed.int_value(s.seed)
        p.scale = self.scale.float_value(p.scale)
        p.jpeg_quality = self.quality.int_value(p.jpeg_quality)
        p.classify_in_same_pass = bool(self.fuse.get())
        self.model.collect()

    def validate(self) -> str | None:
        t = self.app.transect
        if t is None or not t.images:
            return ("Scan the transect folder first — "
                    f"{pipeline.refer('transect')}.")
        if self.margin.int_value(0) < self.patch_size.int_value(224) // 2:
            return ("The edge margin is smaller than half the patch, so some "
                    "patches would run off the edge of the frame.")
        if self.fuse.get():
            # Only when it is actually going to label: cutting unlabelled is
            # a legitimate thing to want, and the tick is how you say so.
            why = self.model.validate()
            if why:
                return (f"{why}\n\nOr untick 'Label the patches as they are "
                        "cut' to cut them unlabelled for now.")
        return None

    def confirm(self) -> str | None:
        t = self.app.transect
        count = len(t.images) * self.points.int_value(50) if t else 0
        labelled = (" and label each one" if self.fuse.get() else
                    ", unlabelled")
        return (f"Cut {count:,} patch images{labelled} into "
                f"{self.cfg.output_dir}?\n\nExisting patches with the same "
                "names are overwritten.")


# --------------------------------------------------------------------------
#  3 - Classify
# --------------------------------------------------------------------------


class RescorePanel(StagePanel):
    """Run the model over patches that have already been cut.

    This was step 3, and as a step it was a puzzle: ticking a box on step 2
    silently completed it, so the rail showed a stage that nothing had
    visibly done. The work it does alone is real, though -- scoring patches
    again with different weights, without cutting them again -- and that is a
    thing you reach for, not a thing a transect passes through. So it is a
    tool.
    """

    key = "rescore"
    subtitle = ("Run the model again over patches that are already cut, "
                "without re-cutting them.")
    run_text = "Re-score the patches"

    def build(self) -> None:
        self.about(
            "Cutting reads each 4,600 px photo and takes its crops in one "
            "pass, so labelling during the cut is nearly free. Doing it "
            "afterwards means reading every photo a second time, because the "
            "model is given the full-resolution crop rather than the saved "
            "JPEG -- it has to see what it was trained on.\n\n"
            "That cost is worth paying for the one job this does that the "
            "cutting step cannot: trying different weights on patches that "
            "are already cut, and already uploaded, without renumbering "
            "anything.")

        c1 = self.card(
            "Which patches",
            "Whichever transect's output folder this points at. The patch "
            "list is read from the manifest that cutting wrote there.")
        self.output = PathField(
            c1.body, "Output folder", kind="folder",
            title="Select the transect output folder",
            on_change=self._folder_changed)
        self.output.grid(row=0, column=0, sticky="ew")

        c2 = self.card(
            "The model",
            "The same settings as the cutting step \u2014 changing them here "
            "changes them there.")
        self.model = ModelCard(self, c2, show_burn=True)
        self.why(c2,
                 "Leaving 'Redraw each patch image' unticked stores the new "
                 "prediction without rewriting the JPEGs, which is much "
                 "faster over thousands of patches.\n\n"
                 "Be careful with it, though: the spreadsheets then carry "
                 "the new label while the patch images still show the old "
                 "one \u2014 and the image is what a volunteer is actually "
                 "asked to agree with. Leave it ticked unless the patches "
                 "are staying on this machine.",
                 "When not to redraw the images")

    def _folder_changed(self, path: str) -> None:
        if not path:
            self.output.note("scan a transect first, or pick a folder",
                             ok=False)
            return
        manifest = Path(path) / metadata.MANIFEST_NAME
        if not manifest.is_file():
            self.output.note(f"no {metadata.MANIFEST_NAME} there \u2014 "
                             "nothing has been cut into this folder",
                             ok=False)
            return
        try:
            records = metadata.read_manifest(manifest)
        except (OSError, ValueError) as exc:
            self.output.note(str(exc), ok=False)
            return
        scored = sum(1 for r in records if r.classified)
        self.output.note(f"{len(records):,} patches, {scored:,} already "
                         f"scored", ok=True)

    def load(self) -> None:
        self.output.set(self.cfg.output_dir
                        or default_output_dir(self.cfg.transect_folder))
        self.model.load()

    def refresh(self) -> None:
        self._folder_changed(self.output.get())
        self.model.refresh()

    def collect(self) -> None:
        self.cfg.output_dir = self.output.get()
        self.model.collect()

    def validate(self) -> str | None:
        folder = self.output.get()
        if not folder:
            return ("Choose the transect output folder \u2014 the one cutting "
                    "wrote the patches into.")
        if not (Path(folder) / metadata.MANIFEST_NAME).is_file():
            return (f"There is no {metadata.MANIFEST_NAME} in {folder}, so "
                    "there is no list of patches to score. Cut the patches "
                    f"first \u2014 {pipeline.refer('patches')}.")
        return self.model.validate()

    def confirm(self) -> str | None:
        extra = ("\n\nEach patch image will be redrawn with its new label."
                 if self.model.burn.get() else
                 "\n\nThe patch images will NOT be redrawn, so they will keep "
                 "showing their old labels while the sheets show the new "
                 "ones.")
        return f"Score every patch in the manifest again?{extra}"


# --------------------------------------------------------------------------
#  4 - Metadata
# --------------------------------------------------------------------------


class MetadataPanel(StagePanel):
    key = "metadata"
    subtitle = ("Write the two spreadsheets: one for Zooniverse, one for "
                "Toolbox.")
    run_text = "Write the sheets"

    def build(self) -> None:
        self.about(
            "Both sheets are built from patches.csv rather than from the "
            "images, so this step can be re-run on its own after "
            "correcting the site or the date \u2014 without re-cutting "
            "a single patch.")
        c1 = self.card(
            "What gets written",
            "The Toolbox sheet is for importing the whole transect and "
            "verifying it point by point. metadata.csv is what the upload "
            "reads. The telemetry join is written whenever a transect CSV is "
            "in play.")
        self.preview_box = textbox(c1.body, height=190)
        self.preview_box.grid(row=0, column=0, sticky="ew")

    def load(self) -> None:
        self.refresh()

    def refresh(self) -> None:
        cfg = self.cfg
        out = Path(cfg.output_dir) if cfg.output_dir else None
        if out is None:
            set_text(self.preview_box, "Scan a transect folder first.")
            return
        t = self.app.transect
        tel = t.telemetry if t else None
        lines = [
            f"folder      {out}",
            "",
            f"manifest    {metadata.MANIFEST_NAME}",
            f"Toolbox     {metadata.toolbox_csv_name(cfg.site_name, cfg.survey_date, cfg.transect_number)}",
            f"Zooniverse  {metadata.ZOONIVERSE_NAME}",
        ]
        if tel is not None:
            lines.append(
                "telemetry   " + metadata.joined_csv_name(
                    cfg.site_name, cfg.survey_date, cfg.transect_number))
        lines += [
            "",
            f"site        {cfg.site_name or '(not set)'}",
            f"date        {cfg.survey_date or '(not set)'}",
            f"transect    {cfg.transect_number or '(not set)'}",
            f"transect id {cfg.transect_id or '(not set)'}",
        ]
        if tel is not None:
            lines.append(f"telemetry   {tel.summary()}")
        else:
            lines.append("telemetry   none — no depth or position columns")

        manifest = out / metadata.MANIFEST_NAME
        if manifest.is_file():
            try:
                records = metadata.read_manifest(manifest)
                done = sum(1 for r in records if r.classified)
                lines += ["", f"{len(records):,} patches in the manifest, "
                              f"{done:,} classified"]
            except (OSError, ValueError, KeyError) as exc:
                lines += ["", f"manifest unreadable: {exc}"]
        else:
            lines += ["", "No patches.csv yet — cut the patches first."]
        set_text(self.preview_box, "\n".join(lines))

    def validate(self) -> str | None:
        out = Path(self.cfg.output_dir) if self.cfg.output_dir else None
        if out is None:
            return ("Scan a transect folder first — "
                    f"{pipeline.refer('transect')}.")
        if not (out / metadata.MANIFEST_NAME).is_file():
            return (f"There is no {metadata.MANIFEST_NAME} in {out}. Cut the "
                    f"patches first — {pipeline.refer('patches')}.")
        return None

    def on_result(self, result) -> None:
        self.refresh()


# --------------------------------------------------------------------------
#  5 - Upload
# --------------------------------------------------------------------------


class AccountCard:
    """Sign in to Zooniverse, and stay signed in.

    Built by both stages that need credentials. There is one of these per
    panel but no state of its own: the username and project id live in the
    settings file and the password in the OS credential store, so whichever
    page tells you that you are not signed in is a page where you can fix it,
    and the other shows the same answer next time it is opened.

    The password box is write-only. It is never filled in from the store, and
    nothing here hands the password to the logger -- a saved password is
    reported as the word "saved", never as its value.
    """

    def __init__(self, panel: StagePanel, card) -> None:
        self.panel = panel
        body = card.body
        body.grid_columnconfigure(1, weight=1)

        self.username = Field(body, "Username", width=230, caption_width=150,
                              hint_text="your Zooniverse login")
        self.password = Field(body, "Password", width=230, caption_width=150,
                              hint_text="", show="●")
        self.project = Field(body, "Project ID", width=120, caption_width=150,
                             hint_text="24397",
                             validate=_check_digits("the project's number"))
        for i, w in enumerate((self.username, self.password, self.project)):
            w.grid(row=i, column=0, columnspan=2, sticky="ew",
                   pady=(0 if i == 0 else 8, 0))

        row = ctk.CTkFrame(body, fg_color="transparent")
        row.grid(row=3, column=0, columnspan=2, sticky="ew", pady=(12, 0))
        self.sign_in_btn = button(row, "Sign in and remember", self._sign_in,
                                  width=180)
        self.sign_in_btn.grid(row=0, column=0, sticky="w")
        button(row, "Check", self._check, "ghost", width=90).grid(
            row=0, column=1, sticky="w", padx=(8, 0))
        self.forget_btn = button(row, "Forget password", self._forget, "ghost",
                                 width=140)
        self.forget_btn.grid(row=0, column=2, sticky="w", padx=(8, 0))

        self.status = label(body, "", muted=True)
        self.status.grid(row=4, column=0, columnspan=2, sticky="ew",
                         pady=(10, 0))
        self.note = hint(body, "")
        self.note.grid(row=5, column=0, columnspan=2, sticky="ew", pady=(6, 0))
        Disclosure(
            body,
            "In the Windows Credential Manager, which encrypts it for your "
            "account on this machine \u2014 not in this project's folder, "
            "which OneDrive syncs to the cloud.\n\n"
            "The box above is never pre-filled, even when a password is "
            "saved: a field that renders it puts it on screen for anyone "
            "walking past, and into any screen recording. Leaving it empty "
            "means 'unchanged', not 'none'.",
            "Where the password is kept"
        ).grid(row=6, column=0, columnspan=2, sticky="ew", pady=(8, 0))

    # ---- state ------------------------------------------------------

    def load(self) -> None:
        a = self.panel.cfg.account
        # Fall back to whatever a run would actually use. On a machine with an
        # existing scripts/.env the app already knows the username and the
        # project; leaving the boxes blank next to a status line naming both
        # would ask somebody to retype what is on screen above it.
        found = zooniverse.resolve(a.username, a.project_id)
        self.username.set(a.username or found.username)
        self.project.set(a.project_id or found.project_id)
        # Never pre-filled, even when one is saved: a box that renders the
        # password puts it on screen for anyone walking past, and into any
        # screen recording. Empty means "unchanged", not "none".
        self.password.set("")
        self.refresh()

    def collect(self) -> None:
        a = self.panel.cfg.account
        a.username = self.username.get().strip()
        a.project_id = self.project.get().strip()
        zooniverse.set_account(a.username, a.project_id)

    def refresh(self) -> None:
        """Say who is signed in, where the password is kept, and what is not."""
        self.collect()
        ready, message = zooniverse.credentials_status()
        self.status.configure(text=message,
                              text_color=T.OK if ready else T.TEXT_MUTED)
        can_save, why = zooniverse.keyring_available()
        self.sign_in_btn.configure(state="normal" if can_save else "disabled")
        self.forget_btn.configure(state="normal" if can_save else "disabled")
        if not can_save:
            self.note.configure(text=why.replace("\n\n", "  "))
            return
        saved = bool(zooniverse.stored_password(self.username.get().strip()))
        # Only the part that changes. Where the password lives is the same
        # sentence on both pages every time, so it sits in the fold below
        # rather than being read past twice on the way to the one fact here.
        self.note.configure(
            text=("A password is saved for this username." if saved
                  else "No password saved yet for this username."))

    # ---- actions ----------------------------------------------------

    def _sign_in(self) -> None:
        """Check the password with Zooniverse, then save it.

        Verified first on purpose: a typo found now costs a retype, and the
        same typo found later costs the start of a two-hour upload.
        """
        self.collect()
        user = self.username.get().strip()
        password = self.password.get()
        if not user or not password:
            self.panel.app.warn("Type the username and password first.")
            return
        can_save, why = zooniverse.keyring_available()
        if not can_save:
            self.panel.app.warn(why)
            return

        usable, reason = zooniverse.client_available()
        if usable:
            self.status.configure(text="Checking with Zooniverse…",
                                  text_color=T.TEXT_MUTED)
            self.panel.update_idletasks()
            try:
                zooniverse.verify(user, password)
            except Exception as exc:
                # Deliberately not echoing anything about the password, not
                # even its length: the message goes on screen and into the log.
                self.status.configure(
                    text=f"Zooniverse would not accept that sign-in: {exc}",
                    text_color=T.WARN)
                return
        try:
            zooniverse.save_credentials(user, password)
        except RuntimeError as exc:
            self.panel.app.warn(str(exc))
            return
        # Cleared on success so the password is not left sitting in a widget
        # for the rest of the session.
        self.password.set("")
        self.panel.app.save_config()
        self.refresh()
        if not usable:
            self.panel.app.warn(
                "Saved, but it could not be checked against Zooniverse "
                f"because the client will not load here.\n\n{reason}")

    def _forget(self) -> None:
        user = self.username.get().strip()
        if not self.panel.app.ask(
                f"Forget the saved Zooniverse password for {user}?\n\n"
                "Uploading and exporting will ask for it again."):
            return
        removed = zooniverse.forget_credentials(user)
        self.password.set("")
        self.refresh()
        if not removed:
            self.status.configure(text="There was no saved password to remove.",
                                  text_color=T.TEXT_MUTED)

    def _check(self) -> None:
        self.refresh()
        self.panel.app.log_lines(zooniverse.credentials_status()[1])


class UploadPanel(StagePanel):
    key = "upload"
    subtitle = ("Send the patches to Zooniverse, where volunteers will see "
                "them.")
    run_text = "Upload to Zooniverse"

    def build(self) -> None:
        self.about(
            "A check lists what would go up without contacting Zooniverse at "
            "all. The real run names the subject set and the count "
            "before it starts, because a subject set cannot be "
            "un-created and volunteers begin on it immediately.")
        c1 = self.card("Zooniverse account",
                       "Sign in once; the password is remembered by Windows, "
                       "not by this app's settings file.")
        self.account = AccountCard(self, c1)

        c2 = self.card("Subject set",
                       "Create a new set for a transect, or add into one that "
                       "already exists. The ID is the last number in the "
                       "subject set's Zooniverse URL.")
        self.mode = ctk.StringVar(value="new")
        radios = ctk.CTkFrame(c2.body, fg_color="transparent")
        radios.grid(row=0, column=0, sticky="w")
        for i, (value, text) in enumerate((("new", "Create a new set"),
                                           ("existing", "Add to an existing set"))):
            ctk.CTkRadioButton(
                radios, text=text, variable=self.mode, value=value,
                command=self._mode_changed, font=T.FONT_BODY,
                text_color=T.TEXT, fg_color=T.ACCENT,
                hover_color=T.ACCENT_HOVER, border_color=T.FIELD_BORDER,
            ).grid(row=0, column=i, sticky="w", padx=(0, 18))

        self.set_name = Field(c2.body, "New set name", width=230,
                              hint_text="2025_01_28_EBM_T6", caption_width=150)
        self.set_id = Field(c2.body, "Existing set ID", width=120,
                            hint_text="135054", caption_width=150,
                            validate=_check_digits("subject set id"))
        self.transect_id = label(c2.body, "", muted=True)
        for i, w in enumerate((self.set_name, self.set_id, self.transect_id)):
            w.grid(row=i + 1, column=0, sticky="ew", pady=(8 if i == 0 else 3, 0))

        c3 = self.card("How it runs",
                       "Subjects are flushed into the set every checkpoint, so "
                       "a dropped connection costs the current batch and "
                       "nothing more. Re-running skips anything already in "
                       "upload_log.csv.")
        self.limit = Field(c3.body, "Limit", width=80, hint_text="all",
                           caption_width=150, validate=self._check_limit)
        self.checkpoint = Field(c3.body, "Checkpoint every", width=80,
                                caption_width=150,
                                validate=_check_int("subjects between flushes"))
        self.pause = Field(c3.body, "Pause between (s)", width=80,
                           caption_width=150, validate=_check_float)
        self.stack(c3, self.limit, self.checkpoint, self.pause)

        c4 = self.card("Ready to upload")
        self.status = label(c4.body, "", muted=True)
        self.status.grid(row=0, column=0, sticky="ew")

    def _mode_changed(self) -> None:
        new = self.mode.get() == "new"
        self.set_name.enable(new)
        self.set_id.enable(not new)

    def _check_limit(self, text: str) -> tuple[bool, str]:
        if not text.isdigit() or int(text) < 1:
            return False, "leave empty for all"
        return True, f"first {int(text):,} rows only"

    def _metadata_csv(self) -> Path | None:
        out = self.cfg.output_dir
        return Path(out) / metadata.ZOONIVERSE_NAME if out else None

    def load(self) -> None:
        u = self.cfg.upload
        self.mode.set("existing" if u.subject_set_id else "new")
        self.set_name.set(u.subject_set_name)
        self.set_id.set(u.subject_set_id)
        self.limit.set(u.limit or "")
        self.checkpoint.set(u.checkpoint_every)
        self.pause.set(u.sleep)
        self._mode_changed()
        self.account.load()
        self.refresh()

    def refresh(self) -> None:
        cfg = self.cfg
        if not self.set_name.get():
            stem = metadata.sheet_stem(cfg.site_name, cfg.survey_date,
                                       cfg.transect_number)
            if stem != "transect":
                self.set_name.set(stem)
        self.transect_id.configure(
            text=f"Every subject is stamped transect_id "
                 f"'{cfg.transect_id or '(not set)'}' — set the prefix on "
                 f"{pipeline.refer('transect')}.")
        csv_path = self._metadata_csv()
        if csv_path and csv_path.is_file():
            try:
                rows = len(zooniverse.read_metadata(csv_path))
            except OSError:
                rows = 0
            done = len(zooniverse.load_upload_log(
                csv_path.parent / zooniverse.UPLOAD_LOG_NAME))
            self.status.configure(
                text=f"{rows:,} subjects in metadata.csv"
                     + (f", {done:,} already uploaded and would be skipped"
                        if done else ""))
        else:
            self.status.configure(text="No metadata.csv yet — write the sheets "
                                       f"first, {pipeline.refer('metadata')}.")

    def collect(self) -> None:
        u = self.cfg.upload
        new = self.mode.get() == "new"
        u.subject_set_name = self.set_name.get() if new else ""
        u.subject_set_id = "" if new else self.set_id.get()
        u.limit = self.limit.int_value(0)
        u.checkpoint_every = self.checkpoint.int_value(u.checkpoint_every)
        u.sleep = self.pause.float_value(u.sleep)
        self.account.collect()

    def validate(self) -> str | None:
        csv_path = self._metadata_csv()
        if not csv_path or not csv_path.is_file():
            return ("There is no metadata.csv in the output folder. Write the "
                    f"metadata sheets first — {pipeline.refer('metadata')}.")
        if not self.cfg.transect_id:
            return (f"Set the transect ID prefix on "
                    f"{pipeline.refer('transect')}. Every subject is "
                    "stamped with it, and it is how a classification is traced "
                    "back to a transect.")
        if self.mode.get() == "new" and not self.set_name.get():
            return "Name the new subject set."
        if self.mode.get() == "existing" and not self.set_id.get().isdigit():
            return ("Give the ID of the subject set to add to — the last "
                    "number in its Zooniverse URL.")
        usable, why = zooniverse.client_available()
        if not usable:
            return why
        ready, message = zooniverse.credentials_status()
        if not ready:
            return message
        return None

    def confirm(self) -> str | None:
        csv_path = self._metadata_csv()
        try:
            rows = len(zooniverse.read_metadata(csv_path))
        except OSError:
            rows = 0
        if self.cfg.upload.limit:
            rows = min(rows, self.cfg.upload.limit)
        target = (f"a new subject set called '{self.cfg.upload.subject_set_name}'"
                  if self.mode.get() == "new"
                  else f"subject set {self.cfg.upload.subject_set_id}")
        return (f"Upload up to {rows:,} subjects into {target}?\n\n"
                "Volunteers can start classifying as soon as the set is "
                "attached to a workflow, and subjects cannot be un-uploaded.")

    def on_result(self, result) -> None:
        self.refresh()
        set_id = result.advance.get("subject_set_id")
        if set_id:
            # The ID has to be recorded by hand in tracker.xlsx, so put it
            # somewhere it cannot scroll out of the log.
            self.status.configure(
                text=f"Subject set ID {set_id} — record this in tracker.xlsx",
                text_color=T.OK)


# --------------------------------------------------------------------------
#  6 - Export
# --------------------------------------------------------------------------


class ExportPanel(StagePanel):
    key = "export"
    subtitle = ("Ask Zooniverse for everything the volunteers have said so "
                "far.")
    run_text = "Download the answers"

    def build(self) -> None:
        self.about(
            "Give every subject set the points have passed through, not just "
            "the one they were uploaded into. A subject moves as it "
            "retires, and its classifications stay with whichever set "
            "it was in at the time \u2014 so leaving a set out "
            "silently loses the votes cast while it was there.")
        c0 = self.card("Zooniverse account",
                       f"The same sign-in as {pipeline.refer('upload')} "
                       f"\u2014 signing in on either page signs in for both.")
        self.account = AccountCard(self, c0)

        c1 = self.card(
            "Which subject sets",
            "The last number in a subject set's Zooniverse URL — "
            "zooniverse.org/lab/24397/subject-sets/135054. Separate several "
            "with commas; paste a column straight from tracker.xlsx if that "
            "is easier.")
        self.set_ids = Field(c1.body, "Subject set IDs", width=300,
                             hint_text="135009, 135054", caption_width=150,
                             validate=self._check_ids)
        self.set_ids.grid(row=0, column=0, sticky="ew")
        button(c1.body, "List the project's sets", self._list_sets, "ghost",
               width=180).grid(row=1, column=0, sticky="w", pady=(8, 0))
        self.sets_box = textbox(c1.body, height=132)
        self.sets_box.grid(row=2, column=0, sticky="ew", pady=(8, 0))
        hint(c1.body, "Which sets a transect's subjects are in is not knowable "
                      "from the upload log — they move. Listing them is a few "
                      "dozen rows, so pick from the list rather than "
                      "remembering."
             ).grid(row=3, column=0, sticky="ew", pady=(6, 0))

        c3 = self.card(
            "Don't download what you already have",
            "The multiple-choice and expert sets are shared by the whole "
            "project — and the big one takes"
            "minutes for Zooniverse to build."
            "If the export is already in the folder, it can be reused.")
        self.reuse = ctk.BooleanVar(value=False)
        checkbox(c3.body, "Reuse exports already in the folder",
                 command=self._reuse_toggled, variable=self.reuse).grid(
                     row=0, column=0, sticky="w")
        self.refresh = Field(c3.body, "…but re-download", width=300,
                             hint_text="none", caption_width=150,
                             validate=self._check_refresh)
        self.refresh.grid(row=1, column=0, sticky="ew", pady=(10, 0))
        self.reuse_note = hint(c3.body, "")
        self.reuse_note.grid(row=2, column=0, sticky="ew", pady=(8, 0))

        c2 = self.card("Where to save them",
                       "One CSV per subject set, plus a combined one. The "
                       f"combined file is what {pipeline.refer('rejoin')} "
                       "reads.")
        self.output = PathField(
            c2.body, "Export folder", kind="folder",
            title="Where should the exports go?")
        self.output.grid(row=0, column=0, sticky="ew")
        self.combined = Field(c2.body, "Combined CSV", width=260,
                              hint_text="all_classifications.csv",
                              caption_width=150,
                              validate=lambda s: (True, "the next step reads this"))
        self.combined.grid(row=1, column=0, sticky="ew", pady=(8, 0))
        self.why(c2,
                 "A subject that is a member of two sets comes back in both "
                 "of their exports, so combining them would count its votes "
                 "twice. The combined file keeps one row per "
                 "classification_id, which is Zooniverse's own id for a "
                 "single act of classifying — so what gets dropped is "
                 "literally the same record arriving twice.\n\n"
                 "It does NOT drop one person voting twice on the same "
                 "subject. Those are two separate classifications with two "
                 "ids, and both are kept and both count. That is rare but "
                 "real: on the December multi-choice export, 849 "
                 "(subject, person) pairs had more than one vote, 1,504 "
                 "extra votes out of 142,613 — and collapsing them to one "
                 "vote each moved the multi-choice verdict for 14 subjects "
                 "out of 17,547.",
                 "What counts as a duplicate")
        hint(c2.body, "Add a row to the Export Log sheet in tracker.xlsx "
                      "afterwards.").grid(row=2, column=0, sticky="ew",
                                          pady=(6, 0))

    def _check_ids(self, text: str) -> tuple[bool, str]:
        ids = export.parse_ids(text)
        if not ids:
            return False, "digits, separated by commas"
        self._update_reuse_note()
        return True, f"{len(ids)} subject set(s)"

    def _check_refresh(self, text: str) -> tuple[bool, str]:
        ids = export.parse_ids(text)
        if not ids:
            return False, "subject set IDs, or leave empty"
        return True, f"{len(ids)} downloaded anyway"

    def _reuse_toggled(self) -> None:
        self.refresh.enable(bool(self.reuse.get()))
        self._update_reuse_note()

    def _update_reuse_note(self) -> None:
        """Say which of the listed sets are already on disk, and how old.

        Age is the whole decision. A reused export has none of the votes cast
        since it was downloaded, so a point that reached consensus in the
        meantime reads as still being classified -- and an operator can only
        weigh that if the file's date is on screen next to the choice.
        """
        if not hasattr(self, "reuse_note"):
            return
        if not self.reuse.get():
            self.reuse_note.configure(
                text="Every set listed above will be generated fresh, which "
                     "is the safe answer and the slow one.",
                text_color=T.TEXT_MUTED)
            return
        folder = self.output.get() if hasattr(self, "output") else ""
        ids = export.parse_ids(self.set_ids.get())
        if not folder or not ids:
            self.reuse_note.configure(text="", text_color=T.TEXT_MUTED)
            return
        found, missing = [], []
        for set_id in ids:
            # By id from the log, or by the sanitised set name in the
            # filename for exports downloaded before the log existed. The
            # name needs Zooniverse, so only the log is consulted here.
            existing = export.find_existing(folder, set_id)
            if existing is None:
                missing.append(set_id)
            else:
                found.append(f"{set_id} ({export.describe_age(existing)})")
        bits = []
        if found:
            bits.append("already downloaded: " + ", ".join(found))
        if missing:
            # Not "will be generated": the run itself also matches on the
            # subject set's display name, which needs Zooniverse and so
            # cannot be checked from here. Saying they would be downloaded
            # would be wrong for every export that predates the log.
            bits.append(f"{len(missing)} not in {export.EXPORT_LOG_NAME}; the "
                        "run also matches on the set's name, so those may "
                        "still be reused — the check says which.")
        self.reuse_note.configure(text="  ·  ".join(bits) or
                                  "Nothing downloaded into this folder yet.",
                                  text_color=T.TEXT_MUTED)

    def _list_sets(self) -> None:
        """Fetch the project's subject sets so the operator can pick.

        Which sets hold a transect's subjects cannot be read off the upload
        log: retirement moves them. Listing is one cheap call and turns a
        memory exercise into a choice.
        """
        usable, why = zooniverse.client_available()
        if not usable:
            self.app.warn(why)
            return
        ready, message = zooniverse.credentials_status()
        if not ready:
            self.app.warn(message)
            return
        set_text(self.sets_box, "Asking Zooniverse…")
        self.update_idletasks()
        try:
            sets = export.list_project_sets()
        except Exception as exc:
            set_text(self.sets_box, f"Could not list the subject sets: {exc}")
            return
        if not sets:
            set_text(self.sets_box, "The project has no subject sets.")
            return
        # Which ones are already downloaded, so a set can be picked *and* the
        # decision about re-downloading it made from the same list.
        folder = self.output.get()
        lines = [f"{'ID':<9} {'subjects':>9}  {'on disk':<22} name"]
        for sid, name, count in sets:
            existing = export.find_existing(folder, sid, name) if folder else None
            have = export.describe_age(existing) if existing else "—"
            lines.append(f"{sid:<9} {count:>9,}  {have:<22} {name}")
        lines += ["", "Copy the IDs you want into the box above."]
        set_text(self.sets_box, "\n".join(lines))

    def load(self) -> None:
        e = self.cfg.export
        self.set_ids.set(e.subject_set_ids or self.cfg.upload.subject_set_id)
        root = Path(__file__).resolve().parent.parent.parent / "exports"
        self.output.set(e.output_dir or str(root))
        self.combined.set(e.combined_csv or self._suggest_combined())
        self.reuse.set(e.reuse_existing)
        self.refresh.set(e.refresh_ids)
        self.account.load()
        self._reuse_toggled()
        # The combined file is named per transect, and the name sticks in the
        # config. Moving to the next transect without changing it would
        # overwrite the previous one's combined export, which is the file its
        # the rejoin step reads.
        suggested = self._suggest_combined()
        if self.combined.get() and self.combined.get() != suggested:
            self.combined.note(f"{pipeline.refer('transect')} says "
                               f"{suggested}", ok=False)

    def _suggest_combined(self) -> str:
        stem = metadata.sheet_stem(self.cfg.site_name, self.cfg.survey_date,
                                   self.cfg.transect_number)
        return (f"{stem}_classifications.csv" if stem != "transect"
                else "all_classifications.csv")

    def collect(self) -> None:
        e = self.cfg.export
        e.subject_set_ids = self.set_ids.get()
        e.output_dir = self.output.get()
        e.combined_csv = self.combined.get()
        e.reuse_existing = bool(self.reuse.get())
        e.refresh_ids = self.refresh.get()
        self.account.collect()

    def validate(self) -> str | None:
        if not export.parse_ids(self.set_ids.get()):
            return ("Give at least one subject set ID — the last number in a "
                    "subject set's Zooniverse URL.")
        if not self.output.get():
            return "Choose where to save the exports."
        usable, why = zooniverse.client_available()
        if not usable:
            return why
        ready, message = zooniverse.credentials_status()
        if not ready:
            return message
        return None

    def confirm(self) -> str | None:
        ids = export.parse_ids(self.set_ids.get())
        combined = Path(self.output.get()) / (self.combined.get()
                                              or "all_classifications.csv")
        note = ""
        if combined.is_file():
            note = (f"\n\n{combined.name} already exists "
                    f"({export.describe_age(combined)}) and will be "
                    "overwritten. If that is another transect's combined "
                    "export, change the name first.")
        if self.reuse.get():
            forced = export.parse_ids(self.refresh.get())
            return (f"Generate exports for {len(ids)} subject set(s), reusing "
                    "any already in the folder?\n\n" + ", ".join(ids)
                    + (f"\n\nRe-downloaded anyway: {', '.join(forced)}"
                       if forced else "")
                    + "\n\nReused exports have none of the votes cast since "
                      "they were downloaded." + note)
        return (f"Ask Zooniverse to generate a fresh classifications export "
                f"for {len(ids)} subject set(s)?\n\n" + ", ".join(ids)
                + "\n\nEach one can take several minutes while their servers "
                  "build it." + note)


# --------------------------------------------------------------------------
#  8 - Rejoin
# --------------------------------------------------------------------------


class RejoinPanel(StagePanel):
    key = "rejoin"
    subtitle = "Turn the volunteers' answers into one final label per point."
    run_text = "Decide the final labels"

    def build(self) -> None:
        self.about(
            "This is where a transect finishes. It applies the project's vote "
            "rules to everything the volunteers said, writes the "
            "Toolbox import, and reports where every point stands: "
            "settled, still being classified, or waiting for a person "
            "in Toolbox.")
        # The counts go first, before the inputs. This is the page somebody
        # opens to ask "how much is done?", and burying the answer three cards
        # down means scrolling for it every time.
        c0 = self.card(
            "Where every point stands",
            "'Needs Toolbox' means Zooniverse is finished with the point and "
            "it is still unresolved — no more votes are coming, so a person "
            "has to label it.")
        self.status = textbox(c0.body, height=170)
        self.status.grid(row=0, column=0, sticky="ew")

        # Right under the counts, because it is the one thing on this page a
        # person can act on immediately: these points are unresolved only
        # because nothing knows which label the volunteers' answer means.
        # Hidden until a run finds some -- an empty card is a puzzle.
        self.unmapped_card = self.card(
            "Labels the labelset could not name",
            "The volunteers agreed, but their answer does not match a label "
            "in the labelset, so those points were left as Review. Say which "
            "label each one means and they will resolve on the next run.")
        self.unmapped_rows = ctk.CTkFrame(self.unmapped_card.body,
                                          fg_color="transparent")
        self.unmapped_rows.grid(row=0, column=0, sticky="ew")
        self.unmapped_rows.grid_columnconfigure(0, weight=1)
        self.map_btn = button(self.unmapped_card.body, "Map these labels",
                              self._add_expansions, "ghost", width=160)
        self.map_btn.grid(row=1, column=0, sticky="w", pady=(10, 0))
        self.map_note = hint(self.unmapped_card.body, "")
        self.map_note.grid(row=2, column=0, sticky="ew", pady=(6, 0))
        self._unmapped: list[tuple[str, object]] = []
        self._code_for: dict[str, str] = {}
        self.unmapped_card.grid_remove()

        c1 = self.card("What to join",
                       f"The Toolbox sheet {pipeline.refer('metadata')} made for "
                       f"this transect, and the combined export from "
                       f"{pipeline.refer('export')}.")
        self.toolbox = PathField(
            c1.body, "Toolbox CSV", kind="file",
            title="Select the Toolbox annotations CSV",
            filetypes=(("CSV", "*.csv"), ("All files", "*.*")))
        self.classifications = PathField(
            c1.body, "Classifications", kind="file",
            title="Select the combined classifications export",
            filetypes=(("CSV", "*.csv"), ("All files", "*.*")),
            on_change=self._csv_changed)
        self.annotations = PathField(
            c1.body, "Annotation JSON", kind="file",
            title="Select the Toolbox annotation JSON (optional)",
            filetypes=(("JSON", "*.json"), ("All files", "*.*")))
        self.output = PathField(
            c1.body, "Output folder", kind="folder",
            title="Where should the Toolbox import go?")
        for i, w in enumerate((self.toolbox, self.classifications,
                               self.annotations, self.output)):
            w.grid(row=i, column=0, sticky="ew", pady=(0 if i == 0 else 8, 0))
        hint(c1.body, "The annotation JSON is optional but wanted: Toolbox "
                      "needs it to keep the pixel-level fields, so without it "
                      "only the CSV is written."
             ).grid(row=4, column=0, sticky="ew", pady=(6, 0))

        c2 = self.card("The rules",
                       "As configured in scripts/zooni_to_toolbox_annot.py — "
                       "the same rules Caesar is set up with. An expert answer "
                       "beats a crowd one, and a multiple-choice consensus "
                       "beats a yes/no denial.")
        self.rules = textbox(c2.body, height=104)
        self.rules.grid(row=0, column=0, sticky="ew")
        flags = ctk.CTkFrame(c2.body, fg_color="transparent")
        flags.grid(row=1, column=0, sticky="ew", pady=(10, 0))
        self.use_yn = ctk.BooleanVar(value=True)
        self.use_yn_exp = ctk.BooleanVar(value=True)
        self.use_multi = ctk.BooleanVar(value=True)
        self.use_multi_exp = ctk.BooleanVar(value=True)
        for i, (text, var) in enumerate((
                ("Yes/No crowd", self.use_yn),
                ("Yes/No expert", self.use_yn_exp),
                ("Multi-choice crowd", self.use_multi),
                ("Multi-choice expert", self.use_multi_exp))):
            checkbox(flags, text, variable=var).grid(
                row=i // 2, column=i % 2, sticky="w", padx=(0, 24), pady=2)
        hint(c2.body, "Leave all four on for a normal run. Turning one off is "
                      "for working out why a point resolved the way it did."
             ).grid(row=2, column=0, sticky="ew", pady=(8, 0))

        c3 = self.card(
            "Volunteers to leave out",
            "Their votes are dropped before the rules see them. Normally "
            "empty.")
        self.exclude = Field(c3.body, "User names", width=360,
                             hint_text="nobody", caption_width=150,
                             validate=_check_user_list)
        self.exclude.grid(row=0, column=0, sticky="ew")
        hint(c3.body, "Every output carries their name in its filename — "
                      "toolbox_import_without-<name>.csv — so a what-if run "
                      "cannot land on top of the import you meant to keep."
             ).grid(row=1, column=0, sticky="ew", pady=(6, 0))
        self.why(c3,
                 "This changes final labels, which is further than the report "
                 "goes. A point at 13 yes to 5 no is unresolved; take one "
                 "'no' out and it settles, with a label that travels to "
                 "Toolbox and into the percent cover.\n\n"
                 "So the honest use is comparison: run it both ways and see "
                 "which points moved. If one account's second-long clicks are "
                 "deciding points, that is worth knowing before the labels "
                 "are relied on.\n\n"
                 "Zooniverse still counted those votes and retired subjects "
                 "on them. Nothing here reaches back to change that.",
                 "Why this is a comparison, not a fix")

    def _csv_changed(self, path: str) -> None:
        if not path:
            self.classifications.note("")
            return
        p = Path(path)
        if not p.is_file():
            self.classifications.note("no file at that path", ok=False)
            return
        self.classifications.note(f"{p.stat().st_size / 1e6:.1f} MB", ok=True)

    def load(self) -> None:
        r = self.cfg.rejoin
        cfg = self.cfg
        out = Path(cfg.output_dir) if cfg.output_dir else None
        default_toolbox = ""
        if out is not None:
            candidate = out / metadata.toolbox_csv_name(
                cfg.site_name, cfg.survey_date, cfg.transect_number)
            if candidate.is_file():
                default_toolbox = str(candidate)
        self.toolbox.set(r.toolbox_csv or default_toolbox)
        self.classifications.set(r.classifications_csv or cfg.report.export_csv)
        self.annotations.set(r.annotations_json)
        self.output.set(r.output_dir or (str(out) if out else ""))
        self.use_yn.set(r.use_yesno)
        self.use_yn_exp.set(r.use_yesno_expert)
        self.use_multi.set(r.use_multi)
        self.use_multi_exp.set(r.use_multi_expert)
        self.exclude.set(r.exclude_users)
        self._show_rules()
        if not self.status.get("1.0", "end").strip():
            set_text(self.status,
                     "Not run yet.\n\n"
                     "Run this stage to see how many points are settled, how "
                     "many are still\nbeing classified on Zooniverse, and how "
                     "many are waiting for a person\nin Toolbox. A check "
                     "reports the counts without writing anything.")

    def _show_rules(self) -> None:
        if not rejoin.available():
            set_text(self.rules,
                     f"{rejoin.LINKER} is missing — it ships alongside this "
                     "app in the scripts folder.")
            return
        try:
            set_text(self.rules, "\n".join(rejoin.workflow_summary()))
        except Exception as exc:
            set_text(self.rules, f"Could not read the rules: {exc}")

    def refresh(self) -> None:
        self.load()

    def collect(self) -> None:
        r = self.cfg.rejoin
        r.toolbox_csv = self.toolbox.get()
        r.classifications_csv = self.classifications.get()
        r.annotations_json = self.annotations.get()
        r.output_dir = self.output.get()
        r.use_yesno = bool(self.use_yn.get())
        r.use_yesno_expert = bool(self.use_yn_exp.get())
        r.use_multi = bool(self.use_multi.get())
        r.use_multi_expert = bool(self.use_multi_exp.get())
        r.exclude_users = self.exclude.get()

    def validate(self) -> str | None:
        if not rejoin.available():
            return (f"The linker is missing: {rejoin.LINKER}. It ships "
                    "alongside this app in the scripts folder.")
        for widget, what in ((self.toolbox, "Toolbox annotations CSV"),
                             (self.classifications, "classifications export")):
            path = widget.get()
            if not path:
                return f"Choose the {what}."
            if not Path(path).is_file():
                return f"There is no file at {path}."
        if self.annotations.get() and not Path(self.annotations.get()).is_file():
            return f"There is no file at {self.annotations.get()}."
        if not self.cfg.classify.labelset:
            return (f"Choose the labelset JSON on "
                    f"{pipeline.refer('patches')}. The rules map a "
                    "volunteer's answer onto it.")
        if not any((self.use_yn.get(), self.use_yn_exp.get(),
                    self.use_multi.get(), self.use_multi_exp.get())):
            return "Turn on at least one workflow."
        if not self.output.get():
            return "Choose where the Toolbox import should go."
        return None

    def confirm(self) -> str | None:
        return (f"Write the Toolbox import into {self.output.get()}?\n\n"
                "Existing toolbox_import.csv and qaqc_classifications.csv "
                "there are overwritten.")

    def on_result(self, result) -> None:
        # The counts only. Which files were written is in the log; leading the
        # card with that pushes the numbers out of view.
        block = result.advance.get("status_block")
        set_text(self.status, block or result.summary())
        self._show_unmapped(result.advance.get("unmapped") or [])

    # ---- mapping a label the labelset does not have --------------

    def _show_unmapped(self, pairs) -> None:
        """One row per label the rules could not map, with a code to pick."""
        for child in self.unmapped_rows.winfo_children():
            child.destroy()
        self._unmapped = []
        if not pairs:
            self.unmapped_card.grid_remove()
            return

        try:
            choices = rejoin.label_choices(self.cfg.classify.labelset)
        except (OSError, ValueError) as exc:
            self.unmapped_card.grid()
            label(self.unmapped_rows,
                  f"Could not read the labelset: {exc}").grid(
                      row=0, column=0, sticky="ew")
            self.map_btn.configure(state="disabled")
            return

        # "CODE — long name" reads better in a dropdown than a bare code, and
        # the code is recovered from this map rather than by splitting the
        # string back apart on a dash the long names also contain.
        self._code_for = {f"{code} — {long_name}": code
                          for code, long_name in choices}
        values = list(self._code_for)
        self.map_btn.configure(state="normal")
        for i, (raw, count) in enumerate(pairs):
            row = ctk.CTkFrame(self.unmapped_rows, fg_color="transparent")
            row.grid(row=i, column=0, sticky="ew", pady=3)
            # The gap goes between the name and the count, so the count sits
            # next to the dropdown it belongs with rather than stranded beside
            # the label with a hand's width of nothing after it.
            row.grid_columnconfigure(0, weight=1)
            # The raw choice text can be a whole line of image markdown, so it
            # is shown cleaned -- the same text the rules look up.
            shown = rejoin.clean_choice(raw)
            label(row, f"{shown}", font=T.FONT_BODY).grid(
                row=0, column=0, sticky="w")
            label(row, f"{count:,} point(s)", muted=True).grid(
                row=0, column=1, sticky="e", padx=(10, 12))
            picker = combobox(row, values, width=260)
            picker.set("")
            picker.grid(row=0, column=2, sticky="e")
            self._unmapped.append((raw, picker))
        self.map_note.configure(
            text="Written to label_expansions.json beside "
                 f"{rejoin.LINKER.name}, so the command-line script uses the "
                 "same mappings. Leave a row blank to skip it.",
            text_color=T.TEXT_MUTED)
        self.unmapped_card.grid()

    def _add_expansions(self) -> None:
        mapping = {}
        for raw, picker in self._unmapped:
            chosen = picker.get().strip()
            if not chosen:
                continue
            # Typed as well as picked: accept a bare code too.
            mapping[raw] = self._code_for.get(chosen, chosen)
        if not mapping:
            self.map_note.configure(
                text="Pick a label for at least one row first.",
                text_color=T.WARN)
            return
        try:
            outcome = rejoin.add_expansions(mapping, self.cfg.classify.labelset)
        except Exception as exc:
            self.map_note.configure(text=f"Could not save the mapping: {exc}",
                                    text_color=T.WARN)
            return
        self.app.log_lines(outcome.summary(), warn=not outcome.ok)
        self.map_note.configure(
            text=" · ".join(line.strip()
                            for line in outcome.summary().splitlines()
                            if line.strip()),
            text_color=T.TEXT_MUTED if outcome.ok else T.WARN)
        # A row that took is settled; freezing its picker stops it being
        # mapped twice and shows at a glance which ones still want an answer.
        left = 0
        for raw, picker in self._unmapped:
            if rejoin.clean_choice(raw) in outcome.added:
                picker.configure(state="disabled")
            else:
                left += 1
        self.map_btn.configure(state="normal" if left else "disabled")


# --------------------------------------------------------------------------
#  9 - Report
# --------------------------------------------------------------------------


class ReportPanel(StagePanel):
    key = "report"
    subtitle = ("An Excel summary of an export: how far along the project "
                "is, and who answered what.")
    run_text = "Build the report"

    def build(self) -> None:
        self.about(
            "Eight sheets: an overview; how far along each transect is; "
            "one row per workflow; one per subject; one per volunteer; "
            "the breakdown of which answers were given; one per source "
            "photo; and how long classifications took.\n\n"
            "Nothing here changes anything \u2014 it reads an export and "
            "writes a workbook, so it can be run as often as you like, "
            "on any transect or all of them at once.",
            "What is in the workbook")
        c1 = self.card(
            "The export to summarise",
            f"The combined CSV from {pipeline.refer('export')}, or any "
            "classifications export you have downloaded by hand.")
        self.export_csv = PathField(
            c1.body, "Export CSV", kind="file",
            title="Select the combined classifications export",
            filetypes=(("CSV", "*.csv"), ("All files", "*.*")),
            on_change=self._csv_changed)
        self.export_csv.grid(row=0, column=0, sticky="ew")
        self.output = PathField(c1.body, "Report folder", kind="folder",
                                title="Where should the workbook go?")
        self.output.grid(row=1, column=0, sticky="ew", pady=(8, 0))

        c2 = self.card(
            "Which transects",
            "One, several, or all of them. The multiple-choice and expert "
            "subject sets are shared by the whole project, so an export of "
            "them carries every transect's subjects — left empty, a report "
            "meant for one transect summarises all of them.")
        self.transect = Field(c2.body, "Transect IDs", width=360,
                              hint_text="all transects", caption_width=150,
                              validate=self._check_transects)
        self.transect.grid(row=0, column=0, sticky="ew")
        button(c2.body, "List the transects in this export",
               self._list_transects, "ghost", width=220).grid(
                   row=1, column=0, sticky="w", pady=(8, 0))
        self.transects_box = textbox(c2.body, height=150)
        self.transects_box.grid(row=2, column=0, sticky="ew", pady=(8, 0))
        hint(c2.body, "Matched against the transect_id stamped on each "
                      "subject, so it has to be exact — EBM_W25_T6, not "
                      "EBM_T6. Separate several with commas; the per-transect "
                      "sheet then has a row each, which is how two transects "
                      "get compared."
             ).grid(row=3, column=0, sticky="ew", pady=(6, 0))

        c4 = self.card("Other filters", "Both optional.")
        self.workflow = Field(c4.body, "Workflow ID", width=120,
                              hint_text="all", caption_width=150,
                              validate=_check_digits("one workflow only"))
        self.source = Field(c4.body, "Source image", width=230,
                            hint_text="all", caption_width=150,
                            validate=lambda s: (True, "that still only"))
        self.stack(c4, self.workflow, self.source)

        c6 = self.card(
            "Volunteers to leave out",
            "Their classifications are dropped before anything counts them — "
            "the vote thresholds included. Normally empty.")
        self.exclude = Field(c6.body, "User names", width=360,
                             hint_text="nobody", caption_width=150,
                             validate=_check_user_list)
        self.exclude.grid(row=0, column=0, sticky="ew")
        hint(c6.body, "Spelt as the export has it; capitals do not matter. "
                      "Separate several with commas. The workbook is named "
                      "after whoever was left out, so it cannot be taken for "
                      "the real report a week later."
             ).grid(row=1, column=0, sticky="ew", pady=(6, 0))
        self.why(c6,
                 "One account answering in a second, always the same way, "
                 "does not only add noise. On a patch retired at five votes "
                 "it is a fifth of the crowd, and a patch sitting at 13 yes "
                 "to 5 no is one vote under the 75% threshold — so it lands "
                 "in the Toolbox pile, which is work for you.\n\n"
                 "Leaving the account out and building the report again says "
                 "how many patches that happened to. The two reports side by "
                 "side are the answer; neither on its own is.\n\n"
                 "What this is not is a correction. Zooniverse counted those "
                 "votes and retired subjects on them, and has no idea they "
                 "are being left out here. This is what the rest of the crowd "
                 "would have decided — a second opinion to hold against the "
                 "record, not a replacement for it.",
                 "What leaving somebody out does, and does not, do")

        c5 = self.card(
            "Still queued on Zooniverse",
            "Optional, and the only part of this page that signs in.")
        self.queues_var = ctk.BooleanVar(value=False)
        self.queues_box = checkbox(
            c5.body, "Ask which of the Toolbox pile is still in a subject set",
            variable=self.queues_var, command=self._queues_toggled)
        self.queues_box.grid(row=0, column=0, sticky="w")
        self.queue_sets = Field(c5.body, "Subject set IDs", width=300,
                                hint_text="e.g. 137142, 137143",
                                caption_width=150,
                                validate=_check_digits("set(s)"))
        self.queue_sets.grid(row=1, column=0, sticky="ew", pady=(8, 0))
        self.why(c5,
                 "An export only holds classifications. A subject sitting in "
                 "a set nobody has opened yet has none, so it leaves no rows "
                 "at all — and from the file alone that looks exactly like a "
                 "subject which was never in that workflow. The report then "
                 "reads it as finished with the stage, and if it never "
                 "reached a threshold it is counted as yours to do in "
                 "Toolbox.\n\n"
                 "Only the subject set knows what is in it, so this asks. "
                 "Name the review sets rather than the transect's own: the "
                 "transect set is where subjects start, and nothing there is "
                 "waiting on anybody.\n\n"
                 "It reads and changes nothing, so it runs on a check too — "
                 "a check is where you are deciding whether the Toolbox "
                 "number is worth acting on. Large sets take a few minutes "
                 "to list.",
                 "Why the export cannot answer this")

        c3 = self.card("Analysis tool")
        self.tool = label(c3.body, "", muted=True)
        self.tool.grid(row=0, column=0, sticky="ew")

    def _queues_toggled(self) -> None:
        """The IDs field is useless without the tick, and vice versa."""
        if self.queues_var.get() and not self.queue_sets.get():
            self.queue_sets.note("name at least one set", ok=False)
        else:
            self.queue_sets.note("")

    @staticmethod
    def _check_transects(text: str) -> tuple[bool, str]:
        ids = [t.strip() for t in text.split(",") if t.strip()]
        if not ids:
            return False, "e.g. EBM_W25_T6"
        return True, f"{len(ids)} transect(s)" if len(ids) > 1 else "that one"

    def _list_transects(self) -> None:
        """What is actually in the export, so the filter can be filled in.

        Guessing is not good enough here: an export of the shared sets holds
        whichever transects happened to be in them, which is not something
        anybody can recall. Streamed rather than flattened -- three seconds
        against twenty on a 250 MB file.
        """
        path = self.export_csv.get()
        if not path or not Path(path).is_file():
            self.app.warn("Choose the classifications export CSV first.")
            return
        size = Path(path).stat().st_size / 1e6
        set_text(self.transects_box,
                 f"Reading {Path(path).name} ({size:,.0f} MB)…")
        self.update_idletasks()
        try:
            found = report.transects_in(path)
        except (OSError, ValueError) as exc:
            set_text(self.transects_box, f"Could not read the export: {exc}")
            return
        if not found:
            set_text(self.transects_box, "That export has no rows.")
            return
        lines = [f"{'transect':<14} {'classifications':>15} {'subjects':>9}"]
        for key, rows, subjects in found:
            lines.append(f"{key or '(no transect_id)':<14} {rows:>15,} "
                         f"{subjects:>9,}")
        lines += ["", "Copy the ones you want into the box above, "
                      "comma-separated."]
        named = [key for key, _r, _s in found if key]
        if len(named) > 1:
            lines.append(f"All of them: {', '.join(named)}")
        set_text(self.transects_box, "\n".join(lines))

    def _csv_changed(self, path: str) -> None:
        if not path:
            self.export_csv.note("")
            return
        p = Path(path)
        if not p.is_file():
            self.export_csv.note("no file at that path", ok=False)
            return
        self.export_csv.note(f"{p.stat().st_size / 1e6:.1f} MB", ok=True)
        if not self.output.get():
            self.output.set(p.parent.parent / "reports"
                            if p.parent.name == "exports" else p.parent / "reports")

    def load(self) -> None:
        r = self.cfg.report
        self.export_csv.set(r.export_csv
                            or self.cfg.rejoin.classifications_csv)
        self.output.set(r.output_dir)
        self.workflow.set(r.workflow_id)
        self.source.set(r.source_image)
        # Defaults to the transect the first step was pointed at, almost
        # always the one being reported on. Typed once, not twice.
        self.transect.set(r.transect_id or self.cfg.transect_id)
        self.queues_var.set(bool(r.check_queues))
        self.queue_sets.set(r.queue_set_ids)
        self.exclude.set(r.exclude_users)
        tool = report.analyser_path()
        self.tool.configure(
            text=(f"Delegates to {tool.name} in scripts/."
                  if report.available()
                  else f"{tool} is missing — it ships alongside "
                       "this app in the scripts folder."),
            text_color=T.TEXT_MUTED if report.available() else T.WARN)

    def collect(self) -> None:
        r = self.cfg.report
        r.export_csv = self.export_csv.get()
        r.output_dir = self.output.get()
        r.workflow_id = self.workflow.get()
        r.source_image = self.source.get()
        r.transect_id = self.transect.get()
        r.check_queues = bool(self.queues_var.get())
        r.queue_set_ids = self.queue_sets.get()
        r.exclude_users = self.exclude.get()

    def validate(self) -> str | None:
        if not report.available():
            return (f"The analysis tool is missing: {report.analyser_path()}. "
                    "It ships alongside this app in the scripts folder.")
        if not self.export_csv.get():
            return "Choose the classifications export CSV."
        if not Path(self.export_csv.get()).is_file():
            return f"There is no file at {self.export_csv.get()}."
        if not self.output.get():
            return "Choose where the workbook should go."
        if self.queues_var.get() and not self.queue_sets.get().strip():
            return ("Name the subject set(s) to ask about, or untick "
                    "'Ask which of the Toolbox pile is still in a subject "
                    "set'.")
        return None


# --------------------------------------------------------------------------
#  Tool - Check a volunteer
# --------------------------------------------------------------------------


class VolunteerPanel(StagePanel):
    """One volunteer's answers, next to what everybody else said.

    Not numbered, and not in the rail's workflow list: it reads an export and
    answers a question about a person, which is not a step on the way to
    anything. The report says how the project is doing; this says whether one
    volunteer can be relied on.
    """

    key = "volunteer"
    subtitle = ("See one volunteer's answers beside what everybody else "
                "said about the same patches.")
    run_text = "Review this volunteer"

    def build(self) -> None:
        c1 = self.card("The export to read")
        self.export_csv = PathField(
            c1.body, "Export CSV", kind="file",
            title="Select the classifications export",
            filetypes=(("CSV", "*.csv"), ("All files", "*.*")),
            on_change=self._csv_changed)
        self.export_csv.grid(row=0, column=0, sticky="ew")
        self.output = PathField(c1.body, "Report folder", kind="folder",
                                title="Where should the workbook go?")
        self.output.grid(row=1, column=0, sticky="ew", pady=(8, 0))

        c2 = self.card(
            "Which volunteer",
            "The Zooniverse user name, spelt exactly as the export has it. "
            "Capitals do not matter.")
        self.user = Field(c2.body, "User name", width=300,
                          hint_text="e.g. reidtosa", caption_width=130,
                          validate=self._check_user)
        self.user.grid(row=0, column=0, sticky="ew")
        button(c2.body, "List the volunteers in this export",
               self._list_users, "ghost", width=250).grid(
                   row=1, column=0, sticky="w", pady=(8, 0))
        self.users_box = textbox(c2.body, height=190)
        self.users_box.grid(row=2, column=0, sticky="ew", pady=(8, 0))
        hint(c2.body, "Signed-out volunteers show up as not-logged-in-<hash>. "
                      "There is no point reviewing one: the hash is a browser "
                      "session, not a person, so each is a handful of answers "
                      "by somebody who cannot be found again."
             ).grid(row=3, column=0, sticky="ew", pady=(6, 0))

        c3 = self.card(
            "How the answers are judged",
            "Each answer is compared with an expert's where there was one, "
            "and otherwise with what the other volunteers said \u2014 never "
            "counting their own vote.")
        self.why(c3,
                 "Their own vote is taken out before the others are counted. "
                 "On a patch retired at five votes a volunteer is a fifth of "
                 "the consensus they would otherwise be measured against, so "
                 "leaving it in would score somebody who just agrees with "
                 "everyone as right by definition.\n\n"
                 "Every row carries how many others voted and how much they "
                 "agreed, so a solid reference can be told from a thin "
                 "one.\n\n"
                 "Multiple-choice answers are also compared at the group "
                 "level \u2014 kelp against red algae against substrate "
                 "\u2014 because almost nobody agrees on the exact species, "
                 "and a rate at that level mostly measures how hard the "
                 "question is rather than who answered it.")

        c4 = self.card(
            "What comes out",
            "An Excel workbook of six sheets, plus the full table as a CSV "
            "beside it.")
        self.why(c4,
                 "The sheets are: a plain-language summary; every "
                 "classification they made with the reference answer beside "
                 "it; just the disagreements, expert ones first; the answers "
                 "they reach for most against what the reference says; which "
                 "answers they mix up; and how every other volunteer on the "
                 "same patches scored.\n\n"
                 "The CSV repeats the per-classification sheet because a "
                 "busy volunteer runs past what Excel is comfortable with.",
                 "What is on each sheet")

    @staticmethod
    def _check_user(text: str) -> tuple[bool, str]:
        name = text.strip()
        if not name:
            return False, "a Zooniverse user name"
        if name.lower().startswith("not-logged-in"):
            return False, "that is a signed-out session, not a person"
        return True, "that volunteer"

    def _list_users(self) -> None:
        """Who is actually in the export, so the name can be copied not typed.

        A user name cannot be guessed and a near miss finds nothing, so the
        list is the difference between this tool working first time and
        somebody trying four spellings of the same person.
        """
        path = self.export_csv.get()
        if not path or not Path(path).is_file():
            self.app.warn("Choose the classifications export CSV first.")
            return
        size = Path(path).stat().st_size / 1e6
        set_text(self.users_box,
                 f"Reading {Path(path).name} ({size:,.0f} MB)...")
        self.update_idletasks()
        try:
            found = volunteers.users_in(path)
        except (OSError, ValueError) as exc:
            set_text(self.users_box, f"Could not read the export: {exc}")
            return
        if not found:
            set_text(self.users_box, "That export has no rows.")
            return
        named = [row for row in found
                 if not row[0].lower().startswith("not-logged-in")]
        anon = len(found) - len(named)
        lines = [f"{'volunteer':<34}{'classifications':>15}{'subjects':>10}"]
        for name, rows, subjects in named[:300]:
            lines.append(f"{name:<34}{rows:>15,}{subjects:>10,}")
        if len(named) > 300:
            lines.append(f"... and {len(named) - 300:,} more, "
                         "fewer classifications each")
        lines += ["", f"{len(named):,} signed-in volunteer(s)"]
        if anon:
            lines.append(f"{anon:,} signed-out session(s), not listed")
        lines.append("Copy a name into the box above.")
        set_text(self.users_box, "\n".join(lines))

    def _csv_changed(self, path: str) -> None:
        if not path:
            self.export_csv.note("")
            return
        p = Path(path)
        if not p.is_file():
            self.export_csv.note("no file at that path", ok=False)
            return
        self.export_csv.note(f"{p.stat().st_size / 1e6:.1f} MB", ok=True)
        if not self.output.get():
            self.output.set(p.parent.parent / "reports"
                            if p.parent.name == "exports" else p.parent / "reports")

    def load(self) -> None:
        v = self.cfg.volunteer
        # Falls back to whichever export the other two export-reading pages
        # were pointed at, which is almost always the one meant here too.
        self.export_csv.set(v.export_csv or self.cfg.report.export_csv
                            or self.cfg.rejoin.classifications_csv)
        self.output.set(v.output_dir)
        self.user.set(v.user_name)
        # Setting the export path fires the handler that would fill the folder
        # in, but the line above then writes the stored (empty) value over it.
        # Derived here instead, so the page is runnable the first time it is
        # opened rather than refusing until the CSV is picked a second time.
        if not self.output.get() and self.export_csv.get():
            self._csv_changed(self.export_csv.get())

    def collect(self) -> None:
        v = self.cfg.volunteer
        v.export_csv = self.export_csv.get()
        v.output_dir = self.output.get()
        v.user_name = self.user.get().strip()

    def validate(self) -> str | None:
        if not report.available():
            return (f"The analysis tool is missing: {report.analyser_path()}. "
                    "This page borrows its vote-counting rules, so the two "
                    "always agree on what consensus means.")
        if not self.export_csv.get():
            return "Choose the classifications export CSV."
        if not Path(self.export_csv.get()).is_file():
            return f"There is no file at {self.export_csv.get()}."
        if not self.user.get().strip():
            return ("Give the volunteer's Zooniverse user name. "
                    "'List the volunteers in this export' shows the spelling.")
        if not self.output.get():
            return "Choose where the workbook should go."
        return None


# --------------------------------------------------------------------------
#  Tool - Check the training set
# --------------------------------------------------------------------------


class TrainingPanel(StagePanel):
    """How the volunteers are doing on the subjects whose answer we know.

    The volunteer page scores one person against the crowd, which is the best
    that can be done on an ordinary patch. On a training subject there is a
    known answer, so this scores everybody against it \u2014 and the same rows
    say which training subjects are themselves suspect, and whether people get
    better the more of them they see.
    """

    key = "training"
    subtitle = ("How everyone is doing on the training subjects \u2014 the "
                "ones with a known answer in the Yes/No workflow.")
    run_text = "Check the training set"

    def build(self) -> None:
        self.about(
            "Six sheets: a plain-language summary; one row per volunteer with "
            "their score; one row per training subject, the ones most people "
            "get wrong first; accuracy by how many training subjects somebody "
            "has already seen; every answer; and just the wrong ones.\n\n"
            "Nothing here changes anything \u2014 it reads an export and "
            "writes a workbook.",
            "What is in the workbook")

        c1 = self.card(
            "The export to read",
            "A project export, or the export of a set the training subjects "
            "are in. A per-transect export will not have any: training "
            "subjects live in their own set.")
        self.export_csv = PathField(
            c1.body, "Export CSV", kind="file",
            title="Select the classifications export",
            filetypes=(("CSV", "*.csv"), ("All files", "*.*")),
            on_change=self._csv_changed)
        self.export_csv.grid(row=0, column=0, sticky="ew")
        self.output = PathField(c1.body, "Report folder", kind="folder",
                                title="Where should the workbook go?")
        self.output.grid(row=1, column=0, sticky="ew", pady=(8, 0))

        c2 = self.card(
            "How the answers are judged",
            "Against the answer the training subject was built with \u2014 "
            "not against the other volunteers, as the volunteer page has to.")
        self.why(c2,
                 "Zooniverse marks a training answer right or wrong as it is "
                 "given, and writes its own verdict into most "
                 "classifications. Those are used as they stand: it is what "
                 "the volunteer was actually shown.\n\n"
                 "Rather more than a quarter of them carry no verdict \u2014 "
                 "they came through a client that did not record one. For "
                 "those the answer key is applied instead. The key itself is "
                 "read off the classifications Zooniverse did mark, because "
                 "the subject's metadata gives the correct answer as an index "
                 "(\"0\") and nothing in the export says which answer the "
                 "index means. Where a verdict and the key both exist they "
                 "agree on every row.\n\n"
                 "If no verdict was ever recorded for a task, nothing is "
                 "assumed: those answers are left unscored and the summary "
                 "says so. Guessing the key would mark every volunteer wrong "
                 "at once.",
                 "Where the right answer comes from")

        c3 = self.card(
            "The training subject set",
            "Optional, and the only part of this page that signs in.")
        self.set_var = ctk.BooleanVar(value=False)
        self.set_box = checkbox(
            c3.body, "Ask which training subjects nobody has been shown yet",
            variable=self.set_var, command=self._set_toggled)
        self.set_box.grid(row=0, column=0, sticky="w")
        self.set_ids = Field(c3.body, "Subject set IDs", width=300,
                             hint_text="e.g. 138298", caption_width=150,
                             validate=_check_digits("set(s)"))
        self.set_ids.grid(row=1, column=0, sticky="ew", pady=(8, 0))
        self.why(c3,
                 "The workbook does not need this. Training subjects are "
                 "found by their own metadata \u2014 every one carries "
                 "#training_subject \u2014 so they are picked out of the "
                 "export wherever they happen to live, and a subject linked "
                 "to a second set is still found.\n\n"
                 "What the export cannot tell you is the other direction: a "
                 "training subject nobody has met has no classifications, so "
                 "it leaves no rows, and from the file alone it cannot be "
                 "told apart from one that is not in the set at all. Naming "
                 "the set answers that \u2014 how many of its subjects have "
                 "never been shown.",
                 "What naming the set adds")

    def _set_toggled(self) -> None:
        """The IDs field is useless without the tick, and vice versa."""
        if self.set_var.get() and not self.set_ids.get():
            self.set_ids.note("name at least one set", ok=False)
        else:
            self.set_ids.note("")

    def _csv_changed(self, path: str) -> None:
        if not path:
            self.export_csv.note("")
            return
        p = Path(path)
        if not p.is_file():
            self.export_csv.note("no file at that path", ok=False)
            return
        self.export_csv.note(f"{p.stat().st_size / 1e6:.1f} MB", ok=True)
        if not self.output.get():
            self.output.set(p.parent.parent / "reports"
                            if p.parent.name == "exports"
                            else p.parent / "reports")

    def load(self) -> None:
        t = self.cfg.training
        self.export_csv.set(t.export_csv or self.cfg.report.export_csv
                            or self.cfg.rejoin.classifications_csv)
        self.output.set(t.output_dir)
        self.set_var.set(bool(t.check_set))
        self.set_ids.set(t.subject_set_ids)
        # Same reason the volunteer page does this: setting the path above
        # fires the handler that fills the folder in, and the stored (empty)
        # value is then written over it.
        if not self.output.get() and self.export_csv.get():
            self._csv_changed(self.export_csv.get())

    def collect(self) -> None:
        t = self.cfg.training
        t.export_csv = self.export_csv.get()
        t.output_dir = self.output.get()
        t.check_set = bool(self.set_var.get())
        t.subject_set_ids = self.set_ids.get().strip()

    def validate(self) -> str | None:
        if not report.available():
            return (f"The analysis tool is missing: {report.analyser_path()}. "
                    "This page borrows its workbook writer.")
        if not self.export_csv.get():
            return "Choose the classifications export CSV."
        if not Path(self.export_csv.get()).is_file():
            return f"There is no file at {self.export_csv.get()}."
        if not self.output.get():
            return "Choose where the workbook should go."
        if self.set_var.get() and not self.set_ids.get().strip():
            return ("Give the training subject set's ID, or untick "
                    "'Ask which training subjects nobody has been shown yet'.")
        return None


# --------------------------------------------------------------------------
#  Tool - Retire in Zooniverse
# --------------------------------------------------------------------------


class RetirePanel(StagePanel):
    """Take settled patches out of the volunteers' queue.

    The only page besides Upload that changes something on Zooniverse, and the
    only one that changes what other people are looking at, so the check is
    worth more here than anywhere else: it lists exactly what would go, and the
    confirmation puts the count in the question.
    """

    key = "retire"
    subtitle = ("Stop volunteers being shown patches whose answer is already "
                "settled.")
    run_text = "Retire on Zooniverse"

    def build(self) -> None:
        c1 = self.card(
            "Worked out from an export",
            f"Reads the combined CSV from {pipeline.refer('export')}. Both "
            "rules use the same vote thresholds as the report and the Toolbox "
            "rejoin, so 'settled' here means what Verified means there. Leave "
            "both unticked to retire only what you name below.")
        self.export_csv = PathField(
            c1.body, "Export CSV", kind="file",
            title="Select the combined classifications export",
            filetypes=(("CSV", "*.csv"), ("All files", "*.*")),
            on_change=self._csv_changed)
        self.export_csv.grid(row=0, column=0, sticky="ew")
        self.output = PathField(c1.body, "Log folder", kind="folder",
                                title="Where should the retire log go?")
        self.output.grid(row=1, column=0, sticky="ew", pady=(8, 0))
        self.transect = Field(c1.body, "Transect IDs", width=360,
                              hint_text="every transect in the export",
                              caption_width=150)
        self.transect.grid(row=2, column=0, sticky="ew", pady=(8, 0))

        self.settled_var = ctk.BooleanVar(value=True)
        self.settled_box = checkbox(
            c1.body, "Settled, but Zooniverse is still showing them",
            variable=self.settled_var)
        self.settled_box.grid(row=3, column=0, sticky="w", pady=(10, 0))
        hint(c1.body, "Reached the confirmation threshold — the crowd or an "
                      "expert has decided — and Zooniverse has not retired "
                      "them yet, so volunteers are still voting on an answer "
                      "that is not in doubt. Nothing is lost by retiring "
                      "these; the votes already cast stay where they are."
             ).grid(row=4, column=0, sticky="ew", padx=(26, 0), pady=(2, 0))

        self.dead_var = ctk.BooleanVar(value=False)
        self.dead_box = checkbox(
            c1.body, "Dead ends — no verdict is coming",
            variable=self.dead_var)
        self.dead_box.grid(row=5, column=0, sticky="w", pady=(10, 0))
        hint(c1.body, "Volunteers voted 'not sure', or the subject was "
                      "retired from a stage without reaching the threshold. "
                      "The decision has moved to Toolbox either way. Most of "
                      "these are already retired on Zooniverse, so this "
                      "usually finds only the handful that are not."
             ).grid(row=6, column=0, sticky="ew", padx=(26, 0), pady=(2, 0))

        c2 = self.card(
            "Named by hand",
            "For a transect finished in Toolbox, or a cleanup the export "
            "cannot work out. Both need the workflow ID: retirement belongs "
            "to a workflow, not to a subject, and retiring in the wrong one "
            "does nothing at all.")
        self.workflow = Field(c2.body, "Workflow ID", width=140,
                              hint_text="required for the two below",
                              caption_width=150,
                              validate=_check_digits("that workflow"))
        self.workflow.grid(row=0, column=0, sticky="ew")
        self.subject_set = Field(c2.body, "Subject set ID", width=140,
                                 hint_text="none", caption_width=150,
                                 validate=_check_digits("everything in it"))
        self.subject_set.grid(row=1, column=0, sticky="ew", pady=(8, 0))
        label(c2.body, "Subject IDs").grid(row=2, column=0, sticky="w",
                                           pady=(10, 2))
        self.subject_ids = ctk.CTkTextbox(
            c2.body, height=90, font=T.FONT_MONO, fg_color=T.FIELD_BG,
            text_color=T.TEXT, border_width=1, border_color=T.BORDER,
            corner_radius=6, wrap="word")
        self.subject_ids.grid(row=3, column=0, sticky="ew")
        hint(c2.body, "Commas, spaces or one per line."
             ).grid(row=4, column=0, sticky="ew", pady=(4, 0))

        c3 = self.card(
            "What happens",
            "A check lists what would go and retires nothing. The real run "
            "asks once, with the count in the question.")
        self.why(c3,
                 "A check of the two export rules does not even sign in; "
                 "naming a subject set does, because only Zooniverse knows "
                 "what is in one.\n\n"
                 f"The real run posts in batches of {retire.BATCH}, writing "
                 f"every subject to {retire.RETIRE_LOG_NAME} in the log "
                 "folder as it goes. A subject already in that log is "
                 "skipped, so running this twice costs nothing and a run "
                 "that stopped half way can simply be run again.\n\n"
                 "None of it is permanent: unretire_subjects on the same "
                 "workflow puts a subject back, and classifications already "
                 "made are untouched either way.",
                 "What it sends, and how to undo it")

    def _csv_changed(self, path: str) -> None:
        if not path:
            self.export_csv.note("")
            return
        p = Path(path)
        if not p.is_file():
            self.export_csv.note("no file at that path", ok=False)
            return
        self.export_csv.note(f"{p.stat().st_size / 1e6:.1f} MB", ok=True)
        if not self.output.get():
            self.output.set(p.parent.parent / "reports"
                            if p.parent.name == "exports" else p.parent / "reports")

    def load(self) -> None:
        r = self.cfg.retire
        self.export_csv.set(r.export_csv or self.cfg.report.export_csv
                            or self.cfg.rejoin.classifications_csv)
        self.output.set(r.output_dir)
        self.transect.set(r.transect_id or self.cfg.transect_id)
        self.settled_var.set(bool(r.settled))
        self.dead_var.set(bool(r.dead_ends))
        self.workflow.set(r.workflow_id)
        self.subject_set.set(r.subject_set_id)
        set_text(self.subject_ids, r.subject_ids)
        self.subject_ids.configure(state="normal")
        if not self.output.get() and self.export_csv.get():
            self._csv_changed(self.export_csv.get())

    def collect(self) -> None:
        r = self.cfg.retire
        r.export_csv = self.export_csv.get()
        r.output_dir = self.output.get()
        r.transect_id = self.transect.get()
        r.settled = bool(self.settled_var.get())
        r.dead_ends = bool(self.dead_var.get())
        r.workflow_id = self.workflow.get()
        r.subject_set_id = self.subject_set.get()
        r.subject_ids = self.subject_ids.get("1.0", "end").strip()

    def validate(self) -> str | None:
        r = self.cfg.retire
        by_hand = bool(r.subject_set_id.strip() or r.subject_ids.strip())
        if not (r.settled or r.dead_ends or by_hand):
            return ("Nothing is selected. Tick one of the two rules, or name "
                    "a subject set or some subject IDs below.")
        if (r.settled or r.dead_ends):
            if not r.export_csv:
                return ("Choose the classifications export — the settled and "
                        "dead-end rules are worked out from it.")
            if not Path(r.export_csv).is_file():
                return f"There is no file at {r.export_csv}."
            if not report.available():
                return (f"The analysis tool is missing: "
                        f"{report.analyser_path()}. Those two rules borrow "
                        "its vote thresholds, so retiring and the report "
                        "always agree on what 'settled' means.")
        if by_hand and not r.workflow_id.strip():
            return ("Give the workflow ID. Retirement belongs to a workflow, "
                    "not to a subject — without it there is nothing to post "
                    "to.")
        if not self.output.get():
            return "Choose where the retire log should go."
        ok, why = zooniverse.client_available()
        if not ok:
            return why
        return None

    def confirm(self) -> str | None:
        """Ask with the real count, found the same way the run will find it.

        A number in the question is the difference between a decision and a
        reflex, and the only way to get the number is to go and look.
        """
        try:
            candidates = retire.collect(self.cfg)
        except Exception as exc:                  # noqa: BLE001
            return (f"Could not work out what to retire: {exc}\n\n"
                    "Try the check first.")
        if not candidates:
            return ("Nothing matched — everything settled is already retired "
                    "on Zooniverse.\n\nRun anyway?")
        result = retire.RetireResult(candidates=candidates)
        for candidate in candidates:
            result.by_rule[candidate.rule] = result.by_rule.get(
                candidate.rule, 0) + 1
        return result.question()


# --------------------------------------------------------------------------
#  Validators shared by several panels
# --------------------------------------------------------------------------


def _check_date(text: str) -> tuple[bool, str]:
    from datetime import date

    try:
        y, m, d = (int(p) for p in text.split("-"))
        date(y, m, d)
    except ValueError:
        return False, "use YYYY-MM-DD"
    return True, "ok"


def _check_int(ok_note: str):
    def check(text: str) -> tuple[bool, str]:
        stripped = text.strip().lstrip("-")
        if not stripped.isdigit():
            return False, "whole number"
        return True, ok_note
    return check


def _check_user_list(text: str) -> tuple[bool, str]:
    """A comma-separated list of volunteer names, or nothing.

    Nothing is the normal answer, so an empty box reads as the default rather
    than as a field somebody forgot to fill in.
    """
    names = [n.strip() for n in text.replace(";", ",").split(",") if n.strip()]
    if not names:
        return False, "nobody, normally"
    if len(names) > 1:
        return True, f"{len(names)} volunteers left out"
    return True, f"{names[0]} left out"


def _check_digits(ok_note: str):
    def check(text: str) -> tuple[bool, str]:
        if not text.strip().isdigit():
            return False, "digits only"
        return True, ok_note
    return check


def _check_float(text: str) -> tuple[bool, str]:
    try:
        value = float(text)
    except ValueError:
        return False, "a number of seconds"
    if value < 0:
        return False, "cannot be negative"
    return True, "between subject saves"


# --------------------------------------------------------------------------
#  Tool - Percent cover
# --------------------------------------------------------------------------


class PercentCoverPanel(StagePanel):
    key = "cover"
    subtitle = ("One row per image: the share of its points on each label, "
                "with the depth and position of that second.")
    run_text = "Build percent cover"
    check_text = "Check only — do not write the table"

    def build(self) -> None:
        c1 = self.card(
            "Finalized Toolbox annotations",
            "One row per point — the export taken from Toolbox once the "
            "Toolbox import has been reviewed and the leftover points settled. "
            "Several files can be concatenated before grouping, so a "
            "whole site or field season can become one table.")
        self.annotations = FileListField(
            c1.body, "Annotation CSVs", title="Select Toolbox annotation CSVs",
            on_change=self._inputs_changed)
        self.annotations.grid(row=0, column=0, sticky="ew")

        c2 = self.card(
            "ROV telemetry",
            "The per-transect CSVs from ROV Flight Operations, one row per "
            "second. Matched to "
            "each image by the YYYY_MM_DD_HH-MM-SS timestamp in its name, so "
            "give every transect the annotations cover.")
        self.telemetry = FileListField(
            c2.body, "Telemetry CSVs", title="Select transect telemetry CSVs",
            on_change=self._inputs_changed)
        self.telemetry.grid(row=0, column=0, sticky="ew")
        self.site_name = Field(c2.body, "Site name", width=240,
                               caption_width=150,
                               hint_text="Centennial Park")
        self.site_name.grid(row=1, column=0, sticky="ew", pady=(10, 0))
        self.transect_prefix = Field(c2.body, "Transect ID prefix", width=160,
                                     caption_width=150, hint_text="CNL_S24",
                                     validate=self._check_prefix)
        self.transect_prefix.grid(row=2, column=0, sticky="ew", pady=(8, 0))
        hint(c2.body, "Every row gets Site_name, "
                      "Transect_number and Transect_ID. The number is read "
                      "off each telemetry file's name; these two fill in the "
                      "rest. Telemetry that already carries a column keeps "
                      "its own values."
             ).grid(row=3, column=0, sticky="ew", pady=(6, 0))

        c25 = self.card(
            "Which categories",
            "The Toolbox labelset, so every category gets a column whether "
            "or not this transect recorded any of it")
        self.labelset = PathField(
            c25.body, "Labelset JSON", kind="file",
            title="Select the Toolbox labelset",
            filetypes=(("JSON", "*.json"),), caption_width=150,
            on_change=self._labelset_changed)
        self.labelset.grid(row=0, column=0, sticky="ew")
        hint(c25.body, "Leave it empty and the columns are whatever labels "
                       "these annotations happen to use. Using a labelset is safer, because it is the same one the rules map to."
             ).grid(row=1, column=0, sticky="ew", pady=(6, 0))

        c3 = self.card(
            "Still to clean",
            "A point left on 'Review' is unfinished work — the rules could "
            "not settle it and nobody has since. Counted as it stands, it "
            "sits in the denominator and makes every real class on that "
            "image read lower.")
        self.review_box = textbox(c3.body, height=140)
        self.review_box.grid(row=0, column=0, sticky="ew")
        self.exclude_review = ctk.BooleanVar(value=False)
        checkbox(c3.body, "Leave out 'Review' — share those images' "
                          "remaining points over what is left",
                 variable=self.exclude_review).grid(
                     row=1, column=0, sticky="w", pady=(10, 0))
        hint(c3.body, "The other way out is to label them in Toolbox and "
                      "export again, which is why a run writes "
                      f"{percent_cover.REVIEW_NAME} listing every one with "
                      "its image, row and column."
             ).grid(row=2, column=0, sticky="ew", pady=(6, 0))

        c4 = self.card(
            "Where it goes",
            "The name is taken from the annotation files chosen above.")
        self.output = PathField(
            c4.body, "Output folder", kind="folder",
            title="Where should the percent-cover table go?",
            on_change=lambda *_a: self._inputs_changed())
        self.output.grid(row=0, column=0, sticky="ew")
        self.file_name = Field(c4.body, "File name", width=340,
                          hint_text="…_percent_cover_telemetry.csv",
                          on_change=self._name_edited)
        self.file_name.grid(row=1, column=0, sticky="ew", pady=(8, 0))
        self.name_note = hint(c4.body, "")
        self.name_note.grid(row=2, column=0, sticky="ew", pady=(6, 0))
        #: The last name we put there ourselves. Anything else is the user's,
        #: and choosing another file must not quietly overwrite it.
        self._suggested = ""

        c5 = self.card("Result")
        self.result = textbox(c5.body, height=170)
        self.result.grid(row=0, column=0, sticky="ew")

    def _inputs_changed(self) -> None:
        if hasattr(self, "name_note"):
            self._update_name()

    def _check_prefix(self, text: str) -> tuple[bool, str]:
        """Show the id this would build, from the first telemetry file."""
        files = self.telemetry.get()
        number, stem = (percent_cover.transect_of(files[0]) if files
                        else ("", ""))
        prefix = text.strip().rstrip("_")
        if not prefix:
            return False, (f"without one the id is the file name ({stem})"
                           if stem else "without one the id is the file name")
        if not number:
            return True, "no T-number in that file name; the id is its stem"
        return True, f"{prefix}_T{number}"

    def _labelset_changed(self, path: str) -> None:
        if not path:
            self.labelset.note("columns will be whatever these annotations "
                               "use")
            return
        try:
            ls = labelset.Labelset.load(path)
        except (OSError, ValueError) as exc:
            self.labelset.note(str(exc)[:70], ok=False)
            return
        self.labelset.note(f"{len(ls)} categories, each one a column",
                           ok=True)

    def _name_edited(self) -> None:
        """Typed over our suggestion, so stop suggesting."""
        if hasattr(self, "name_note"):
            self._update_name(keep=True)

    def _update_name(self, keep: bool = False) -> None:
        suggested, source = percent_cover.suggest_name(
            self.annotations.get(), self.telemetry.get(), self.cfg.transect_id)
        current = self.file_name.get()
        # Refill only while the box still holds what we last put in it. Once
        # it holds something else, it is the user's answer to the question.
        if not keep and current in ("", self._suggested):
            self.file_name.set(suggested)
            self._suggested = suggested
            current = suggested
        where = self.output.get() or "the annotations' folder"
        if current == suggested:
            why = f" Named after {source}."
        else:
            why = f" Yours; the name from {source} would be {suggested}."
        self.name_note.configure(text=f"Writes {current} into {where}.{why}")

    def output_name(self) -> str:
        name = self.file_name.get() or percent_cover.suggest_name(
            self.annotations.get(), self.telemetry.get(),
            self.cfg.transect_id)[0]
        return name if name.lower().endswith(".csv") else name + ".csv"

    def load(self) -> None:
        c = self.cfg.cover
        self.annotations.set(c.annotation_csvs)
        # The telemetry the transect step already found is almost always right.
        self.telemetry.set(c.telemetry_csvs or
                           ([self.cfg.telemetry_csv] if self.cfg.telemetry_csv
                            else []))
        # The annotations' own folder before the transect step's output: that
        # one belongs to whichever transect was patched last, which is the
        # very transect this stage is most likely not about.
        self.output.set(c.output_dir or
                        (str(Path(c.annotation_csvs[0]).parent)
                         if c.annotation_csvs else self.cfg.output_dir))
        self.labelset.set(c.labelset or self.cfg.classify.labelset
                          or str(labelset.find_default() or ""))
        self.site_name.set(c.site_name or self.cfg.site_name)
        self.transect_prefix.set(c.transect_prefix
                                 or self.cfg.transect_id_prefix)
        self.file_name.set(c.output_name)
        # What we would have suggested for these same inputs. A saved name
        # that matches is ours and may be refreshed; anything else was typed
        # by somebody, and survives choosing a different file.
        self._suggested = percent_cover.suggest_name(
            c.annotation_csvs, c.telemetry_csvs, self.cfg.transect_id)[0]
        self.exclude_review.set(percent_cover.REVIEW_LABEL in c.exclude_labels)
        self._update_name()
        if not self.review_box.get("1.0", "end").strip():
            set_text(self.review_box,
                     "Run a check to see whether any points are still "
                     "waiting on a decision.")
        if not self.result.get("1.0", "end").strip():
            set_text(self.result,
                     "Not run yet.\n\n"
                     "Run this once Toolbox review is finished. A check "
                     "reports the image and\npoint counts, how many images "
                     "found a telemetry row, and how many points\nare still "
                     "undecided — without writing anything.")

    def refresh(self) -> None:
        self._update_name()

    def collect(self) -> None:
        c = self.cfg.cover
        c.annotation_csvs = self.annotations.get()
        c.telemetry_csvs = self.telemetry.get()
        c.labelset = self.labelset.get()
        c.site_name = self.site_name.get()
        c.transect_prefix = self.transect_prefix.get()
        c.output_dir = self.output.get()
        c.output_name = self.output_name()
        c.exclude_labels = ([percent_cover.REVIEW_LABEL]
                            if self.exclude_review.get() else [])

    def validate(self) -> str | None:
        if not percent_cover.available():
            return (f"The percent-cover tool is missing: {percent_cover.TOOL}. "
                    "It ships alongside this app in the scripts folder.")
        if not self.annotations.get():
            return "Choose at least one finalized Toolbox annotation CSV."
        if not self.telemetry.get():
            return "Choose at least one telemetry CSV."
        for path in self.annotations.get() + self.telemetry.get():
            if not Path(path).is_file():
                return f"There is no file at {path}."
        chosen = self.labelset.get()
        if chosen and not Path(chosen).is_file():
            return f"There is no labelset at {chosen}."
        if not self.output.get():
            return "Choose where the percent-cover table should go."
        name = self.file_name.get()
        if name and (Path(name).name != name):
            return ("The file name cannot contain a folder — put the folder "
                    "in the box above.")
        return None

    def confirm(self) -> str | None:
        target = Path(self.output.get()) / self.output_name()
        if target.is_file():
            return f"{target.name} already exists. Overwrite it?"
        return None

    def on_result(self, result) -> None:
        set_text(self.result, result.summary())
        self._show_review(result)

    def _show_review(self, result) -> None:
        """Which images are still waiting, and what the two ways out are."""
        images = result.advance.get("review_images") or {}
        points = result.advance.get("review_points") or 0
        if not points:
            set_text(self.review_box,
                     "Nothing is waiting — no point carries "
                     f"'{percent_cover.REVIEW_LABEL}'.")
            return
        excluded = percent_cover.REVIEW_LABEL in self.cfg.cover.exclude_labels
        lines = [f"{points:,} point(s) on {len(images):,} image(s) still "
                 f"marked '{percent_cover.REVIEW_LABEL}':", ""]
        for name, count in list(images.items())[:14]:
            lines.append(f"  {name:<30} {count:>3} point(s)")
        if len(images) > 14:
            lines.append(f"  … and {len(images) - 14:,} more image(s)")
        lines += ["", ("Left out of the cover, as ticked below."
                       if excluded else
                       "Counted as cover. Label them in Toolbox and export "
                       "again, or tick the box below.")]
        set_text(self.review_box, "\n".join(lines))


#: In rail order: the seven stages, then the tools under them.
PANELS = (StartPanel, TransectPanel, PatchPanel, MetadataPanel,
          UploadPanel, ExportPanel, RejoinPanel,
          RescorePanel, ReportPanel, VolunteerPanel, TrainingPanel,
          RetirePanel, PercentCoverPanel)
