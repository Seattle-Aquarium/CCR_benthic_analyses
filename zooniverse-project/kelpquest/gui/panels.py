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
    zooniverse,
)
from ..config import DEFAULT_SCALE, default_output_dir
from . import theme as T
from .widgets import (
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
    title = ""
    subtitle = ""
    run_text = "Run"
    check_text = "Check only — write nothing"
    #: Some stages only ever read. Their check box is meaningless and is hidden.
    can_check = True

    def __init__(self, master, app):
        super().__init__(master, fg_color=T.BG)
        self.grid_columnconfigure(0, weight=1)
        self.app = app
        self.cfg = app.cfg
        self._row = 0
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

    def stack(self, card: Card, *widgets) -> None:
        for i, w in enumerate(widgets):
            w.grid(row=i, column=0, sticky="ew", pady=3)


# --------------------------------------------------------------------------
#  1 - Transect
# --------------------------------------------------------------------------


class TransectPanel(StagePanel):
    key = "transect"
    title = "1.  Transect folder"
    subtitle = ("Point at the folder of edited stills for one transect, and "
                "confirm what was found.")
    run_text = "Scan folder"
    can_check = False

    def build(self) -> None:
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

        c2 = self.card("Telemetry", "The transect CSV from ROV Flight "
                       "Operations. It "
                                    "carries the transect ID, site, date and a "
                                    "row per second, so each still gets its "
                                    "depth and position.")
        self.telemetry = PathField(
            c2.body, "Transect CSV", kind="file",
            title="Select the transect telemetry CSV",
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
                          "logs/transects/transects.")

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
    title = "2.  Cut patches"
    subtitle = ("Scatter random points over every still and cut the crop a "
                "volunteer will see. Every number here shows its consequence, "
                "because none of them mean much on their own.")
    run_text = "Cut patches"

    def build(self) -> None:
        c1 = self.card("Sampling",
                       "Random points, the way CoralNet-Toolbox scatters them. "
                       "The same seed on the same transect gives the same "
                       "points, so a re-run does not renumber everything.")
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

        c3 = self.card("Classification",
                       "Cutting a patch and classifying it both need the same "
                       "still decoded, and the finished JPEG carries the "
                       "label, so doing both here encodes each patch once "
                       "instead of twice.")
        self.fuse = ctk.BooleanVar(value=True)
        checkbox(c3.body, "Classify in the same pass", variable=self.fuse,
                 command=self._update).grid(row=0, column=0, sticky="w")
        self.fuse_note = hint(c3.body, "")
        self.fuse_note.grid(row=1, column=0, sticky="ew", pady=(6, 0))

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
                text="Patches go out unlabelled; run stage 3 to score them.")
        elif weights:
            self.fuse_note.configure(text=f"Using {Path(weights).name}.")
        else:
            self.fuse_note.configure(
                text="No weights chosen yet — set them on stage 3, or the "
                     "patches go out unlabelled.")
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
        self._update()

    def refresh(self) -> None:
        """Re-validate against the transect the scan just found.

        The point count's note is "2,900 patches over 58 stills" only once
        there is a transect to count; built before the scan it can only say
        "points per still", and nothing would ever correct it.
        """
        self.points.refresh(notify=False)
        self.margin.refresh(notify=False)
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

    def validate(self) -> str | None:
        t = self.app.transect
        if t is None or not t.images:
            return "Scan the transect folder first — stage 1."
        if self.margin.int_value(0) < self.patch_size.int_value(224) // 2:
            return ("The edge margin is smaller than half the patch, so some "
                    "patches would run off the edge of the frame.")
        return None

    def confirm(self) -> str | None:
        t = self.app.transect
        count = len(t.images) * self.points.int_value(50) if t else 0
        return (f"Cut {count:,} patch images into "
                f"{self.cfg.output_dir}?\n\nExisting patches with the same "
                "names are overwritten.")


# --------------------------------------------------------------------------
#  3 - Classify
# --------------------------------------------------------------------------


class ClassifyPanel(StagePanel):
    key = "classify"
    title = "3.  Classify patches"
    subtitle = ("Run our own model over the patches. The prediction fills the "
                "label columns in both sheets and is burned onto the patch as "
                "the claim a volunteer is asked to agree or disagree with, so "
                "the weights chosen here decide what the subject set asks.")
    run_text = "Run classification"

    def build(self) -> None:
        c1 = self.card("Model", "A YOLO classification checkpoint — best.pt "
                                "from a run in classification_model.")
        self.weights = PathField(
            c1.body, "Weights", kind="file", title="Select the model weights",
            filetypes=(("PyTorch weights", "*.pt"), ("All files", "*.*")),
            on_change=self._weights_changed)
        self.weights.grid(row=0, column=0, sticky="ew")
        self.labelset = PathField(
            c1.body, "Labelset", kind="file",
            title="Select the Toolbox labelset",
            filetypes=(("Labelset JSON", "*.json"), ("All files", "*.*")),
            on_change=self._labelset_changed)
        self.labelset.grid(row=1, column=0, sticky="ew", pady=(8, 0))

        c2 = self.card("How it runs",
                       "Patches are cut from the source still at full "
                       "resolution, not from the saved JPEG, so the model sees "
                       "what it was trained on.")
        self.device = Field(c2.body, "Device", width=80, hint_text="cpu",
                            caption_width=150, validate=self._check_device)
        self.imgsz = Field(c2.body, "Image size", width=80, caption_width=150,
                           validate=_check_int("match the training size"))
        self.batch = Field(c2.body, "Batch", width=80, caption_width=150,
                           validate=_check_int("patches scored at a time"))
        self.stack(c2, self.device, self.imgsz, self.batch)
        self.burn = ctk.BooleanVar(value=True)
        checkbox(c2.body, "Write the predicted label onto each patch image",
                 variable=self.burn).grid(row=3, column=0, sticky="w",
                                          pady=(10, 0))

    def _check_device(self, text: str) -> tuple[bool, str]:
        if text.strip().lower() == "cpu":
            return True, "slower, but works everywhere"
        return True, "a CUDA device index — falls back to CPU if absent"

    def _weights_changed(self, path: str) -> None:
        if not classify.available():
            self.weights.note("ultralytics is not installed in this "
                              "environment", ok=False)
            return
        if not path:
            self.weights.note("without weights the patches go out unlabelled",
                              ok=False)
            return
        p = Path(path)
        if not p.is_file():
            self.weights.note("no file at that path", ok=False)
            return
        self.weights.note(f"{p.name} · {p.stat().st_size / 1e6:.0f} MB", ok=True)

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

    def load(self) -> None:
        c = self.cfg.classify
        self.weights.set(c.weights)
        found = labelset.find_default()
        self.labelset.set(c.labelset or (str(found) if found else ""))
        self.device.set(c.device)
        self.imgsz.set(c.imgsz)
        self.batch.set(c.batch)
        self.burn.set(c.burn_label)

    def refresh(self) -> None:
        self._weights_changed(self.weights.get())
        self._labelset_changed(self.labelset.get())

    def collect(self) -> None:
        c = self.cfg.classify
        c.weights = self.weights.get()
        c.labelset = self.labelset.get()
        c.device = self.device.get() or "cpu"
        c.imgsz = self.imgsz.int_value(c.imgsz)
        c.batch = self.batch.int_value(c.batch)
        c.burn_label = bool(self.burn.get())

    def validate(self) -> str | None:
        if not classify.available():
            return ("ultralytics is not installed in this environment, so "
                    "nothing can be classified. Install it with:\n\n"
                    "pip install -r requirements-app.txt")
        if not self.weights.get():
            return "Choose the model weights — the Weights box on this page."
        if not Path(self.weights.get()).is_file():
            return f"There is no file at {self.weights.get()}."
        return None

    def confirm(self) -> str | None:
        extra = ("\n\nEach patch image will be redrawn with its new label."
                 if self.burn.get() else "")
        return f"Classify every patch in the manifest?{extra}"


# --------------------------------------------------------------------------
#  4 - Metadata
# --------------------------------------------------------------------------


class MetadataPanel(StagePanel):
    key = "metadata"
    title = "4.  Write metadata"
    subtitle = ("Both sheets come from patches.csv, so this can be re-run on "
                "its own after correcting the site or the date without "
                "touching a single image.")
    run_text = "Write metadata sheets"

    def build(self) -> None:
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
            return "Scan a transect folder first — stage 1."
        if not (out / metadata.MANIFEST_NAME).is_file():
            return (f"There is no {metadata.MANIFEST_NAME} in {out}. Cut the "
                    "patches first — stage 2.")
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
        self.note.configure(
            text=("The password is kept in the Windows Credential Manager, "
                  "which encrypts it for your account on this machine — not "
                  "in this project's folder, which OneDrive syncs. "
                  + ("A password is saved for this username."
                     if saved else "No password saved yet for this username."))
        )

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
    title = "5.  Upload to Zooniverse"
    subtitle = ("The one step that leaves this machine. A check lists what "
                "would go up without contacting Zooniverse.")
    run_text = "Upload to Zooniverse"
    check_text = "Check only — do not upload"

    def build(self) -> None:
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
                 f"stage 1.")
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
                                       "first, stage 4.")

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
                    "metadata sheets first — stage 4.")
        if not self.cfg.transect_id:
            return ("Set the transect ID prefix on stage 1. Every subject is "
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
    title = "6.  Export classifications"
    subtitle = ("Once volunteers have worked on the subjects, ask Zooniverse "
                "for the classifications. Give every subject set the points "
                "have passed through — a subject moves as it retires, and its "
                "classifications stay with whichever set it was in at the "
                "time.")
    run_text = "Export classifications"
    check_text = "Check only — do not generate exports"

    def build(self) -> None:
        c0 = self.card("Zooniverse account",
                       "The same sign-in as stage 5 — signing in on either "
                       "page signs in for both.")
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
                       "One CSV per subject set, plus a combined one with "
                       "duplicate classifications dropped. The combined file "
                       "is what stage 8 reads.")
        self.output = PathField(
            c2.body, "Export folder", kind="folder",
            title="Where should the exports go?")
        self.output.grid(row=0, column=0, sticky="ew")
        self.combined = Field(c2.body, "Combined CSV", width=260,
                              hint_text="all_classifications.csv",
                              caption_width=150,
                              validate=lambda s: (True, "stage 8 reads this"))
        self.combined.grid(row=1, column=0, sticky="ew", pady=(8, 0))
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
        # stage 8 reads.
        suggested = self._suggest_combined()
        if self.combined.get() and self.combined.get() != suggested:
            self.combined.note(f"stage 1 says {suggested}", ok=False)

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
#  7 - Retire
# --------------------------------------------------------------------------


class RetirePanel(StagePanel):
    key = "retire"
    title = "7.  Retire in Zooniverse"
    subtitle = ("When a transect's remaining work is going to be finished in "
                "Toolbox, stop Zooniverse serving its subjects. Volunteers "
                "then spend their time on subjects nobody has settled.")
    run_text = "Retire these subjects"
    check_text = "Check only — change nothing on Zooniverse"

    def build(self) -> None:
        c0 = self.card("Zooniverse account",
                       "The same sign-in as stages 5 and 6.")
        self.account = AccountCard(self, c0)

        c1 = self.card(
            "Which subjects",
            "The transect's upload_log.csv, written into the patches folder "
            "by stage 5 — one row per subject, with the id Zooniverse gave "
            "it. Not the classifications export: that only knows the "
            "subjects volunteers reached, and the untouched ones are exactly "
            "the ones still waiting to be served.")
        self.upload_log = PathField(
            c1.body, "Upload log", kind="file",
            title="Select the transect's upload_log.csv",
            filetypes=(("CSV", "*.csv"),), caption_width=150,
            on_change=lambda *_a: self._log_changed())
        self.upload_log.grid(row=0, column=0, sticky="ew")
        self.transect = Field(c1.body, "Transect ID", width=220,
                              caption_width=150, hint_text="FPR_S25_T1",
                              on_change=self._count_subjects)
        self.transect.grid(row=1, column=0, sticky="ew", pady=(8, 0))
        self.log_box = textbox(c1.body, height=104)
        self.log_box.grid(row=2, column=0, sticky="ew", pady=(8, 0))
        hint(c1.body, "Leave the transect blank to act on every transect in "
                      "the log. One log usually holds one transect, but a "
                      "folder re-used for two would hold both."
             ).grid(row=3, column=0, sticky="ew", pady=(6, 0))

        c2 = self.card(
            "Which workflows",
            "Retirement is recorded per workflow, not per subject. A subject "
            "moves between subject sets as it retires — yes/no, then "
            "multiple choice, then an expert set — and those sets hang off "
            "different workflows, so one left out here carries on serving "
            "the subject. Ask for all of them: the run works out which ones "
            "actually hold this transect and leaves the rest alone.")
        self.workflows = Field(c2.body, "Workflow IDs", width=300,
                               caption_width=150, hint_text="28901, 29104",
                               validate=self._check_workflows)
        self.workflows.grid(row=0, column=0, sticky="ew")
        row = ctk.CTkFrame(c2.body, fg_color="transparent")
        row.grid(row=1, column=0, sticky="w", pady=(8, 0))
        button(row, "List the project's workflows", self._list_workflows,
               "ghost", width=210).grid(row=0, column=0)
        button(row, "Use all of them", self._use_all, "ghost",
               width=130).grid(row=0, column=1, padx=(8, 0))
        self.workflow_box = textbox(c2.body, height=104)
        self.workflow_box.grid(row=2, column=0, sticky="ew", pady=(8, 0))
        hint(c2.body, "A check asks each workflow what it holds and what it "
                      "has already retired — around half a minute per "
                      "workflow for a transect — and reports both, so a "
                      "workflow belonging to another season shows nothing to "
                      "do rather than a number."
             ).grid(row=3, column=0, sticky="ew", pady=(6, 0))

        c3 = self.card(
            "What this does, and how to undo it",
            "It retires; it does not delete. The classifications already "
            "collected stay, the subjects stay, and they stay in every "
            "subject set they belong to — Zooniverse simply stops handing "
            "them to volunteers. Exports keep working afterwards.")
        self.unretire = ctk.BooleanVar(value=False)
        checkbox(c3.body, "Put them back instead — serve these subjects "
                          "again", variable=self.unretire,
                 command=self._mode_changed).grid(row=0, column=0, sticky="w")
        self.include_future = ctk.BooleanVar(value=False)
        checkbox(c3.body, "Also send to workflows that do not hold these "
                          "subjects yet", variable=self.include_future,
                 command=self._update_mode_note).grid(
                     row=1, column=0, sticky="w", pady=(8, 0))
        self.mode_note = hint(c3.body, "")
        self.mode_note.grid(row=2, column=0, sticky="ew", pady=(8, 0))

        c4 = self.card("Result")
        self.result = textbox(c4.body, height=190)
        self.result.grid(row=0, column=0, sticky="ew")

    # ---- which subjects ------------------------------------------------

    def _log_changed(self) -> None:
        if hasattr(self, "log_box"):
            self._show_log()

    def _show_log(self) -> None:
        """What the log holds, so the transect is picked rather than typed."""
        path = self.upload_log.get()
        if not path:
            set_text(self.log_box, "Choose the transect's upload_log.csv.")
            return
        try:
            counts = retire.transects_in(path)
        except (OSError, ValueError, FileNotFoundError) as exc:
            set_text(self.log_box, str(exc))
            return
        if not counts:
            set_text(self.log_box, "That log has no rows — nothing was "
                                   "uploaded from this folder.")
            return
        lines = [f"{Path(path).name} holds {sum(counts.values()):,} "
                 f"subject(s):", ""]
        for key, count in sorted(counts.items()):
            lines.append(f"  {key:<20} {count:>7,} subject(s)")
        if len(counts) == 1 and not self.transect.get():
            only = next(iter(counts))
            if only != "(none)":
                self.transect.set(only)
        set_text(self.log_box, "\n".join(lines))
        self._count_subjects()

    def _count_subjects(self) -> None:
        """Say how many subjects the current choice comes to."""
        if not hasattr(self, "transect"):
            return
        path = self.upload_log.get()
        if not path or not Path(path).is_file():
            return
        try:
            ids, _ = retire.subjects_in(path, self.transect.get())
        except (OSError, ValueError) as exc:
            self.transect.note(str(exc)[:60], ok=False)
            return
        if not ids:
            self.transect.note("no subjects with that transect id", ok=False)
        else:
            self.transect.note(f"{len(ids):,} subject(s)", ok=True)

    # ---- which workflows -----------------------------------------------

    def _check_workflows(self, text: str) -> tuple[bool, str]:
        ids = retire.parse_ids(text)
        if not ids:
            return False, "digits, separated by commas"
        return True, f"{len(ids)} workflow(s)"

    def _project_workflows(self) -> list[tuple[str, str, bool]] | None:
        """Ask Zooniverse, or explain on screen why it could not."""
        usable, why = zooniverse.client_available()
        if not usable:
            self.app.warn(why)
            return None
        ready, message = zooniverse.credentials_status()
        if not ready:
            self.app.warn(message)
            return None
        set_text(self.workflow_box, "Asking Zooniverse…")
        self.update_idletasks()
        try:
            return retire.list_workflows()
        except Exception as exc:
            set_text(self.workflow_box, f"Could not list the workflows: {exc}")
            return None

    def _list_workflows(self) -> None:
        found = self._project_workflows()
        if found is None:
            return
        if not found:
            set_text(self.workflow_box, "The project has no workflows.")
            return
        lines = [f"{'ID':<9} {'active':<8} name"]
        for wid, name, active in found:
            lines.append(f"{wid:<9} {'yes' if active else 'no':<8} {name}")
        lines += ["", "Copy the IDs you want into the box above, or use "
                      "'Use all of them'."]
        set_text(self.workflow_box, "\n".join(lines))

    def _use_all(self) -> None:
        """Every workflow, which is the answer whenever a transect is done.

        A subject is only out of circulation when every workflow that could
        serve it has retired it.
        """
        found = self._project_workflows()
        if not found:
            return
        self.workflows.set(", ".join(wid for wid, _n, _a in found))
        inactive = [f"{n} ({w})" for w, n, a in found if not a]
        lines = [f"All {len(found)} workflow(s) filled in above."]
        if inactive:
            lines += ["", "Inactive, and harmless to include: "
                          + ", ".join(inactive)]
        set_text(self.workflow_box, "\n".join(lines))

    # ---- mode ------------------------------------------------------------

    def _mode_changed(self) -> None:
        # Shadows the class attribute, so the footer button says which of
        # the two opposite things this run will do.
        self.run_text = ("Put these subjects back" if self.unretire.get()
                         else "Retire these subjects")
        self._update_mode_note()
        self.app.refresh_footer()

    def _update_mode_note(self) -> None:
        if not hasattr(self, "mode_note"):
            return
        if self.include_future.get():
            self.mode_note.configure(
                text="Every subject goes to every workflow asked, even ones "
                     "holding none of them. Zooniverse accepts that and "
                     "writes a row, so a subject moved into one of those "
                     "later arrives already retired — but the run can no "
                     "longer tell you what it changed, because it changed "
                     "nothing it could see.")
        elif self.unretire.get():
            self.mode_note.configure(
                text="Un-retiring hands these subjects back to volunteers. "
                     "Only do that if the work is coming back to Zooniverse — "
                     f"{retire.RETIRE_LOG_NAME} next to the upload log says "
                     "what was taken out, and when.")
        else:
            self.mode_note.configure(
                text=f"Every change is appended to {retire.RETIRE_LOG_NAME} "
                     "next to the upload log: the workflow, the subject and "
                     "the time, so the undo has something to work from.")

    # ---- panel contract ---------------------------------------------------

    def load(self) -> None:
        r = self.cfg.retire
        # The patches folder stage 5 uploaded from is where it left the log.
        patches_dir = (self.cfg.output_dir
                       or (default_output_dir(self.cfg.transect_folder)
                           if self.cfg.transect_folder else ""))
        self.upload_log.set(r.upload_log or
                            (str(retire.default_log(patches_dir))
                             if patches_dir else ""))
        self.transect.set(r.transect_id or self.cfg.transect_id)
        self.workflows.set(r.workflow_ids)
        self.unretire.set(r.unretire)
        self.include_future.set(r.include_future)
        self.account.load()
        self._update_mode_note()
        self._show_log()
        if not self.workflow_box.get("1.0", "end").strip():
            set_text(self.workflow_box,
                     "Nothing listed yet. 'List the project's workflows' "
                     "fetches them from\nZooniverse; 'Use all of them' fills "
                     "the box in, which is the answer\nwhenever a transect is "
                     "finished with.")
        if not self.result.get("1.0", "end").strip():
            set_text(self.result,
                     "Not run yet.\n\n"
                     "A check reads how many of these subjects each workflow "
                     "has already\nretired, so the number it reports is what "
                     "would actually change.\nNothing is sent to Zooniverse "
                     "until the check box is cleared.")

    def collect(self) -> None:
        r = self.cfg.retire
        r.upload_log = self.upload_log.get()
        r.transect_id = self.transect.get()
        r.workflow_ids = self.workflows.get()
        r.unretire = bool(self.unretire.get())
        r.include_future = bool(self.include_future.get())
        self.account.collect()

    def validate(self) -> str | None:
        if not retire.available():
            return ("panoptes-client is not installed. Install it with: "
                    "pip install panoptes-client")
        path = self.upload_log.get()
        if not path:
            return ("Point at the transect's upload_log.csv — stage 5 writes "
                    "it into the patches folder.")
        if not Path(path).is_file():
            return f"There is no file at {path}."
        if not retire.parse_ids(self.workflows.get()):
            return ("Give at least one workflow ID. 'List the project's "
                    "workflows' fetches them.")
        try:
            ids, _ = retire.subjects_in(path, self.transect.get())
        except (OSError, ValueError) as exc:
            return str(exc)
        if not ids:
            held = ", ".join(sorted(retire.transects_in(path)))
            return (f"No subjects in {Path(path).name} for transect "
                    f"'{self.transect.get()}'. It holds: {held}.")
        usable, why = zooniverse.client_available()
        if not usable:
            return why
        ready, message = zooniverse.credentials_status()
        if not ready:
            return message
        return None

    def confirm(self) -> str | None:
        ids, _ = retire.subjects_in(self.upload_log.get(),
                                    self.transect.get())
        workflows = retire.parse_ids(self.workflows.get())
        where = self.transect.get() or "every transect in the log"
        if self.unretire.get():
            return (f"Hand {len(ids):,} subject(s) from {where} back to "
                    f"volunteers in {len(workflows)} workflow(s)?\n\n"
                    "They will be served again, and any work done on them "
                    "from now on will duplicate whatever was finished in "
                    "Toolbox.")
        scope = ("every one of those workflows, whether or not it holds "
                 "them" if self.include_future.get() else
                 "whichever of those workflows actually hold them")
        return (f"Stop Zooniverse serving {len(ids):,} subject(s) from "
                f"{where}?\n\nAsking {len(workflows)} workflow(s); the run "
                f"acts on {scope}.\n\nNothing is deleted: the "
                "classifications already collected, the subjects and their "
                "subject sets all stay, and this page can put them back.")

    def on_result(self, result) -> None:
        set_text(self.result, result.summary())


# --------------------------------------------------------------------------
#  8 - Rejoin
# --------------------------------------------------------------------------


class RejoinPanel(StagePanel):
    key = "rejoin"
    title = "8.  Rejoin to Toolbox"
    subtitle = ("Apply the Caesar label rules, "
                "write the Toolbox import, and report where every point "
                "stands: settled, still being classified, or waiting for a "
                "person in Toolbox.")
    run_text = "Rejoin to Toolbox"
    check_text = "Check only — write no sheets"

    def build(self) -> None:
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
                       "The Toolbox sheet stage 4 wrote for this transect, "
                       "and the combined export from stage 6.")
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
            return ("Choose the labelset JSON on stage 3. The rules map a "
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
    title = "9.  Build the report"
    subtitle = ("A multi-sheet Excel summary of an export: overview, how far "
                "along each transect is, per workflow, per subject, per "
                "volunteer, the answer breakdown, per source still, and "
                "classification times.")
    run_text = "Build the report"
    check_text = "Check only — do not write the workbook"

    def build(self) -> None:
        c1 = self.card("The export to summarise")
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

        c3 = self.card("Analysis tool")
        self.tool = label(c3.body, "", muted=True)
        self.tool.grid(row=0, column=0, sticky="ew")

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
        # Defaults to the transect stage 1 was pointed at, which is almost
        # always the one being reported on. Typed once, not twice.
        self.transect.set(r.transect_id or self.cfg.transect_id)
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
        return None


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


#: In rail order. The app builds one of each.
# --------------------------------------------------------------------------
#  10 - Percent cover
# --------------------------------------------------------------------------


class PercentCoverPanel(StagePanel):
    key = "cover"
    title = "10.  Percent cover"
    subtitle = ("What the whole pipeline was for: one row per image, the "
                "share of its points on each label, and the depth, position "
                "and area the ROV recorded for that second.")
    run_text = "Build percent cover"
    check_text = "Check only — do not write the table"

    def build(self) -> None:
        c1 = self.card(
            "Finalized Toolbox annotations",
            "One row per point — the export taken from Toolbox once stage "
            "7's import has been reviewed and the leftover points settled. "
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
        # The telemetry stage 1 already found is almost always the right one.
        self.telemetry.set(c.telemetry_csvs or
                           ([self.cfg.telemetry_csv] if self.cfg.telemetry_csv
                            else []))
        # The annotations' own folder before stage 1's output folder: that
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


PANELS = (TransectPanel, PatchPanel, ClassifyPanel, MetadataPanel,
          UploadPanel, ExportPanel, RetirePanel, RejoinPanel, ReportPanel,
          PercentCoverPanel)
