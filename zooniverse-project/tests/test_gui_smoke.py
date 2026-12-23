"""
That the window builds, and that its layout is the size it should be.

Checked by asking the widgets rather than by photographing the screen. It gives
a number and a cause instead of an impression, and a screen grab captures a
region: if the app is not frontmost at that instant it silently photographs
whatever is, which on a real desktop can be somebody's private browser tab.

Skipped where there is no display, so the suite still runs headless.
"""

from __future__ import annotations

import sys
import tkinter
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))

ctk = pytest.importorskip("customtkinter")

#: Panel keys, in rail order: Start here, the seven stages, then the tools.
#: Imported rather than restated so a new stage cannot be added without the
#: smoke test noticing.
from kelpquest.pipeline import ORDER as STAGES  # noqa: E402
from kelpquest.pipeline import TOOLS  # noqa: E402

#: Pages above the numbered list. Not a stage and not a tool: it runs nothing.
INTRO = ("start",)

#: Every page the window builds.
PAGES = (*INTRO, *STAGES, *TOOLS)


@pytest.fixture(scope="module")
def settings_path(tmp_path_factory) -> Path:
    return tmp_path_factory.mktemp("kelpquest") / "settings.json"


@pytest.fixture(scope="module")
def app(settings_path):
    """One window for the whole module, realised and ready to measure.

    Module-scoped on purpose. Creating and tearing down a Tk root per test
    intermittently fails with "tk wasn't installed properly" -- Tk does not
    much like being re-initialised inside one interpreter -- and a flaky skip
    in a smoke test is worse than no smoke test. Nothing here mutates state
    another test depends on.
    """
    import kelpquest.config as config

    with pytest.MonkeyPatch.context() as patch:
        patch.setattr(config, "CONFIG_PATH", settings_path)
        from kelpquest.gui.app import App

        try:
            window = App()
        except tkinter.TclError as exc:
            # Only a real display failure is a skip. Catching Exception here
            # once turned a genuine crash -- a panel reading a config field
            # that had been renamed -- into eleven "no display available"
            # skips, which is a worse outcome than a red test.
            pytest.skip(f"no display available: {exc}")
        for _ in range(8):
            window.update()
        yield window
        window.destroy()


def test_every_panel_builds(app):
    assert list(app.panels) == list(PAGES)


def test_panels_are_laid_out_not_collapsed(app):
    for key in PAGES:
        app.select(key)
        for _ in range(4):
            app.update()
        panel = app.panels[key]
        assert panel.winfo_width() > 200, f"{key} has no width"
        assert panel.winfo_height() > 150, f"{key} has no height"


def test_the_rail_fits_every_row(app):
    """A CTkFrame defaults to 200px in both directions and keeps it with
    propagation off, which once made every rail row 200px tall and pushed the
    last stage off the bottom of the window."""
    bottom = max(b.winfo_y() + b.winfo_height()
                 for b in app.rail._buttons.values())
    assert bottom <= app.rail.winfo_height()


def test_a_tool_is_reachable_but_carries_no_tick(app):
    """A tool answers a question and stops.

    The marks down the rail say how far this transect has come; a tool is not
    a step on that road, so giving it a tick -- or worse, a done tick after it
    runs -- would claim progress that did not happen.
    """
    for key in (*INTRO, *TOOLS):
        assert key in app.rail._buttons, f"{key} has no rail row"
        app.select(key)
        app.update()
        assert app.current == key
        text = app.rail._buttons[key].cget("text")
        for mark in app.rail.MARKS.values():
            assert mark not in text, f"{key} shows the '{mark}' stage mark"


def test_the_app_opens_on_an_explanation_not_on_a_control(app, settings_path):
    """A new window lands on Start here.

    Somebody opening KelpQuest for the first time used to meet a folder
    picker and a vocabulary nobody had defined for them. The first thing on
    screen should say what the app is for.
    """
    import tkinter as tk

    import kelpquest.config as config

    with pytest.MonkeyPatch.context() as patch:
        patch.setattr(config, "CONFIG_PATH", settings_path)
        from kelpquest.gui.app import App

        try:
            fresh = App()
        except tk.TclError as exc:
            pytest.skip(f"no display available: {exc}")
        try:
            for _ in range(6):
                fresh.update()
            assert fresh.current == "start"
            assert fresh.heading.cget("text") == "Start here"
        finally:
            fresh.destroy()


def test_a_page_with_nothing_to_run_shows_no_run_button(app):
    """Leaving it there, greyed or not, invites the click it cannot answer."""
    app.select("start")
    app.update()
    assert not app.run_btn.winfo_ismapped()
    assert not app.check_box.winfo_ismapped()
    app.select("patches")
    app.update()
    assert app.run_btn.winfo_ismapped()


def test_the_glossary_defines_the_words_the_other_pages_use(app):
    """Every page assumes these; this is the only place they are written."""
    from kelpquest.gui.panels import GLOSSARY

    defined = {term.lower() for term, _ in GLOSSARY}
    for word in ("patch", "subject", "subject set", "workflow", "transect",
                 "labelset", "toolbox"):
        assert word in defined, f"'{word}' is used but never defined"


def test_every_page_says_what_it_does_in_one_line(app):
    """The subtitles used to run to three sentences of reasoning, which put
    the explanation between the reader and the first control. The reasoning
    now folds away; the subtitle only has to say what the page does."""
    for key in PAGES:
        subtitle = app.panels[key].subtitle
        assert subtitle, f"{key} has no subtitle"
        assert len(subtitle) <= 110, (
            f"{key} subtitle is {len(subtitle)} chars: {subtitle}")


def test_a_fold_starts_shut(app):
    """The page has to make sense without opening one."""
    from kelpquest.gui.widgets import Disclosure

    found = 0
    for key in PAGES:
        for child in app.panels[key].winfo_children():
            if isinstance(child, Disclosure):
                found += 1
                assert not child.text.winfo_ismapped(), f"{key} opens unfolded"
    assert found, "no page folds its reasoning away"


def test_a_fold_opens_and_shuts(app):
    from kelpquest.gui.widgets import Disclosure

    app.select("transect")
    app.update()
    fold = next(c for c in app.panels["transect"].winfo_children()
                if isinstance(c, Disclosure))
    fold.toggle()
    app.update()
    assert fold.text.winfo_ismapped()
    fold.toggle()
    app.update()
    assert not fold.text.winfo_ismapped()


def test_one_page_cannot_be_numbered_differently_in_two_places(app):
    """The rail and the page heading used to format the number separately,
    and drifted apart the day the report stopped being a stage."""
    from kelpquest import pipeline

    for key in PAGES:
        assert app.panels[key].title == pipeline.heading(key)
        assert pipeline.heading(key) in app.rail._buttons[key].cget("text")


def test_a_page_refers_to_another_by_name_as_well_as_number(app):
    from kelpquest import pipeline

    assert pipeline.refer("patches") == "step 2 (Cut and classify)"
    assert pipeline.refer("report") == "'Build the report'"
    assert pipeline.refer("rescore") == "'Re-score the patches'"


def test_cutting_and_labelling_are_one_step(app):
    """They read the same 4,600 px photo, so splitting them read it twice.

    As two steps the seam also leaked: a tick on the cutting page silently
    completed the classify stage, leaving the rail showing a step that
    nothing had visibly done.
    """
    from kelpquest import pipeline

    assert "classify" not in pipeline.ORDER
    assert "classify" not in pipeline.TITLES
    assert "classify" not in app.panels
    # The work itself did not go anywhere -- it is reached as a tool now.
    assert "rescore" in pipeline.TOOLS
    assert pipeline.STAGES["rescore"] is pipeline.run_classify


def test_the_model_settings_are_shared_not_copied(app):
    """One set of weights. The cutting step and the re-score tool both hold
    the same card over the same config, so setting them once sets them for
    both -- and they cannot drift apart."""
    cutting = app.panels["patches"].model
    rescoring = app.panels["rescore"].model

    cutting.weights.set("C:/models/best.pt")
    cutting.collect()
    rescoring.load()
    app.update()
    assert rescoring.weights.get() == "C:/models/best.pt"

    rescoring.device.set("0")
    rescoring.collect()
    cutting.load()
    app.update()
    assert cutting.device.get() == "0"


def test_only_the_rescore_tool_offers_to_redraw_the_images(app):
    """On the cutting step the images are always written -- that step is what
    creates them -- so a tick asking whether to write them would be a lie.
    It only means something when re-scoring patches that already exist."""
    assert app.panels["patches"].model.burn_box is None
    assert app.panels["rescore"].model.burn_box is not None


def test_not_redrawing_says_the_images_will_disagree(app):
    """The sheets would carry the new label while the patch images still show
    the old one, and the image is what a volunteer is asked to agree with."""
    panel = app.panels["rescore"]
    panel.model.burn.set(False)
    question = panel.confirm()
    assert "NOT be redrawn" in question
    assert "old labels" in question
    panel.model.burn.set(True)
    assert "redrawn with its new label" in panel.confirm()


def test_cutting_unlabelled_is_allowed_but_says_so(app):
    """A legitimate state -- there may be no model yet -- so it is offered,
    but the confirmation does not pretend the patches will carry a label."""
    panel = app.panels["patches"]
    panel.fuse.set(False)
    app.update()
    assert "unlabelled" in panel.fuse_note.cget("text")
    panel.fuse.set(True)
    app.update()


def test_the_rail_shows_status_with_a_mark_not_only_colour(app):
    """Colour is never the only signal."""
    app.rail.set_status("transect", "done")
    app.update()
    assert app.rail.MARKS["done"] in app.rail._buttons["transect"].cget("text")


def test_the_run_button_says_what_it_will_do(app):
    app.select("patches")
    app.check_var.set(True)
    app._check_toggled()
    app.update()
    assert app.run_btn.cget("text") == "Check"
    app.check_var.set(False)
    app._check_toggled()
    app.update()
    assert app.run_btn.cget("text") == app.panels["patches"].run_text


def test_a_read_only_stage_hides_the_check_box(app):
    """Choosing the transect only ever reads; offering a check would
    imply Run writes."""
    app.select("transect")
    app.update()
    assert not app.check_box.winfo_ismapped()
    app.select("patches")
    app.update()
    assert app.check_box.winfo_ismapped()


def test_the_window_fits_the_screen(app):
    """The footer carries Stop and the progress bar; off-screen is unusable."""
    assert app.winfo_rooty() + app.winfo_height() <= app.winfo_screenheight() * 3
    scaling = ctk.ScalingTracker.get_window_scaling(app) or 1.0
    assert app.winfo_height() / scaling <= app.winfo_screenheight()


def test_both_themes_apply(app):
    for wanted in ("light", "dark"):
        app.theme_switch.select() if wanted == "dark" else app.theme_switch.deselect()
        app._toggle_theme()
        app.update()
        assert app.mode == wanted


def test_settings_survive_a_round_trip(app, settings_path, tmp_path):
    panel = app.panels["transect"]
    panel.site.set("EBM")
    panel.number.set("T6")
    panel.prefix.set("EBM_W25")
    panel.output.set(str(tmp_path / "out"))
    app.save_config()

    from kelpquest.config import AppConfig

    back = AppConfig.load(settings_path)
    assert back.site_name == "EBM"
    assert back.transect_number == "T6"
    assert back.transect_id == "EBM_W25_T6"


def test_the_transect_id_is_composed_not_typed_twice(app):
    """The prefix is asked for once; the number is appended."""
    panel = app.panels["transect"]
    panel.prefix.set("EBM_W25")
    panel.number.set("T3")
    app.collect_all()
    assert app.cfg.transect_id == "EBM_W25_T3"
    # And the field says so, rather than leaving it to be worked out.
    assert "EBM_W25_T3" in panel.prefix.status.cget("text")


def test_composing_the_transect_id_does_not_recurse(app):
    """Both halves' change handlers touch the other's note; without a
    notify=False path that pair calls itself until Tk runs out of stack."""
    panel = app.panels["transect"]
    for value in ("EBM_W25", "CNL_S24", "EBM_W25"):
        panel.prefix.set(value)
        panel.number.set("T6")
        app.update()
    assert app.panels["transect"].prefix.get() == "EBM_W25"


def test_the_unmapped_label_card_is_hidden_until_there_are_some(app):
    """An empty 'labels the labelset could not name' card is a puzzle, not
    information."""
    panel = app.panels["rejoin"]
    panel._show_unmapped([])
    app.update()
    assert not panel.unmapped_card.winfo_ismapped()


def test_an_unmapped_label_gets_a_row_and_a_labelset_dropdown(app, tmp_path):
    """The codes come from the labelset, so a label added to the project turns
    up in the dropdown without a code change here."""
    import json

    labelset = tmp_path / "labelset.json"
    labelset.write_text(json.dumps([
        {"short_label_code": "SU_silt", "long_label_code": "substrate - Silt"},
        {"short_label_code": "KE_sugar", "long_label_code": "kelp - Sugar"},
    ]), encoding="utf-8")
    was = app.cfg.classify.labelset
    app.cfg.classify.labelset = str(labelset)
    try:
        panel = app.panels["rejoin"]
        panel._show_unmapped([("![](https://x/y.png) Ribbon", 12)])
        app.update()
        assert panel.unmapped_card.winfo_ismapped()
        assert len(panel._unmapped) == 1
        raw, picker = panel._unmapped[0]
        # The raw choice is kept for the mapping; the row shows it cleaned.
        assert raw == "![](https://x/y.png) Ribbon"
        assert "SU_silt — substrate - Silt" in picker.cget("values")
    finally:
        app.cfg.classify.labelset = was
        app.panels["rejoin"]._show_unmapped([])
        app.update()


def test_mapping_with_nothing_picked_says_so_rather_than_saving(app, tmp_path):
    import json

    labelset = tmp_path / "labelset.json"
    labelset.write_text(json.dumps(
        [{"short_label_code": "SU_silt", "long_label_code": "silt"}]),
        encoding="utf-8")
    was = app.cfg.classify.labelset
    app.cfg.classify.labelset = str(labelset)
    try:
        panel = app.panels["rejoin"]
        panel._show_unmapped([("Ribbon", 3)])
        app.update()
        panel._add_expansions()
        app.update()
        assert "Pick a label" in panel.map_note.cget("text")
    finally:
        app.cfg.classify.labelset = was
        app.panels["rejoin"]._show_unmapped([])
        app.update()


def test_the_report_can_be_filtered_to_one_transect(app):
    """The shared multiple-choice and expert sets carry every transect's
    subjects, so without this a report meant for one summarises all of them."""
    app.panels["transect"].prefix.set("EBM_W25")
    app.panels["transect"].number.set("T6")
    app.select("report")
    app.update()
    panel = app.panels["report"]
    panel.load()
    app.update()
    # Defaults to the transect the first step was pointed at, rather
    # than being typed a second time.
    assert panel.transect.get() == "EBM_W25_T6"
    app.collect_all()
    assert app.cfg.report.transect_id == "EBM_W25_T6"


def test_the_report_knows_where_the_analysis_tool_is(app):
    """It shipped as analyze_; the docs say analyse_. The report once said it
    missing while it sat in the scripts folder."""
    app.select("report")
    app.update()
    assert "missing" not in app.panels["report"].tool.cget("text")


def test_reuse_is_off_until_it_is_asked_for(app):
    """A reused export has none of the votes cast since it was downloaded, so
    the default is the correct answer rather than the fast one."""
    app.select("export")
    app.update()
    panel = app.panels["export"]
    panel.reuse.set(False)
    panel._reuse_toggled()
    app.update()
    assert "generated fresh" in panel.reuse_note.cget("text")


def test_the_re_download_field_only_matters_when_reuse_is_on(app):
    app.select("export")
    app.update()
    panel = app.panels["export"]
    panel.reuse.set(True)
    panel._reuse_toggled()
    app.update()
    assert panel.refresh.entry.cget("state") == "normal"
    panel.reuse.set(False)
    panel._reuse_toggled()
    app.update()
    assert panel.refresh.entry.cget("state") == "disabled"


def test_the_panel_says_which_sets_are_already_downloaded(app, tmp_path):
    """The file's age is the whole decision, so it goes on screen next to
    the choice rather than being left to be looked up."""
    from kelpquest import export

    folder = tmp_path / "exports"
    folder.mkdir()
    existing = folder / "an_export.csv"
    existing.write_text("classification_id\n1\n", encoding="utf-8")
    export.record(folder, "136818", "Multiple Choice - Part 2", existing)

    app.select("export")
    panel = app.panels["export"]
    was_out, was_ids = panel.output.get(), panel.set_ids.get()
    try:
        panel.output.set(str(folder))
        panel.set_ids.set("136807, 136818")
        panel.reuse.set(True)
        panel._reuse_toggled()
        app.update()
        text = panel.reuse_note.cget("text")
        assert "136818" in text and "today" in text
        # And it does not claim the other one will be downloaded: the run
        # matches on the set's name too, which needs Zooniverse.
        assert "may still be reused" in text
    finally:
        panel.output.set(was_out)
        panel.set_ids.set(was_ids)
        panel.reuse.set(False)
        panel._reuse_toggled()


def test_the_export_settings_survive_a_round_trip(app, settings_path):
    app.select("export")
    panel = app.panels["export"]
    panel.reuse.set(True)
    panel.refresh.set("136818")
    app.save_config()
    from kelpquest.config import AppConfig

    back = AppConfig.load(settings_path)
    assert back.export.reuse_existing is True
    assert back.export.refresh_ids == "136818"
    panel.reuse.set(False)
    panel.refresh.set("")


def test_the_report_lists_the_transects_in_the_export(app, tmp_path):
    """An export of the shared subject sets holds whichever transects happened
    to be in them, which is not something anybody can recall."""
    import csv
    import json

    path = tmp_path / "export.csv"
    with path.open("w", newline="", encoding="utf-8") as fh:
        w = csv.writer(fh)
        w.writerow(["classification_id", "subject_ids", "subject_data"])
        for i, transect in enumerate(["EBM_W25_T6", "EBM_W25_T6",
                                      "PKB_S25_T1"]):
            w.writerow([i, f"s{i}", json.dumps(
                {f"s{i}": {"transect_id": transect, "row": 1, "column": 2}})])

    app.select("report")
    panel = app.panels["report"]
    was = panel.export_csv.get()
    try:
        panel.export_csv.set(str(path))
        panel._list_transects()
        app.update()
        shown = panel.transects_box.get("1.0", "end")
        assert "EBM_W25_T6" in shown and "PKB_S25_T1" in shown
        # Both, comma-separated, ready to paste into the filter.
        assert "EBM_W25_T6, PKB_S25_T1" in shown
    finally:
        panel.export_csv.set(was)


def test_the_transect_filter_takes_several(app):
    app.select("report")
    panel = app.panels["report"]
    panel.transect.set("EBM_W25_T6, PKB_S25_T1")
    panel.transect.refresh()
    app.update()
    assert "2 transect(s)" in panel.transect.status.cget("text")
    app.collect_all()
    assert app.cfg.report.transect_id == "EBM_W25_T6, PKB_S25_T1"


# --------------------------------------------------------------------------
#  the Zooniverse account card
# --------------------------------------------------------------------------

#: Distinctive, so a leak into a widget is unmistakable. Not a real password.
_SECRET = "correct-horse-battery-staple-7731"


@pytest.fixture
def account_panels(app, monkeypatch):
    """Both pages' account cards, with a fake credential store behind them."""
    from kelpquest import zooniverse

    saved: dict[str, str] = {}
    monkeypatch.setattr(zooniverse, "keyring_available",
                        lambda: (True, "FakeKeyring"))
    monkeypatch.setattr(zooniverse, "stored_password",
                        lambda user: saved.get(user, ""))
    monkeypatch.setattr(zooniverse, "save_credentials",
                        lambda user, pw: saved.setdefault(user, pw) and "Fake")
    monkeypatch.setattr(zooniverse, "forget_credentials",
                        lambda user: saved.pop(user, None) is not None)
    return [app.panels["upload"].account, app.panels["export"].account], saved


def test_the_password_box_is_masked(account_panels):
    cards, _saved = account_panels
    for card in cards:
        assert card.password.entry.cget("show")


def test_the_password_is_never_filled_in_from_the_store(account_panels, app):
    """Write-only. A box that renders the saved password puts it on screen
    for anyone walking past, and in any screen recording."""
    cards, saved = account_panels
    saved["m-williams"] = _SECRET
    for card in cards:
        card.username.set("m-williams")
        card.load()
        app.update()
        assert card.password.get() == ""
        assert _SECRET not in card.status.cget("text")
        assert _SECRET not in card.note.cget("text")


def test_a_rejected_sign_in_does_not_put_the_password_on_screen(
        account_panels, app, monkeypatch):
    """The failure message is rendered verbatim, so whatever it carries is
    shown. Nothing about the password may be in it -- not even its length."""
    from kelpquest import zooniverse

    monkeypatch.setattr(zooniverse, "client_available", lambda: (True, ""))

    def refuse(username, password):
        raise RuntimeError("Zooniverse rejected that username or password.")

    monkeypatch.setattr(zooniverse, "verify", refuse)
    card = account_panels[0][0]
    card.username.set("m-williams")
    card.password.set(_SECRET)
    card._sign_in()
    app.update()
    assert _SECRET not in card.status.cget("text")
    assert "rejected" in card.status.cget("text")
    # And a refused password is not saved.
    assert "m-williams" not in account_panels[1]


def test_a_good_sign_in_saves_and_clears_the_box(account_panels, app,
                                                 monkeypatch):
    from kelpquest import zooniverse

    monkeypatch.setattr(zooniverse, "client_available", lambda: (True, ""))
    monkeypatch.setattr(zooniverse, "verify", lambda u, p: u)
    cards, saved = account_panels
    card = cards[0]
    card.username.set("m-williams")
    card.project.set("24397")
    card.password.set(_SECRET)
    card._sign_in()
    app.update()
    assert saved["m-williams"] == _SECRET
    # Cleared, so it is not left sitting in a widget for the session.
    assert card.password.get() == ""
    assert "A password is saved" in card.note.cget("text")


def test_signing_in_on_one_page_signs_in_on_the_other(account_panels, app):
    """One account, two views of it -- the card holds no state of its own."""
    upload, export = account_panels[0]
    upload.username.set("m-williams")
    upload.project.set("24397")
    upload.collect()
    export.load()
    app.update()
    assert export.username.get() == "m-williams"
    assert export.project.get() == "24397"


def test_without_a_keyring_the_save_button_is_off(app, monkeypatch):
    """Rather than appearing to work and forgetting between runs."""
    from kelpquest import zooniverse

    monkeypatch.setattr(zooniverse, "keyring_available",
                        lambda: (False, "pip install keyring"))
    card = app.panels["upload"].account
    card.refresh()
    app.update()
    assert card.sign_in_btn.cget("state") == "disabled"
    assert "pip install keyring" in card.note.cget("text")


def _folds(widget):
    """Every Disclosure under a widget. ``why()`` hangs one inside a card, so
    the panel's own children are not far enough down."""
    from kelpquest.gui.widgets import Disclosure

    found = []
    for child in widget.winfo_children():
        if isinstance(child, Disclosure):
            found.append(child)
        found.extend(_folds(child))
    return found


def test_the_report_does_not_sign_in_unless_asked(app):
    """Every other thing on that page reads a file off disk. The queue check
    is the one that leaves the machine, so it starts off."""
    panel = app.panels["report"]
    assert panel.queues_var.get() is False
    panel.collect()
    assert app.cfg.report.check_queues is False


def test_asking_about_queues_without_naming_a_set_is_refused(app, tmp_path):
    """A tick with an empty box would sign in and ask about nothing.

    The page's earlier checks have to be satisfied first, or this passes for
    the wrong reason -- it was the missing export it complained about.
    """
    panel = app.panels["report"]
    csv = tmp_path / "export.csv"
    csv.write_text("classification_id\n1\n", encoding="utf-8")
    was = (panel.export_csv.get(), panel.output.get())
    panel.export_csv.set(str(csv))
    panel.output.set(str(tmp_path))
    assert panel.validate() is None, "the page was not otherwise valid"

    panel.queues_var.set(True)
    panel.queue_sets.set("")
    assert "Name the subject set" in (panel.validate() or "")
    panel.queue_sets.set("137142")
    assert panel.validate() is None

    panel.queues_var.set(False)
    panel.queue_sets.set("")
    panel.export_csv.set(was[0])
    panel.output.set(was[1])


def test_the_queue_card_says_why_the_export_cannot_answer_it(app):
    """The counter-intuitive part -- that a queue nobody has opened and a
    workflow the subject was never in look identical in an export -- has to
    be on the page, not just in the commit message."""
    text = " ".join(f.text.cget("text") for f in _folds(app.panels["report"]))
    assert "leaves no rows" in text
    assert "Only the subject set knows what is in it" in text


def test_the_training_page_does_not_sign_in_unless_asked(app):
    """Same rule as the report's queue check: reading an export stays local,
    and the one thing that leaves the machine starts off."""
    panel = app.panels["training"]
    assert panel.set_var.get() is False
    panel.collect()
    assert app.cfg.training.check_set is False


def test_asking_about_the_training_set_without_naming_it_is_refused(
        app, tmp_path):
    """A tick with an empty box would sign in and ask about nothing."""
    panel = app.panels["training"]
    csv = tmp_path / "training_export.csv"
    csv.write_text("classification_id\n1\n", encoding="utf-8")
    was = (panel.export_csv.get(), panel.output.get())
    panel.export_csv.set(str(csv))
    panel.output.set(str(tmp_path))
    assert panel.validate() is None, "the page was not otherwise valid"

    panel.set_var.set(True)
    panel.set_ids.set("")
    assert "subject set's ID" in (panel.validate() or "")
    panel.set_ids.set("138298")
    assert panel.validate() is None

    panel.set_var.set(False)
    panel.set_ids.set("")
    panel.export_csv.set(was[0])
    panel.output.set(was[1])


def test_the_training_page_says_where_the_right_answer_comes_from(app):
    """That the metadata gives an index rather than the answer's words, and
    that the words are read back from the recorded verdicts, is the whole
    reason to trust the scores. It belongs on the page."""
    text = " ".join(f.text.cget("text") for f in _folds(app.panels["training"]))
    assert "index" in text
    assert "nothing is assumed" in text.lower()


def test_both_pages_default_to_leaving_nobody_out(app):
    """A field left over from a what-if run would quietly change the next
    report's numbers, or the next set of labels."""
    for key in ("report", "rejoin"):
        panel = app.panels[key]
        assert panel.exclude.get() == "", key
        panel.collect()
    assert app.cfg.report.exclude_users == ""
    assert app.cfg.rejoin.exclude_users == ""


def test_leaving_somebody_out_round_trips_through_the_settings(app):
    for key, section in (("report", "report"), ("rejoin", "rejoin")):
        panel = app.panels[key]
        panel.exclude.set("clickbot")
        panel.collect()
        assert getattr(app.cfg, section).exclude_users == "clickbot"
        panel.exclude.set("")
        panel.collect()


def test_the_rejoin_page_says_the_labels_are_a_comparison(app):
    """It changes the label that travels to Toolbox and into the percent
    cover, which is further than the report goes."""
    text = " ".join(f.text.cget("text") for f in _folds(app.panels["rejoin"]))
    assert "comparison" in text.lower()
    assert "Nothing here reaches back" in text


def test_the_report_page_says_it_is_not_a_correction(app):
    """Somebody will read a without-them report as the true one. The page has
    to say that Zooniverse counted those votes regardless."""
    text = " ".join(f.text.cget("text") for f in _folds(app.panels["report"]))
    assert "What this is not is a correction" in text
    assert "retired subjects on them" in text
    assert "75% threshold" in text


def test_the_cover_page_names_the_table_after_its_own_inputs(app, tmp_path):
    """Not after the transect step, which is often pointed elsewhere."""
    panel = app.panels["cover"]
    app.cfg.transect_id_prefix, app.cfg.transect_number = "SOS_S25", "T1"
    annotations = tmp_path / "FPR_S25_T1.csv"
    annotations.write_text("Name,Label\n", encoding="utf-8")
    panel.annotations.set([str(annotations)])
    app.update()
    assert panel.file_name.get() == "FPR_S25_T1_percent_cover_telemetry.csv"
    assert "SOS_S25" not in panel.name_note.cget("text")


def test_the_cover_page_keeps_a_name_you_typed(app, tmp_path):
    panel = app.panels["cover"]
    first = tmp_path / "FPR_S25_T1.csv"
    first.write_text("Name,Label\n", encoding="utf-8")
    panel.annotations.set([str(first)])
    app.update()
    panel.file_name.set("port_of_seattle_2025.csv")
    second = tmp_path / "FPR_S25_T2.csv"
    second.write_text("Name,Label\n", encoding="utf-8")
    panel.annotations.set([str(second)])
    app.update()
    assert panel.file_name.get() == "port_of_seattle_2025.csv"
    assert "would be" in panel.name_note.cget("text")


def test_the_cover_page_note_follows_the_output_folder(app, tmp_path):
    """The note said one folder while the box said another."""
    panel = app.panels["cover"]
    panel.output.set(str(tmp_path / "somewhere_else"))
    app.update()
    assert "somewhere_else" in panel.name_note.cget("text")
