"""
The multiple-choice answer, and the Toolbox code it maps to.

Three scripts read a multiple-choice classification and have to agree on what
the volunteer said: the report (`analyze_classifications.py`), the Toolbox
rejoin (`zooni_to_toolbox_annot.py`) and the volunteer review
(`kelpquest/volunteers.py`). They each hold their own copy of the rule, because
`scripts/` is a folder of standalone tools rather than a package, so the thing
worth testing is that the three copies still say the same thing.

Two bugs are pinned here, both of which were putting confident wrong labels
into Toolbox rather than failing visibly:

* The rule stopped at T3, but the workflow runs to T6. Brown algae, green algae
  and sessile invert lost their species answer and fell back to the bare group.
* A bare species is ambiguous: "Filamentous" is an option under red, brown and
  green algae alike, and all three mapped to one code.

The scripts are loaded by path, the way `kelpquest/report.py` loads the
analyser -- there is no `scripts.` package to import.
"""

from __future__ import annotations

import importlib.util
import json
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parent.parent
sys.path.insert(0, str(ROOT))

pytest.importorskip("pandas")


def _load(filename: str, name: str):
    path = ROOT / "scripts" / filename
    if not path.is_file():
        pytest.skip(f"{filename} is not in scripts/")
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


@pytest.fixture(scope="module")
def rejoin_script():
    return _load("zooni_to_toolbox_annot.py", "test_ztb")


@pytest.fixture(scope="module")
def report_script():
    return _load("analyze_classifications.py", "test_analyse")


#: Cut down from the real labelset, keeping the three Filamentous codes that
#: the bare-label rule could not tell apart.
LABELSET = [
    {"short_label_code": "RE_filam", "long_label_code": "red algae - Filamentous"},
    {"short_label_code": "BR_filam", "long_label_code": "brown algae - Filamentous"},
    {"short_label_code": "GR_filam", "long_label_code": "green algae - Filamentous"},
    {"short_label_code": "BR_sarg", "long_label_code": "brown algae - Sargassum"},
    {"short_label_code": "BR_fucus", "long_label_code": "brown algae - Fucus"},
    {"short_label_code": "GR_ulva", "long_label_code": "green algae - Ulva"},
    {"short_label_code": "SI_kelpBry", "long_label_code": "sessile invert - Kelp bryozoan"},
    {"short_label_code": "SI", "long_label_code": "sessile invert - Other"},
    {"short_label_code": "KE_5rib", "long_label_code": "kelp - 5-Rib"},
    {"short_label_code": "SU_cob", "long_label_code": "substrate - Cobble"},
    {"short_label_code": "MS", "long_label_code": "Mobile species"},
]


def annotations(group: str, task: str = "", sub: str = "") -> str:
    tasks = [{"task": "T0", "task_label": "Choose the group", "value": group}]
    if task:
        tasks.append({"task": task, "task_label": "If …, is it", "value": sub})
    return json.dumps(tasks)


def code_for(rejoin_script, label: str):
    """The Toolbox short code a consensus label maps to, or None."""
    label_map = rejoin_script.build_label_map(LABELSET)
    short, _long = rejoin_script.map_to_toolbox_codes(
        rejoin_script.clean_markdown_labels(label), label_map,
        rejoin_script.DEFAULT_MANUAL_OVERRIDES,
        rejoin_script.DEFAULT_EXPANSIONS)
    return short


# --------------------------------------------------------------------------
#  Every follow-up task is read
# --------------------------------------------------------------------------


@pytest.mark.parametrize("group, task, sub, expected", [
    ("Kelp", "T1", "Sugar", "Kelp - Sugar"),
    ("Red algae", "T2", "Leafy", "Red algae - Leafy"),
    ("Substrate", "T3", "Cobble", "Substrate - Cobble"),
    # The three that the T3 cut-off dropped.
    ("Brown algae", "T4", "Fucus", "Brown algae - Fucus"),
    ("Green algae", "T5", "Ulva", "Green algae - Ulva"),
    ("Sessile invert", "T6", "Kelp bryozoan", "Sessile invert - Kelp bryozoan"),
])
def test_the_rejoin_reads_every_follow_up_task(rejoin_script, group, task, sub,
                                               expected):
    assert rejoin_script.extract_multi_chosen_label(
        annotations(group, task, sub)) == expected


@pytest.mark.parametrize("group, task, sub", [
    ("Kelp", "T1", "Sugar"),
    ("Brown algae", "T4", "Fucus"),
    ("Green algae", "T5", "Ulva"),
    ("Sessile invert", "T6", "Kelp bryozoan"),
])
def test_the_report_and_the_rejoin_agree(report_script, rejoin_script,
                                         group, task, sub):
    """Two copies of one rule. They drift, and the drift is silent."""
    import pandas as pd

    ann = annotations(group, task, sub)
    from_report = report_script.parse_annotations(
        pd.Series([ann]),
        pd.Series([sorted(report_script.MULTI_WORKFLOW_IDS)[0]])).iloc[0]
    assert from_report == rejoin_script.extract_multi_chosen_label(ann)


def test_the_volunteer_review_agrees_too(rejoin_script):
    from kelpquest import volunteers

    ann = annotations("Brown algae", "T4", "Filamentous")
    answer, group = volunteers._parse_answer(
        ann, is_multi=True, clean=lambda s: s.strip())
    assert answer == rejoin_script.extract_multi_chosen_label(ann)
    assert group == "Brown algae"


# --------------------------------------------------------------------------
#  A species keeps its group
# --------------------------------------------------------------------------


def test_filamentous_maps_to_a_different_code_in_each_group(rejoin_script):
    """The bug this was found through.

    "Filamentous" sits under red, brown and green algae. As a bare label all
    three were one answer and one code; qualified, each lands on its own.
    """
    codes = {}
    for group, task in [("Red algae", "T2"), ("Brown algae", "T4"),
                        ("Green algae", "T5")]:
        label = rejoin_script.extract_multi_chosen_label(
            annotations(group, task, "Filamentous"))
        codes[group] = code_for(rejoin_script, label)
    assert codes == {"Red algae": "RE_filam",
                     "Brown algae": "BR_filam",
                     "Green algae": "GR_filam"}


def test_a_group_with_no_species_does_not_borrow_one(rejoin_script):
    """A bare "Brown algae" used to map to Sargassum.

    Every brown algae point in the project was written to Toolbox as
    Sargassum, and marked Verified. Unmapped is the right answer: it lands as
    "Review" for somebody to decide instead of as a confident wrong label.
    """
    for group in ("Brown algae", "Green algae"):
        label = rejoin_script.extract_multi_chosen_label(annotations(group))
        assert label == group
        assert code_for(rejoin_script, label) is None, (
            f"{group} with no species answered still maps to a species code")


def test_a_group_that_has_no_species_question_still_maps(rejoin_script):
    """"Mobile species" answers T0 and stops, by design, and has its own code."""
    label = rejoin_script.extract_multi_chosen_label(annotations("Mobile species"))
    assert label == "Mobile species"
    assert code_for(rejoin_script, label) == "MS"


def test_not_sure_is_still_routed_to_review(rejoin_script):
    label = rejoin_script.extract_multi_chosen_label(
        annotations("Not sure (needs expert review)"))
    assert code_for(rejoin_script, label) == "Review"


# --------------------------------------------------------------------------
#  Mapping straight onto the labelset
# --------------------------------------------------------------------------


@pytest.mark.parametrize("group, task, sub, expected_code", [
    ("Red algae", "T2", "Filamentous", "RE_filam"),
    ("Brown algae", "T4", "Sargassum", "BR_sarg"),
    ("Green algae", "T5", "Ulva", "GR_ulva"),
    ("Sessile invert", "T6", "Kelp bryozoan", "SI_kelpBry"),
    # Hyphen and capitals: _norm_key turns "5-Rib" into "5_rib", so the old
    # expansions key "5-rib" never matched and these landed as Review.
    ("Kelp", "T1", "5-Rib", "KE_5rib"),
])
def test_a_qualified_answer_hits_the_labelset_directly(rejoin_script, group,
                                                       task, sub,
                                                       expected_code):
    """The qualified form *is* the labelset's long_label_code format.

    So these resolve through build_label_map rather than through the
    bare-species expansions table, which is where the wrong codes came from.
    """
    label = rejoin_script.extract_multi_chosen_label(
        annotations(group, task, sub))
    assert code_for(rejoin_script, label) == expected_code


def test_the_other_sessile_invert_wording_maps(rejoin_script):
    """The labelset calls it "Other"; the workflow says "Other sessile invert"."""
    label = rejoin_script.extract_multi_chosen_label(
        annotations("Sessile invert", "T6", "Other sessile invert"))
    assert code_for(rejoin_script, label) == "SI"


def test_markdown_image_tags_are_stripped_from_both_halves(rejoin_script):
    """Real answers carry a field-guide thumbnail in the option text."""
    ann = json.dumps([
        {"task": "T0", "value": "![g](https://x/g.png)Brown algae\n"},
        {"task": "T4", "value": " ![f](https://x/f.png) Fucus "},
    ])
    label = rejoin_script.extract_multi_chosen_label(ann)
    # Cleaned on the way out, so no caller has to know to do it.
    assert label == "Brown algae - Fucus"
    assert code_for(rejoin_script, label) == "BR_fucus"
