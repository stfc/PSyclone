# ############################################################################
# (c) Crown copyright Met Office. All rights reserved.
# For further details please refer to the file COPYRIGHT
# which you should have received as part of this distribution
# ############################################################################

"""
Unit tests for the psyclone_control module.
"""

from pathlib import Path
import pytest
import yaml

from psyclone.scripts.psyclone_control import (
    PsycloneControl,
    PsyclonePhase,
    PsycloneRule,
)


def test_psyclone_info_properties():
    """
    Test initial properties and getters of PsyclonePhase.
    """
    script_root = Path("/scripts")

    info = PsyclonePhase(name="test_phase", script_paths=[script_root])

    assert info.name == "test_phase"
    assert info.comment == ""
    assert info.api == ""
    assert info.opt_paths == [script_root]


def test_psyclone_rule_validation_and_empty_files():
    """Test validation and normalisation of rule file definitions."""
    with pytest.raises(ValueError, match="must have a 'files' attribute"):
        PsycloneRule("missing_files", {})

    for files in ([], None):
        rule = PsycloneRule("empty_files", {"files": files})
        assert rule.get_matching_pattern(Path("file.f90")) is None

    rule = PsycloneRule(
        "no_params", {"files": [{"file.f90": None}]}
    )
    assert rule.get_matching_pattern(Path("file.f90")) == ("file.f90", {})


@pytest.mark.parametrize("escaped_wildcard", ["\\*", "'*'", '"*"'])
def test_psyclone_info_wildcard_handling(escaped_wildcard):
    """
    Verify different yaml wildcard string variants parse as expected.
    """
    info = PsyclonePhase("phase", [Path()])
    # Indirectly hit _read_rule via update
    yaml_dict = {"rules": [{"script": "some_script.py",
                            "files": escaped_wildcard}]}
    info.update(yaml_dict)
    # There should be one rule
    assert len(info._rules) == 1
    assert info._rules[0].name == "some_script.py"

    assert info._rules[0]._file_list == [("*", {})]


def test_psyclone_control_read_and_to_yaml(tmp_path):
    """
    Test full workflow: reading configuration files and generating YAML output.
    """
    yaml_content_1 = """
phases:
  - dsl
dsl:
  comment: "PSyclone DSL Phase"
  api: lfric
  file_pattern: "*x90"
  script_dir: psykal
  rules:
    - script: global.py
      files: "*"
    - file_specific:
        files: "*"
"""
    yaml_file_1 = tmp_path / "psyclone_info.yaml"
    yaml_file_1.write_text(yaml_content_1, encoding="utf-8")

    # Second YAML payload tests appending/overwriting phase specifications
    yaml_content_2 = """
phases:
  - dsl
  - secondary
secondary:
  comment: "Secondary phase"
  script_dir: alternative
"""
    yaml_file_2 = tmp_path / "psyclone_info_override.yaml"
    yaml_file_2.write_text(yaml_content_2, encoding="utf-8")

    script_root = tmp_path / "scripts"

    pc = PsycloneControl(script_paths=[script_root])

    # Read first file
    pc.read(yaml_file_1)
    assert pc.all_phases == ["dsl"]

    info_dsl = pc.get_info("dsl")
    assert info_dsl.comment == "PSyclone DSL Phase"
    assert info_dsl.api == "lfric"
    assert info_dsl.file_pattern == "*x90"
    assert info_dsl.opt_paths == [script_root / "psykal"]

    # Read second file to test incremental overrides
    pc.read(yaml_file_2)
    assert pc.all_phases == ["dsl", "secondary"]
    assert pc.get_info("secondary").comment == "Secondary phase"
    assert pc.get_info("secondary").file_pattern is None

    # Test YAML text generation output matches structures
    yaml_out = pc.to_yaml()
    assert f"#       {yaml_file_1.resolve()}" in yaml_out
    assert f"#       {yaml_file_2.resolve()}" in yaml_out

    print("XX", yaml_out)
    parsed_out = yaml.safe_load(yaml_out)
    assert parsed_out["phases"] == ["dsl", "secondary"]
    assert parsed_out["dsl"]["api"] == "lfric"
    assert parsed_out["dsl"]["file_pattern"] == "*x90"
    assert "file_pattern" not in parsed_out["secondary"]


def test_psyclone_control_includes_are_recursive_and_ordered(tmp_path):
    """Test that nested includes are read before their parent files."""
    file3 = tmp_path / "file3.yaml"
    file3.write_text("""
phases: [phase]
phase:
  comment: file3
""", encoding="utf-8")
    file4 = tmp_path / "file4.yaml"
    file4.write_text("""
phases: [phase]
phase:
  comment: file4
""", encoding="utf-8")
    file2 = tmp_path / "file2.yaml"
    file2.write_text("""
include: [file3.yaml, file4.yaml]
phase:
  comment: file2
""", encoding="utf-8")
    file1 = tmp_path / "file1.yaml"
    file1.write_text("""
include: file2.yaml
phase:
  comment: file1
""", encoding="utf-8")

    control = PsycloneControl(script_paths=[])
    control.read(file1)

    assert control.get_info("phase").comment == "file1"
    assert control._all_files_read == [
        file3.resolve(), file4.resolve(), file2.resolve(), file1.resolve()
    ]


@pytest.mark.parametrize("include", [None, {}, ["file.yaml", 1]])
def test_psyclone_control_rejects_invalid_include(tmp_path, include):
    """Test that an include must be a filename or list of filenames."""
    control_file = tmp_path / "control.yaml"
    control_file.write_text(yaml.safe_dump({"include": include}),
                            encoding="utf-8")
    control = PsycloneControl(script_paths=[])

    if include is None:
        control.read(control_file)
    else:
        with pytest.raises(ValueError, match="must be a YAML filename"):
            control.read(control_file)


def test_psyclone_control_rejects_include_cycle(tmp_path):
    """Test that recursive includes produce a useful error."""
    file1 = tmp_path / "file1.yaml"
    file2 = tmp_path / "file2.yaml"
    file1.write_text("include: file2.yaml\n", encoding="utf-8")
    file2.write_text("include: file1.yaml\n", encoding="utf-8")

    with pytest.raises(ValueError, match="Recursive include detected"):
        PsycloneControl(script_paths=[]).read(file1)


def test_file_specific_script_resolution(tmp_path):
    """
    Validate looking up file-specific scripts inside source tree trees.
    """
    base_src = tmp_path / "src"
    script_root = tmp_path / "scripts"

    # Define an active script path destination directory
    opt_dir = script_root / "psykal"
    opt_dir.mkdir(parents=True)

    info = PsyclonePhase(name="dsl", script_paths=[script_root])
    info.update({"script_dir": "psykal"})

    # Case 1: Target file is out of any base path boundary
    external_file = tmp_path / "outside" / "some_mod.x90"
    assert info.file_specific_script(external_file, base_src) is None

    # Case 2: Target inside src directory, but no companion exists
    src_file = base_src / "kernel" / "some_mod.x90"
    assert info.file_specific_script(src_file, base_src) is None

    # Case 3: Script target exists matching the relative structure
    expected_script = opt_dir / "kernel" / "some_mod.py"
    expected_script.parent.mkdir(parents=True, exist_ok=True)
    expected_script.touch()

    assert info.file_specific_script(src_file, base_src) == expected_script


def test_get_script_matching_logic(tmp_path):
    """
    Verify filtering behavior, fallback hierarchies, and exception conditions.
    """
    base_src = tmp_path / "src"
    script_root = tmp_path / "scripts"
    opt_dir = script_root / "psykal"
    opt_dir.mkdir(parents=True)

    info = PsyclonePhase(name="dsl", script_paths=[script_root])

    # Setup rules: non-matching pattern, NO_SCRIPT rule, then explicit scripts
    yaml_config = {
        "script_dir": "psykal",
        "rules": [
            {"exclude": {"files": ["ignored_module.x90"]}},
            {"no_script": {"files": ["skipped_module.x90"]}},
            {"script": "missing_script.py", "files": ["broken_module.x90"]},
            {"script": "valid_script.py", "files": ["good_module.x90"]},
            {"file_specific": {"files": ["\\*"]}},
        ],
    }
    info.update(yaml_config)

    # 1. Test standard pattern mismatch fallback
    assert (
        info.get_script(Path("unmatched_file.x90"), base_src)
        == (PsyclonePhase.RESULT_EXCLUDE, {})
    )

    # 2. Test explicit EXCLUDE rules matching
    assert (
        info.get_script(Path("ignored_module.x90"), base_src)
        == (PsyclonePhase.RESULT_EXCLUDE, {})
    )

    # 3. Test explicit NO_SCRIPT matching
    assert (
        info.get_script(Path("skipped_module.x90"), base_src)
        == (PsyclonePhase.RESULT_NO_SCRIPT, {})
    )

    # 4. Test explicit rule script missing physically on storage disk
    with pytest.raises(
        FileNotFoundError, match="Cannot find script '.*missing_script.py'"
    ):
        info.get_script(Path("broken_module.x90"), base_src)

    # 5. Test explicit rule script that exists successfully
    valid_script_path = opt_dir / "valid_script.py"
    valid_script_path.touch()
    assert info.get_script(Path("good_module.x90"), base_src) == (
        valid_script_path, {})

    # 6. Test file_specific script with non-existent explicit definition
    info_strict = PsyclonePhase(name="dsl", script_paths=[script_root])
    info_strict.update(
        {"script_dir": "psykal",
         "rules": [
             {"file_specific": {"files": ["explicit_custom.x90"]}}]}
    )
    with pytest.raises(
        FileNotFoundError, match="Cannot find explicitly requested script"
    ):
        info_strict.get_script(base_src / "explicit_custom.x90", base_src)

    # 7. File_specific if the script exists:
    valid_script_path = opt_dir / "file_specific.py"
    valid_script_path.touch()
    assert info.get_script(base_src / "file_specific.x90", base_src) == (
        valid_script_path, {})


def test_script_search_paths(tmp_path):
    """
    Verify that scripts are searched in all script paths, in order, and that
    an error is only raised if a script is in none of them.
    """
    base_src = tmp_path / "src"
    root1 = tmp_path / "scripts1"
    root2 = tmp_path / "scripts2"
    for root in (root1, root2):
        (root / "psykal").mkdir(parents=True)

    pc = PsycloneControl(script_paths=[root1, root2])
    control_file = tmp_path / "control.yaml"
    control_file.write_text(yaml.dump({
        "phases": ["dsl"],
        "dsl": {
            "script_dir": "psykal",
            "rules": [
                {"script": "global.py", "files": ["a.x90"]},
                {"script": "both.py", "files": ["b.x90"]},
                {"file_specific": {"files": ["c.x90"]}},
                {"file_specific": {"files": ["\\*"]}},
            ]}}), encoding="utf8")
    pc.read(control_file)
    info = pc.get_info("dsl")
    assert info.opt_paths == [root1 / "psykal", root2 / "psykal"]

    # A script that is not in any search path.
    with pytest.raises(FileNotFoundError) as err:
        info.get_script(Path("a.x90"), base_src)
    assert "Cannot find script 'global.py'" in str(err.value)
    assert str(root1 / "psykal" / "global.py") in str(err.value)
    assert str(root2 / "psykal" / "global.py") in str(err.value)

    # A script that is only in the second path is found.
    second = root2 / "psykal" / "global.py"
    second.touch()
    assert info.get_script(Path("a.x90"), base_src) == (second, {})

    # If it is in both, the first path wins.
    (root1 / "psykal" / "both.py").touch()
    (root2 / "psykal" / "both.py").touch()
    assert info.get_script(Path("b.x90"), base_src) == (
        root1 / "psykal" / "both.py", {})

    # File-specific scripts: not found anywhere is an error for an
    # explicit file name ...
    with pytest.raises(FileNotFoundError, match="explicitly requested"):
        info.get_script(base_src / "c.x90", base_src)
    # ... but is found if it only exists in the second path.
    specific = root2 / "psykal" / "c.py"
    specific.touch()
    assert info.get_script(base_src / "c.x90", base_src) == (specific, {})


def test_get_script_parameters_use_last_matching_pattern(tmp_path):
    """Verify only the last matching file pattern overrides rule defaults."""
    script_dir = tmp_path / "scripts" / "psykal"
    script_dir.mkdir(parents=True)
    script_path = script_dir / "global.py"
    script_path.touch()

    info = PsyclonePhase("dsl", [tmp_path / "scripts"])
    info.update({
        "script_dir": "psykal",
        "rules": [{
            "script": "global.py",
            "params": {
                "offload": True,
                "write_dependencies": True,
                "unchanged": "default",
            },
            "files": [
                {"\\*": {"offload": False}},
                {"test4.f90": {"write_dependencies": False}},
                {"test4.f90": {"unchanged": "overridden"}},
            ],
        }],
    })

    assert info.get_script(Path("other.f90"), tmp_path) == (
        script_path,
        {
            "offload": False,
            "write_dependencies": True,
            "unchanged": "default",
        },
    )
    assert info.get_script(Path("test4.f90"), tmp_path) == (
        script_path,
        {
            "offload": True,
            "write_dependencies": True,
            "unchanged": "overridden",
        },
    )


def test_psyclone_control_template(tmp_path, monkeypatch):
    """
    Test handling of templates.
    """
    yaml_content_1 = """
phases:
  - dsl
dsl:
  comment: "PSyclone DSL Phase"
  api: lfric
  script_dir: ${site}_${platform}/psykal
  rules:
    - script: global.py
      files: \\*
    - file_specific:
        files: \\*
"""
    monkeypatch.setenv("site", "SITE")
    monkeypatch.setenv("platform", "PLATFORM")
    yaml_file_1 = tmp_path / "psyclone_info.yaml"
    yaml_file_1.write_text(yaml_content_1, encoding="utf-8")

    script_root = tmp_path / "scripts"

    # Create a script (since it will be checked if the script exists)
    global_path = script_root / "SITE_PLATFORM" / "psykal" / "global.py"
    global_path.parent.mkdir(parents=True, exist_ok=True)
    global_path.write_text("PSyclone script\n")
    file_specific_path = script_root / "SITE_PLATFORM" / "psykal" / "file.py"
    file_specific_path.parent.mkdir(parents=True, exist_ok=True)
    file_specific_path.write_text("PSyclone script\n")

    pc = PsycloneControl(script_paths=[script_root])
    # Read file
    pc.read(yaml_file_1)

    # Check expected behaviour
    info = pc.get_info("dsl")
    assert info._relative_script_dir == "SITE_PLATFORM/psykal"
    assert info.opt_paths == [script_root / "SITE_PLATFORM" / "psykal"]

    # Test that we get the expected global file:
    script = info.get_script(Path("any_file.f90"), tmp_path / "src")
    assert script == (global_path, {})
    script = info.get_script(tmp_path / "src" / "file.f90",
                             tmp_path / "src")
    assert script == (file_specific_path, {})


def test_rule_rejects_undeclared_file_parameter():
    """
    Check that file-specific parameters must be declared in 'params'.
    """
    info = {"params": {"offload": True},
            "files": ["*", {"test3.f90": {"offloadX": False}}]}
    with pytest.raises(ValueError) as err:
        PsycloneRule("global.py", info)
    assert ("Rule 'global.py': file 'test3.f90' specifies parameter(s) "
            "['offloadX'] which are not listed" in str(err.value))
    # A declared parameter is accepted.
    info["files"][1] = {"test3.f90": {"offload": False}}
    PsycloneRule("global.py", info)


def test_repeated_script_inherits_first_defaults(tmp_path):
    """A repeated script takes its defaults from the first instance, and
    its own params only apply to the files it lists."""
    script_dir = tmp_path / "scripts" / "psykal"
    script_dir.mkdir(parents=True)
    script_path = script_dir / "global.py"
    script_path.touch()
    control = tmp_path / "control.yaml"
    control.write_text("""
phases:
  - dsl
dsl:
  script_dir: psykal
  rules:
    - script: global.py
      params:
        offload: True
        write_dependencies: True
      files:
        - "*"
    - script: global.py
      params:
        offload: False
      files: test4.f90 test5.f90
""", encoding="utf-8")
    pc = PsycloneControl(script_paths=[tmp_path / "scripts"])
    pc.read(control)
    phase = pc.get_info("dsl")
    assert phase.get_script(Path("other.f90"), tmp_path) == (
        script_path, {"offload": True, "write_dependencies": True})
    assert phase.get_script(Path("test4.f90"), tmp_path) == (
        script_path, {"offload": False, "write_dependencies": True})
    # Both instances survive writing the information back as yaml.
    parsed = yaml.safe_load(pc.to_yaml())
    assert [r["script"] for r in parsed["dsl"]["rules"]] == ["global.py"] * 2

    # A parameter not listed in the first instance is rejected.
    first = PsycloneRule("global.py", {"params": {"offload": True},
                                       "files": "*"})
    with pytest.raises(ValueError) as err:
        PsycloneRule("global.py", {"params": {"other": 1}, "files": "a.f90"},
                     first)
    assert "not listed in the first instance" in str(err.value)


def test_invalid_rules_rejected():
    """Check that malformed rules or entries outside 'rules' are errors."""
    info = PsyclonePhase("dsl", [Path()])
    with pytest.raises(ValueError, match="Unknown entry 'global.py'"):
        info.update({"global.py": {"files": "*"}})
    with pytest.raises(ValueError, match="expected a mapping"):
        info.update({"rules": ["global.py"]})
    with pytest.raises(ValueError, match="must either have a 'script'"):
        info.update({"rules": [{"global.py": {"files": "*"}}]})


def test_phase_output_template(tmp_path):
    """Check the evaluation of the output_template of a phase."""
    src = tmp_path / "src"
    out = tmp_path / "out"
    source_file = src / "sub" / "test.f90"
    info = PsyclonePhase("dsl", [Path()])

    # The default keeps the relative path and the name.
    assert info.output_template == "{rel_path}/{name}"
    assert info.get_output_path(source_file, src, out) == (
        out / "sub" / "test.f90")
    # A file in the root of the input directory.
    assert info.get_output_path(src / "a.f90", src, out) == out / "a.f90"

    info.update({"output_template": "{name}"})
    assert info.get_output_path(source_file, src, out) == out / "test.f90"

    info.update({"output_template":
                 "{rel_path}/{stem}.psyclonified{suffix}"})
    assert info.get_output_path(source_file, src, out) == (
        out / "sub" / "test.psyclonified.f90")
    assert yaml.safe_load(yaml.dump(info.get_yaml_dict()))[
        "output_template"] == "{rel_path}/{stem}.psyclonified{suffix}"

    info.update({"output_template": "{unknown}/{name}"})
    with pytest.raises(ValueError) as err:
        info.get_output_path(source_file, src, out)
    assert "Invalid output_template" in str(err.value)

    info.update({"output_template": "../{name}"})
    with pytest.raises(ValueError) as err:
        info.get_output_path(source_file, src, out)
    assert "outside of the output path" in str(err.value)
