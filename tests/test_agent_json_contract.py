"""Agent JSON contract tests for the agent-json capability (#36).

These tests pin the machine-readable JSON shape an external agent (Claude
Code, Codex, OpenQC) consumes from the three VASP-LSP agent CLIs:

- ``vasp-lsp-check``      -> PLAN24 diagnostics JSON
- ``vasp-lsp-explain``    -> runtime-log diagnostics JSON *and* rule metadata JSON
- ``vasp-lsp-tool rules`` -> full rule catalog export

The fixtures live in ``tests/fixtures/agent_json/`` and the golden
assertions live in ``tests/fixtures/agent_json/agent_json.json``. The
tests assert stable top-level fields, that diagnostics carry
``id``/``severity``/``range``, that ``explain`` returns rule metadata,
and that the rules export lists the full registered catalog. They run the
real CLI entry points (``check_main``/``explain_main``/``main``) so they
cover the argparse wiring, not just the payload builders.
"""

from __future__ import annotations

import json
from pathlib import Path
from typing import Any

from vasp_lsp.tool import check_main, explain_main, main

FIXTURE_DIR = Path(__file__).parent / "fixtures" / "agent_json"
GOLDEN_PATH = FIXTURE_DIR / "agent_json.json"

VALID_INCAR = FIXTURE_DIR / "valid_INCAR"
INVALID_INCAR = FIXTURE_DIR / "invalid_INCAR"
RUNTIME_LOG = FIXTURE_DIR / "runtime_edddav.log"

SCHEMA_VERSION = "vasp-lsp.plan24.v1"


def _load_golden() -> dict[str, Any]:
    loaded = json.loads(GOLDEN_PATH.read_text(encoding="utf-8"))
    assert isinstance(loaded, dict), f"golden must be a JSON object, got {type(loaded)!r}"
    return loaded


def _run_cli(cli: Any, argv: list[str], capsys: Any) -> dict[str, Any]:
    exit_code = cli(argv)
    captured = capsys.readouterr()
    payload = json.loads(captured.out)
    assert isinstance(payload, dict), f"CLI must emit a JSON object, got {type(payload)!r}"
    return {"exit": exit_code, "payload": payload}


def _assert_diagnostic_shape(item: dict[str, Any]) -> None:
    """Every diagnostic emitted by the agent CLIs must carry the stable fields."""
    for key in ("id", "severity", "message", "source", "range", "blocking"):
        assert key in item, f"diagnostic missing stable field {key!r}: {sorted(item)}"
    rng = item["range"]
    for endpoint in ("start", "end"):
        assert endpoint in rng, f"range missing {endpoint!r}: {rng}"
        for axis in ("line", "character"):
            assert axis in rng[endpoint], f"range.{endpoint} missing {axis!r}"
    assert item["severity"] in {"error", "warning", "information", "hint"}


# ---------------------------------------------------------------------------
# vasp-lsp-check
# ---------------------------------------------------------------------------


def test_vasp_lsp_check_valid_fixture_is_clean(capsys: Any) -> None:
    """``vasp-lsp-check`` on the valid fixture emits a clean, well-formed payload."""
    golden = _load_golden()["check_valid"]
    result = _run_cli(check_main, [str(VALID_INCAR), "--format", "json"], capsys)
    payload = result["payload"]

    # Stable top-level contract.
    assert result["exit"] == 0
    assert payload["schema_version"] == SCHEMA_VERSION
    assert payload["operation"] == "check"
    assert payload["software"] == "vasp"
    assert payload["ok"] is golden["ok"]
    assert payload["source"] == [str(VALID_INCAR)]
    assert "summary" in payload
    assert payload["summary"]["count"] == golden["summary_count"]
    assert payload["diagnostics"] == []

    # --fail-on-blocking must not flip the exit code on a clean payload.
    result_fail = _run_cli(check_main, [str(VALID_INCAR), "--fail-on-blocking"], capsys)
    assert result_fail["exit"] == 0


def test_vasp_lsp_check_invalid_fixture_triggers_registered_rule(capsys: Any) -> None:
    """``vasp-lsp-check`` on the invalid fixture emits the expected rule diagnostic."""
    golden = _load_golden()["check_invalid"]
    result = _run_cli(check_main, [str(INVALID_INCAR), "--format", "json"], capsys)
    payload = result["payload"]

    assert result["exit"] == 0  # warnings are non-blocking by default
    assert payload["schema_version"] == SCHEMA_VERSION
    assert payload["operation"] == "check"
    assert payload["ok"] is golden["ok"]  # warning-only -> still ok unless blocking
    assert payload["summary"]["count"] >= 1
    assert payload["summary"]["warnings"] >= 1

    matching = [d for d in payload["diagnostics"] if d["id"] == golden["triggered_rule_id"]]
    assert len(matching) == 1, (
        f"expected exactly one {golden['triggered_rule_id']} diagnostic, "
        f"got ids={[d['id'] for d in payload['diagnostics']]}"
    )
    item = matching[0]
    _assert_diagnostic_shape(item)
    assert item["severity"] == golden["severity"]
    assert item["blocking"] is golden["blocking"]
    assert item["category"] == golden["category"]
    assert item["source"] == golden["source"]
    assert item["source_file"].endswith("invalid_INCAR")
    assert item["range"] == golden["range"]
    assert golden["message_contains"] in item["message"]
    assert any(
        golden["fix_hint_contains"] in action["title"] for action in item["suggested_actions"]
    ), f"suggested_actions missing {golden['fix_hint_contains']!r}: {item['suggested_actions']}"


# ---------------------------------------------------------------------------
# vasp-lsp-explain (runtime logs + rule metadata)
# ---------------------------------------------------------------------------


def test_vasp_lsp_explain_runtime_log_emits_machine_readable_json(capsys: Any) -> None:
    """``vasp-lsp-explain <log>`` returns a stable diagnostics JSON payload."""
    golden = _load_golden()["explain_log"]
    result = _run_cli(explain_main, [str(RUNTIME_LOG), "--format", "json"], capsys)
    payload = result["payload"]

    assert payload["schema_version"] == SCHEMA_VERSION
    assert payload["operation"] == "explain"
    assert payload["software"] == "vasp"
    assert payload["ok"] is golden["ok"]

    matching = [d for d in payload["diagnostics"] if d["id"] == golden["triggered_rule_id"]]
    assert len(matching) == 1, (
        f"expected exactly one {golden['triggered_rule_id']} diagnostic, "
        f"got ids={[d['id'] for d in payload['diagnostics']]}"
    )
    item = matching[0]
    _assert_diagnostic_shape(item)
    assert item["severity"] == golden["severity"]
    assert item["source"] == golden["source"]
    assert item["source_file"].endswith("runtime_edddav.log")
    for related in golden["related_files_include"]:
        assert (
            related in item["related_files"]
        ), f"related_files missing {related!r}: {item['related_files']}"
    assert any(
        golden["suggested_action_contains"] in action["title"]
        for action in item["suggested_actions"]
    ), f"suggested_actions missing {golden['suggested_action_contains']!r}"


def test_vasp_lsp_explain_rule_returns_metadata_json(capsys: Any) -> None:
    """``vasp-lsp-explain <rule>`` returns rule metadata as JSON."""
    golden = _load_golden()["explain_rule"]
    result = _run_cli(explain_main, [golden["rule_id"], "--format", "json"], capsys)
    payload = result["payload"]

    assert result["exit"] == 0
    assert payload["operation"] == golden["operation"]
    assert payload["found"] is golden["found"]
    assert payload["rule"] is not None
    assert payload["rule"]["rule_id"] == golden["rule_id"]
    assert payload["rule"]["severity"] == golden["severity"]
    assert payload["rule"]["source"] == golden["source"]
    assert payload["capabilities"]["operation"] == "rules"
    assert golden["rule_id"] in payload["known_rule_ids"]


def test_vasp_lsp_explain_unknown_rule_returns_stable_not_found(capsys: Any) -> None:
    """An unknown rule id returns ``found: false`` (valid JSON, exit 0)."""
    result = _run_cli(explain_main, ["vasp.does.not_exist", "--format", "json"], capsys)
    payload = result["payload"]

    assert result["exit"] == 0
    assert payload["operation"] == "explain"
    assert payload["found"] is False
    assert payload["rule"] is None
    assert isinstance(payload["known_rule_ids"], list)
    assert payload["known_rule_ids"]  # the catalog is non-empty


def test_vasp_lsp_explain_explicit_rule_flag_works_alongside_logs(
    tmp_path: Path, capsys: Any
) -> None:
    """``--rule`` forces rule-explain mode even for a path-like token."""
    rule_id = "vasp.incar.invalid_tag"
    result = _run_cli(explain_main, [rule_id, "--rule", "--format", "json"], capsys)
    payload = result["payload"]

    assert result["exit"] == 0
    assert payload["operation"] == "explain"
    assert payload["found"] is True
    assert payload["rule"]["rule_id"] == rule_id

    # A genuine log file still takes the log branch even with a single target.
    log = tmp_path / "OUTCAR"
    log.write_text("Error EDDDAV: Call to ZHEGV failed.\n", encoding="utf-8")
    log_result = _run_cli(explain_main, [str(log), "--format", "json"], capsys)
    assert log_result["payload"]["operation"] == "explain"
    assert any(d["id"] == "vasp.runtime.edddav_zhegv" for d in log_result["payload"]["diagnostics"])


# ---------------------------------------------------------------------------
# vasp-lsp-tool rules (catalog export)
# ---------------------------------------------------------------------------


def test_vasp_lsp_tool_rules_exports_full_catalog(capsys: Any) -> None:
    """``vasp-lsp-tool rules`` lists every registered rule with stable fields."""
    golden = _load_golden()["rules_export"]
    result = _run_cli(main, ["rules", "--format", "json"], capsys)
    payload = result["payload"]

    assert result["exit"] == 0
    assert payload["operation"] == golden["operation"]
    assert payload["software"] == "vasp"
    assert payload["diagnostic_engine"] == "1.0"
    assert payload["rule_count"] == golden["rule_count"]
    assert len(payload["rules"]) == golden["rule_count"]

    exported_ids = {rule["rule_id"] for rule in payload["rules"]}
    assert exported_ids == set(golden["registered_rule_ids"])

    # Every exported rule carries the stable manifest fields.
    for rule in payload["rules"]:
        for key in ("rule_id", "software", "severity", "category", "confidence", "source"):
            assert key in rule, f"rule missing stable field {key!r}: {sorted(rule)}"
        assert rule["severity"] in {"error", "warning", "information", "hint"}
        assert rule["software"] == "vasp"
        assert 0.0 <= rule["confidence"] <= 1.0


def test_vasp_lsp_tool_rules_with_rule_id_explains_single_rule(capsys: Any) -> None:
    """``vasp-lsp-tool rules <rule_id>`` returns the same metadata as explain."""
    rule_id = "vasp.parallel.ncore_npar_conflict"
    result = _run_cli(main, ["rules", rule_id, "--format", "json"], capsys)
    payload = result["payload"]

    assert result["exit"] == 0
    assert payload["operation"] == "rules"
    assert payload["found"] is True
    assert payload["rule"]["rule_id"] == rule_id
    assert payload["rule"]["severity"] == "warning"
    assert rule_id in payload["known_rule_ids"]
