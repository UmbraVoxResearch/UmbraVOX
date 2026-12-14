# SPDX-License-Identifier: MIT
"""Wycheproof vectors for ML-KEM and ML-DSA.

UmbraVOX local patch for UVX-SEC-001 (see contrib/oracles/liboqs-PATCHES.md).
The original version of this file decided every vector from the exit status
and a few stderr strings of the vector programs, so a crash, an abort, a
launch failure or an unrelated error passed as a correct rejection.  The
decision logic now lives in wycheproof_outcome.py: each native run reports a
versioned outcome record and this file only enumerates vectors and turns a
failed verdict into a pytest failure.

Behaviour that changed on purpose:

* a mandatory algorithm (ML-KEM-512/768/1024, ML-DSA-44/65/87) that is not
  enabled in the build FAILS the test; it is no longer skipped;
* every vector of the pinned files is executed; nothing is skipped for
  lacking a field, and no dummy value replaces a missing field;
* explicitly empty messages and contexts are passed as empty strings;
* the decapsulation-only vectors are completion checks, never comparisons;
* private keys are expanded from seeds only through a validated key
  generation whose public key equals the vector group's;
* each native run has a deadline (OQS_WYCHEPROOF_TIMEOUT, default 120 s);
* with WYCHEPROOF_VECTORS_DIR set, the vectors come from that local directory
  (the pinned corpus).  Without it they are fetched from the network, which
  is NOT release evidence and is announced on stderr.

Run from this directory:  python3 -m pytest test_wycheproof_vectors.py
"""

import json
import os
import sys
import warnings
from collections import namedtuple
from urllib.parse import urljoin

import pytest
import helpers

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import wycheproof_outcome as outcome  # noqa: E402 (local module next to this file)

# Pinned corpus revision.  032b56a is the last upstream revision whose vectors
# all carry the semantics this harness documents (UVX-SEC-001 section 12).
WYCHEPROOF_COMMIT = "032b56abd1368843e4def50b4975032ec1ec7ba4"
WYCHE_ROOT = f"https://raw.githubusercontent.com/C2SP/wycheproof/{WYCHEPROOF_COMMIT}/testvectors_v1/"
# Offline, pinned corpus (release evidence).  Unset means: fetch from the
# network, which is flagged as non-evidence.
WYCHEPROOF_VECTORS_DIR = os.environ.get("WYCHEPROOF_VECTORS_DIR")

MlKemParam = namedtuple("MlKemParam", ["pk", "ct"])
# Maps supported ML-KEM algorithms to their respective public key (ek) and ciphertext (c) byte lengths.
ML_KEM_PARAMS = {
    "ML-KEM-512":  MlKemParam(800, 768),
    "ML-KEM-768":  MlKemParam(1184, 1088),
    "ML-KEM-1024": MlKemParam(1568, 1568),
}

MlDsaParam = namedtuple("MlDsaParam", ["pk", "sk"])
# Expanded key lengths of the supported ML-DSA algorithms.
ML_DSA_PARAMS = {
    "ML-DSA-44": MlDsaParam(1312, 2560),
    "ML-DSA-65": MlDsaParam(1952, 4032),
    "ML-DSA-87": MlDsaParam(2592, 4896),
}

# Test hook only: a command prefix substituted for the vector executables
# (wycheproof_outcome_selftest.py).  The assurance gate never sets it.
COMMAND_PREFIX = os.environ.get("OQS_WYCHEPROOF_COMMAND_PREFIX")


def _harness():
    """A wycheproof_outcome configuration for the current build."""

    build_dir = os.path.join(helpers.get_current_build_dir_name(), "tests")
    prefix = COMMAND_PREFIX.split("\n") if COMMAND_PREFIX else None
    # Test hook only (wycheproof_outcome_selftest.py): the environment of the
    # subprocess double.  Nothing is forwarded unless the command prefix is a
    # double, and the assurance gate never sets the prefix.
    extra = None
    if prefix:
        extra = {name: value for name, value in os.environ.items()
                 if name.startswith("OQSVEC_DOUBLE_")}
    # Test hook only (wycheproof_outcome_selftest.py): the environment of the
    # subprocess double.  Nothing is forwarded unless the command prefix is a
    # double, and the assurance gate never sets the prefix.
    extra = None
    if prefix:
        extra = {name: value for name, value in os.environ.items()
                 if name.startswith("OQSVEC_DOUBLE_")}
    # Test hook only (wycheproof_outcome_selftest.py): the environment of the
    # subprocess double.  Nothing is forwarded unless the command prefix is a
    # double, and the assurance gate never sets the prefix.
    extra = None
    if prefix:
        extra = {name: value for name, value in os.environ.items()
                 if name.startswith("OQSVEC_DOUBLE_")}
    return outcome.Config(build_dir=build_dir, command_prefix=prefix, env_extra=extra,
                          label=os.environ.get("OQS_WYCHEPROOF_LABEL", "pytest"),
                          source_revision=os.environ.get("OQS_WYCHEPROOF_SOURCE_REVISION"))


def _load_vector_file(alg_id, suffix):
    """Return the parsed vector file, offline (pinned) or from the network."""

    name = f"{alg_id}_{suffix}.json"
    if WYCHEPROOF_VECTORS_DIR:
        path = os.path.join(WYCHEPROOF_VECTORS_DIR, name)
        try:
            with open(path, "rb") as handle:
                data = json.loads(handle.read().decode("utf-8"))
        except (OSError, ValueError) as error:
            pytest.fail(f"UVX-SEC-001: vector file {path} cannot be read: {error}")
        if not isinstance(data, dict) or not isinstance(data.get("testGroups"), list):
            pytest.fail(f"UVX-SEC-001: vector file {path} holds no test groups")
        return data
    url = urljoin(WYCHE_ROOT, name)
    sys.stderr.write(
        "test_wycheproof_vectors: WARNING: fetching " + url + "\n"
        "test_wycheproof_vectors: WARNING: network-fetched vectors are NOT release evidence; "
        "set WYCHEPROOF_VECTORS_DIR to the pinned corpus\n")
    resp = helpers.cached_requests_get(url)
    resp.raise_for_status()
    return json.loads(resp.content)


def fetch_wycheproof_kem_test_cases(kem_name, suffix, valid_types):
    """
    Loads Wycheproof vectors and returns a list of individual test cases,
    restricted to the groups of `kem_name` whose type is in `valid_types`.
    """
    alg_id = kem_name.lower().replace("ml-kem-", "mlkem_")
    data = _load_vector_file(alg_id, suffix)

    test_cases = []
    for group in data.get("testGroups", []):
        if group["parameterSet"] == kem_name and group["type"] in valid_types:
            test_cases.extend(group["tests"])

    if not test_cases:
        pytest.fail(f"Malformed test data or no matching test groups for {kem_name} in {suffix}")
    return test_cases


def fetch_wycheproof_sig_test_cases(sig_name, suffix, valid_types):
    """
    Loads Wycheproof vectors and returns a list of (group, test_case) tuples,
    restricted to groups whose type is in `valid_types`.
    """
    alg_id = sig_name.lower().replace("ml-dsa-", "mldsa_")
    data = _load_vector_file(alg_id, suffix)

    test_cases = []
    for group in data.get("testGroups", []):
        if group["type"] in valid_types:
            # We return (group, tc) because ML-DSA needs group-level keys
            for tc in group["tests"]:
                test_cases.append((group, tc))

    if not test_cases:
        pytest.fail(f"Malformed test data or no matching test groups for {sig_name} in {suffix}")
    return test_cases


def expand_private_key_from_seed(build_dir, sig_name, seed, expected_pk):
    """
    Expands a 32-byte Wycheproof privateSeed into the expanded ML-DSA private
    key by running `vectors_sig --result-v1 <alg> keyGen <seed>`.

    `build_dir` is the directory holding the vector executables (or a
    wycheproof_outcome.Config).  `expected_pk` is the public key of the vector
    group and is required: before UVX-SEC-001 this function returned the first
    "sk: " line of any run, whatever the exit status.

    The result is used only if the process completed normally, reported a
    successful key generation, printed exactly one sk and one pk line of
    strict hexadecimal of the exact lengths, and the printed public key
    equals `expected_pk`.  Any other outcome raises
    wycheproof_outcome.AssuranceError (code EXPANSION_*).
    """
    config = build_dir if isinstance(build_dir, outcome.Config) else outcome.Config(
        build_dir=build_dir)
    return outcome.expand_private_key(config, sig_name, seed, expected_pk,
                                      f"{sig_name} private key expansion")


def _run_plan(config, program, alg_name, plan, where, deviation=None, deviations=None):
    run = config.run(program, alg_name, plan.op, plan.args, where)
    try:
        outcome.judge(run, alg_name, plan.op, plan.accepts, where)
    except outcome.AssuranceError as error:
        if deviation is not None and outcome.deviation_matches(run, alg_name, plan, deviation):
            # Documented and an open finding.  It is collected and reported at
            # the end of the test, so that every vector is still executed.
            if deviations is not None:
                deviations.append((deviation, where, error))
                return
        pytest.fail(f"TC FAILED: {error}\n  expectation: {plan.detail}\n"
                    f"  evidence: {plan.evidence}\n  command: {' '.join(run.command[:3])}")


def _report_deviations(deviations):
    """A documented deviation is never a pass.  Without an owner decision it
    is an open finding and FAILS the test; one that an owner decision accepts
    (wycheproof_outcome.DEVIATIONS) is reported with its warning."""
    open_findings = [item for item in deviations if item[0].decision is None]
    if open_findings:
        findings = sorted({deviation.finding for deviation, _, _ in open_findings})
        pytest.fail("DEVIATION (documented, open findings, never a pass) %s: %d operation(s); "
                    "first: %s" % (", ".join(findings), len(open_findings), open_findings[0][1]))
    for warning in sorted({deviation.warning for deviation, _, _ in deviations}):
        count = len([item for item in deviations if item[0].warning == warning])
        print(warning)
        warnings.warn("%s (%d accepted deviation(s), not passes)" % (warning, count))


def _plans(planner, *args):
    """The operations planned for one vector.  A vector that cannot be
    classified or lacks a required field FAILS: it is never skipped, padded
    with a dummy value or dropped."""
    try:
        return planner(*args)
    except outcome.AssuranceError as error:
        pytest.fail(f"UVX-SEC-001: vector cannot be executed as specified: {error}")


def _require_algorithm(alg_name, family, enabled):
    """A mandatory algorithm must be enabled; other algorithms keep the
    upstream skip."""

    mandatory = outcome.KEM_PARAMS if family == "kem" else outcome.DSA_PARAMS
    if alg_name not in mandatory:
        if not enabled:
            pytest.skip("Not enabled or supported")
        return None
    if not enabled:
        pytest.fail(f"UVX-SEC-001: mandatory algorithm {alg_name} is disabled in this build")
    config = _harness()
    program = "vectors_kem" if family == "kem" else "vectors_sig"
    seed = outcome.zeros(outcome.KEM_SEED if family == "kem" else outcome.DSA_SEED)
    run = config.run(program, alg_name, "keyGen", [seed], f"{alg_name} availability probe")
    try:
        outcome.judge(run, alg_name, "keyGen", [outcome.COMPLETION],
                      f"{alg_name} availability probe")
    except outcome.AssuranceError as error:
        pytest.fail(f"UVX-SEC-001: mandatory algorithm {alg_name} is not available in this build: "
                    f"{error}")
    return config


@helpers.filtered_test
@pytest.mark.parametrize("kem_name", helpers.available_kems_by_name())
def test_wycheproof_vec_kem_keygen(kem_name):
    config = _require_algorithm(kem_name, "kem", helpers.is_kem_enabled_by_name(kem_name))
    if config is None:
        return
    deviations = []
    for tc in fetch_wycheproof_kem_test_cases(kem_name, "keygen_seed_test", ["MLKEMKeyGen"]):
        where = f"{kem_name} keygen_seed_test tc {tc.get('tcId')}"
        for plan in _plans(outcome.plan_kem_vector, kem_name, "MLKEMKeyGen", tc, where):
            _run_plan(config, "vectors_kem", kem_name, plan, where,
                      outcome.deviation_for(kem_name, "keygen_seed_test", tc), deviations)
    _report_deviations(deviations)


@helpers.filtered_test
@pytest.mark.parametrize("kem_name", helpers.available_kems_by_name())
def test_wycheproof_vec_kem_encaps(kem_name):
    config = _require_algorithm(kem_name, "kem", helpers.is_kem_enabled_by_name(kem_name))
    if config is None:
        return
    deviations = []
    for tc in fetch_wycheproof_kem_test_cases(kem_name, "encaps_test", ["MLKEMEncapsTest"]):
        where = f"{kem_name} encaps_test tc {tc.get('tcId')}"
        for plan in _plans(outcome.plan_kem_vector, kem_name, "MLKEMEncapsTest", tc, where):
            _run_plan(config, "vectors_kem", kem_name, plan, where,
                      outcome.deviation_for(kem_name, "encaps_test", tc), deviations)
    _report_deviations(deviations)


@helpers.filtered_test
@pytest.mark.parametrize("kem_name", helpers.available_kems_by_name())
def test_wycheproof_vec_kem_decaps(kem_name):
    config = _require_algorithm(kem_name, "kem", helpers.is_kem_enabled_by_name(kem_name))
    if config is None:
        return
    deviations = []
    for suffix, group_type in (("test", "MLKEMTest"),
                                ("semi_expanded_decaps_test", "MLKEMDecapsValidationTest")):
        for tc in fetch_wycheproof_kem_test_cases(kem_name, suffix, [group_type]):
            where = f"{kem_name} {suffix} tc {tc.get('tcId')}"
            for plan in _plans(outcome.plan_kem_vector, kem_name, group_type, tc, where):
                _run_plan(config, "vectors_kem", kem_name, plan, where,
                          outcome.deviation_for(kem_name, suffix, tc), deviations)
    _report_deviations(deviations)


@helpers.filtered_test
@pytest.mark.parametrize("sig_name", helpers.available_sigs_by_name())
def test_wycheproof_vec_sig_verify(sig_name):
    config = _require_algorithm(sig_name, "sig", helpers.is_sig_enabled_by_name(sig_name))
    if config is None:
        return
    deviations = []
    for group, tc in fetch_wycheproof_sig_test_cases(sig_name, "verify_test", ["MlDsaVerify"]):
        where = f"{sig_name} verify_test tc {tc.get('tcId')}"
        for plan in _plans(outcome.plan_dsa_verify_vector, sig_name, group, tc, where):
            _run_plan(config, "vectors_sig", sig_name, plan, where,
                      outcome.deviation_for(sig_name, "verify_test", tc), deviations)
    _report_deviations(deviations)


@helpers.filtered_test
@pytest.mark.parametrize("sig_name", helpers.available_sigs_by_name())
def test_wycheproof_vec_sig_sign(sig_name):
    config = _require_algorithm(sig_name, "sig", helpers.is_sig_enabled_by_name(sig_name))
    if config is None:
        return
    deviations = []
    for suffix in ["sign_noseed_test", "sign_seed_test"]:
        expanded = {}
        for group, tc in fetch_wycheproof_sig_test_cases(sig_name, suffix, ["MlDsaSign"]):
            where = f"{sig_name} {suffix} tc {tc.get('tcId')}"
            if suffix == "sign_seed_test":
                seed = outcome.group_field(tc, group, "privateSeed", where, outcome.DSA_SEED)
                expected_pk = outcome.group_field(tc, group, "publicKey", where,
                                                  outcome.DSA_PARAMS[sig_name].pk)
                if seed not in expanded:
                    try:
                        expanded[seed] = expand_private_key_from_seed(config, sig_name, seed,
                                                                      expected_pk)
                    except outcome.AssuranceError as error:
                        pytest.fail(f"TC FAILED: {error}\n  expectation: {where}")
                secret_key = expanded[seed]
            else:
                secret_key = outcome.group_field(tc, group, "privateKey", where)
            for plan in _plans(outcome.plan_dsa_sign_vector, sig_name, group, tc, where, secret_key):
                _run_plan(config, "vectors_sig", sig_name, plan, where,
                          outcome.deviation_for(sig_name, suffix, tc), deviations)
    _report_deviations(deviations)


if __name__ == "__main__":
    pytest.main(sys.argv)
