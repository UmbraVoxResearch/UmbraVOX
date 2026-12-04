# Gate evidence record (copy per executed gate)

- Work order / acceptance ID:
- Approved decision IDs / scope and applicability (cite record):
- Status: BLOCKED (template; replace only from evidence)
- Source commit / tree digest / clean status:
- Binary, service, configuration and SBOM digest (if applicable):
- Toolchain, extracted primitive/proof and generator hashes, guest seed and image digests:
- Network scope / client and service roles / group epoch fixture (where applicable):
- Original milestone/finding ID (qualified by source and section):
- Exact invocation / flags / platform / network fixture (no live secrets):
- Run ID / start and end / process and guest exit / verdict consistency:
- Test cases executed and actual outcome, including negatives:
- Log and artifact digests / location:
- Known limitation / finding IDs / remediation and retest evidence:
- Reviewer and review date:
- Next action or blocker:

Every selected gate must have actual positive and negative results on exact
candidate or documented applicable review evidence. No skipped/missing test
may be a PASS; no evidence or missing tools = BLOCKED. Do not copy this template
as claimed test results. Never include private keys, live tokens or secrets.
