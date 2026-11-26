# Delayed3 source snapshot

Repository: <https://github.com/paul33818236/DataMining_Project>

Pinned commit: `f0c887c71b0d3ddb189685ebe8707937b24b71b1`.

This folder retains the five original `r_extension/` modules, their five tests,
the module README, the upstream third-party notice, and small reference result
tables. File origins and SHA-256 hashes are recorded in `provenance.json`.
Vendored source files are unmodified. `VENDOR_NOTES.md` and `provenance.json`
describe this integration snapshot and are not copied upstream source.

The teammate's `.runtime/`, installed package library, datasets, intermediate
predictions, original-author repository copy, and execution logs are excluded.
Statements about those directories in the retained upstream notice describe the
source repository; they do not imply that those components are bundled here.

The integration reuses `refined_costs.R` and `score_refinements.R` directly.
`R/delayed_fast.R` adapts delayed selection to an explicit original/fast backend.
Independent integration tests also evaluate the unchanged upstream function
bodies, including the cost wrapper and delayed recursion, as a reference.

The original SCOTH copyright and MIT notice are preserved in
`THIRD_PARTY_LICENSES.md`, as well as in the existing project0/project5 LICENSE
files. Delayed3 code and reference results are attributed to the repository above.
