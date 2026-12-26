# Tools of the repository

The scripts behind the recipes of the root's [`justfile`](../justfile). Each script's header states what it reads and writes. The tools of the R package alone are in [`r/tools/`](../r/tools).

| Recipe | Script | Checks or does |
|---|---|---|
| `just check-json` | `check-json.py` | R8 uses JSON for its documents alone |
| `just check-host-wording` | `check-host-wording.py` | The Rust core words the messages, and the code of R, Python, and C words no more than its allowance |
| `just check-private-names` | `check-private-names.py` | No tracked file names a private document or a path under a home directory |
| `just check-hosts` | `check-hosts.py` | The hosts pass the conformance corpus, and write the same `.r8d` file of each result table |
| `just check-versions` | `check-versions.sh` | The crates and the R package share a major and minor version |
| `just audit` | `audit.py` | No locked dependency has a published vulnerability, but for those that `advisories-accepted.tsv` lists |
| `just open-version X.Y.Z` | `open-version.sh` | Writes the next version everywhere it is stated |

`json-allow.tsv` and `host-wording-allow.tsv` hold the allowance of each file. The numbers only fall: after a change that lowers one, the recipe with `--lower` writes it. The `test-*.py` files test the checks, and run before them.
