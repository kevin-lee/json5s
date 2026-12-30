# Test corpora

These files are test data. They are unchanged copies. Do not edit them, and do not let an editor change their line ends.

| Folder | Source | Commit | Licence |
|---|---|---|---|
| `json/test_parsing` | https://github.com/nst/JSONTestSuite, folder `test_parsing` | `1ef36fa01286573e846ac449e8683f8833c5b26a` | MIT, `json/LICENSE` |
| `json5` | https://github.com/json5/json5-tests, all test folders | `ceb24d4080137d70833f86c25659c1331b80a387` | MIT, `json5/LICENSE.md` |

`project/CorporaGenerator.scala` turns the files into Scala values. The expectation of each file is in `Corpora.scala`.

To check that a folder is unchanged, compare its tree hash with the hash of the same folder in the source repository:

```sh
git rev-parse HEAD:modules/conformance/corpora/json/test_parsing
gh api repos/nst/JSONTestSuite/git/trees/1ef36fa01286573e846ac449e8683f8833c5b26a -q '.tree[] | select(.path == "test_parsing") | .sha'
```
