# Independent disproof

Reviewed `8bbbdf1e4ee3b5c28a0cfc9816d79d4a528e78ca`. Of seven audit findings, four survived, three were disproved and none were vetoed.

Emacs 30.1, Org 9.7.11 and the five dependency revisions in baseline.json. The unchanged direct Cort run returned 92 expected, zero failures and zero errors. For S5 and S6, run org-generate on project/elisp with pkg-name and description set to demo, fresh temporary roots and org-generate-with-export-as-org set to nil and t. Run make -n test inside each demo.el directory. No Keg execution is needed for the dry run.

Retain every symbol, signature, default and template property in api-surface.before.txt, including public functions without in-tree callers. No child sleep or timeout victim occurs in the reviewed code. No workflow or lock change is warranted.

## Audit findings

### S1 Arithmetic smoke test (survived)

`org-generate-tests.el:63-65`

The only expression under test is (+ 2 3). It uses no project binding. The file already requires Cort and org-generate, and the following onefile cases exercise Cort equality on real generation. The Makefile runs the entire suite and no tracked runner selects simple. This is a redundant scaffold assertion. Keep the imports and generator checks.

### S2 Completion names (disproved)

`org-generate.el:109,445`

The shared map and delete-dups expression is correct. Generate uses the public candidate function in a visiting buffer (106-109, 468). Interactive preview deliberately uses a fresh copy with delayed hooks (397-411, 441-445). Calling candidate there would change that policy. Extracting one expression alone fixes no defect. See the separate parser measurement below.

### S3 Repeated license text (disproved)

`org-generate-tests.el:282-330,376-425`

The include case compares an external file with literal expected text. The noweb case checks deindentation and interpolation of year and shell output into a different copyright line. Paragraph breaks, quotes and final newlines are checked independently. Sharing the expected text with the input weakens that check and shortening the fixture has no demonstrated benefit.

### S4 Commented feature declaration (disproved)

`org-generate-tests.el:817`

The comment exports nothing. It matches the project test skeleton at sample.org:1086 and was present in the original test commit dc851b4. Makefile:43 loads by filename, with no tracked require for this test feature. Deleting a conventional footer comment is cosmetic. Do not activate it either.

### S5 Generated Makefile fails to parse (survived)

`sample.org:888-913`

The Makefile block starts at sample.org:867 and recipe indentation starts at 885. Both generated Makefiles contain eight spaces before keg build. GNU make -n test stops at line 37 with missing separator. A temporary flush-left block with tab recipes passed literal generation but export still produced spaces. A temporary GNU Make .RECIPEPREFIX := > with > on all recipes passed both dry runs. This control assumes GNU Make support.

### S6 Generated test filename mismatch (survived)

`sample.org:910,1053`

Both output directories contain demo-test.el and lack demo-tests.el. With only the recipe prefix corrected in a temporary copy, make -n test prints -l demo-tests.el in both modes. The plural header and footer at 1055 and 1092 agree with the recipe. Align the sample heading at 1053 with them.

### S7 Invalid create-root block (survived)

`with-export-examples.org:343-348`

Reading the extracted Lisp body at lines 345-347 with Emacs read signaled end-of-file before any directory could be created. The binding list is open before unless and the outer form is incomplete. Neither copy-dir use has a binding. The separate block at 373-378 binds it only locally. The call at 355 needs the inherited root to exist before org-generate--root checks it at 358. Verify creation with absent parent directories when correcting this example.

## Additional leads outside the seven audit findings

### Completion parsing survived

The 10wh.md workload returned identical ordered names for all 200 templates. Alternating AB and BA over 12 pairs with GC before each timing gave a 2.551x geometric mean and a 2.396x lower endpoint of the paired 95% log-t interval. The smallest ratio was 2.069x. Names also matched on both Org examples and on duplicate, nested and skipped-level headings. Limit headline parsing to completion in each existing buffer context. Preserve widening, first occurrence order, preview hook isolation and element parsing for public trees, search, ambiguity checks and generation. This measures resident-buffer completion only.

The JSON lists each pair in element, headline order in seconds.

### CI cancellation was disproved as a deterministic saving

The three matrix versions each run make test once. The 15.818 runner-second estimate assumes three avoided local runs. No evidence establishes overlap or hosted savings. Cancellation changes run policy and saves nothing on isolated runs.
