# Stage 1 audit

Full review of org-generate.el and org-generate-tests.el, build and test entry points, workflow, and template examples. Stage 1 findings require independent verification.

No redundant wrapper, dead runtime branch, fixed sleep or generator correctness failure identified. Public functions with no internal callers remain part of the API. Repeated output checks cover distinct preflight and write phases.

The direct Cort suite reports 92 expected checks in each of ten runs. Setup and teardown checks contribute to that count. See baseline.json for timings and the Keg limitation.

## S1 Arithmetic smoke test

`org-generate-tests.el:63-65` (ineffective test)

The simple case checks (+ 2 3) against 5. Once imports succeed, no change in generator behavior can affect the assertion. Verify whether a separate Cort smoke test is intentional.

## S2 Completion names

`org-generate.el:109,445` (duplicated logic)

Candidate lookup and interactive preview independently map car over the template alist and deduplicate it. A shared current-buffer helper could preserve both buffer policies. Check duplicate order and preview hook isolation.

## S3 Repeated license text

`org-generate-tests.el:282-330,376-425` (duplicated fixture)

The include and noweb cases repeat long license bodies in both input and expected output. Preserve independent expected values and the distinct inclusion and interpolation checks when evaluating smaller fixtures.

## S4 Commented feature declaration

`org-generate-tests.el:817` (inactive code)

The commented provide form has no effect. The Makefile loads the test file directly. Check for an intentional example before removing the comment.

## S5 Generated Makefile fails to parse

`sample.org:888-913` (example bug)

With pkg-name and description both demo, org-generate-plan for project/elisp returns a Makefile with eight spaces before keg build. Saving that entry as /tmp/og26840/sample.mk and running make -n -f /tmp/og26840/sample.mk test gives missing separator at line 37 (exit 2). Verify tab preservation in both generation modes.

## S6 Generated test filename mismatch

`sample.org:910,1053` (example bug)

The same plan lists demo-test.el. The generated test recipe loads demo-tests.el. Check that the recipe names an actual generated file.

## S7 Invalid create-root block

`with-export-examples.org:343-348` (example bug)

The let* binding list and outer form are incomplete. The block binds copy-root but references copy-dir. Check that reading the block as Lisp succeeds and that it creates the configured directory.
