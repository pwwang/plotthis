# Property tests for historical fixes in plotthis

These tests encode general invariants restored by past bug-fix commits in `plotthis`.
They use base-R generators with fixed seeds (`set.seed(20261216)`) and run offline without
any new package dependency; shared helpers live in `tests/testthat/helper-property.R`.
Delivered tests are collected from `tests/testthat/test-property_*.R`.

Run the property suite from the worktree root with the repository's R environment:

```bash
/home/pwwang/miniconda3/bin/Rscript --vanilla -e \
  'testthat::test_local(".", filter = "property", reporter = "summary")'
```

`mapping.json` maps each historical fix commit (from `propdata/fixes.json`) to its
property test nodeid or explains why no behavioural test applies (docs/style/metadata/visual
layout only). `MAPPING.md` is generated from `mapping.json` by the parent tooling.
