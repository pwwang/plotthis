# Property-test mapping for plotthis

- Repo: plotthis
- Branch: property-tests
- Base: origin/master
- Run command: `cd /home/pwwang/github/.r-opt-run/plotthis/prop && /home/pwwang/miniconda3/bin/Rscript --vanilla -e 'testthat::test_local("/home/pwwang/github/.r-opt-run/plotthis/prop", filter="property", reporter="summary", stop_on_failure=FALSE)'`
- Test count: 26
- Pre-fix verification: each test was run in a detached worktree at its primary fix's parent commit (see tests/property/verification.json for the raw outcomes).
- Pre-fix outcomes: {'failed_pre_fix': 12, 'passed_pre_fix': 8, 'errored_pre_fix': 6}

## Per-test invariants

### `tests/testthat/test-property_utils.R::keep_na_and_keep_empty_normalize_to_named_lists`

- Invariant: keep_na and keep_empty normalize scalar values to named lists over the requested unique columns and apply NA/level processing consistently.
- Primary fix: `329981bab8451e3e268143da18aad8ad58214b7b` (fix: update check_keep_na and check_keep_empty functions to return named lists for better handling of NA and empty values)
- Pre-fix commit: `b3d0b70fb9f88f82768ba8ab031502e64f70f681`
- Pre-fix demonstration: confirmed: FAILED at pre-fix b3d0b70fb9
- Related commits: `9eae81625dceaa6b8741bbe219f9aa3529251c73`, `1b8599d1cde8730e18b729bc55511d2c51ec47c7`, `329981bab8451e3e268143da18aad8ad58214b7b`, `2436e0313141672bf17b24d8212a5399312b2091`

### `tests/testthat/test-property_utils.R::continuous_color_scale_has_finite_monotone_limits`

- Invariant: continuous color-scale preparation yields finite monotone 100-point limits and winsorizes data within them for degenerate and outlier inputs.
- Primary fix: `5446e1b055da49933bb048401c04a1b7ce44b95d` (fix(utils): adjust color scale handling for edge cases in prepare_continuous_color_scale)
- Pre-fix commit: `25573ce062637547ea47d433c10a104f93634dff`
- Pre-fix demonstration: not demonstrated: PASSED at pre-fix 25573ce062
- Related commits: `5446e1b055da49933bb048401c04a1b7ce44b95d`, `602dc70c58972073fa18cbe78909336b4a5478d0`, `7b90f1d577fd12b158910d70abb59b38b2f6c660`, `f0fcc25e233e42a238803618d16d45498d0ff5f1`, `dec10724c9f29952f96b8b99f6befa340e24bf15`, `cded6b751e5f7adc0766af038a39b3cff7fd022d`, `8e04705ec52fcba916c7cb70e0bd2404cb5d4b33`

### `tests/testthat/test-property_utils.R::prepare_fgsea_result_normalizes_columns_and_na_values`

- Invariant: prepare_fgsea_result renames fgsea columns, fills missing p.adjust with 1 and NES with 0, and joins leading-edge genes with "/".
- Primary fix: `64ec337f8557be442b7e37fbabbe393ec77edd34` (fix(prepare_fgsea_result): handle NA values in p.adjust and NES columns)
- Pre-fix commit: `cea59dd6c2d27b1318afa5ce416aad908054690c`
- Pre-fix demonstration: confirmed: FAILED at pre-fix cea59dd6c2
- Related commits: `0a5c65d33421a73c76d2a5e205c37d328e812d40`, `64ec337f8557be442b7e37fbabbe393ec77edd34`, `133a9965bc725875e326712d9078950946d21610`

### `tests/testthat/test-property_utils.R::prepare_enrichr_result_preserves_ratios_and_counts`

- Invariant: prepare_enrichr_result preserves input counts/ratios, derives consistent GeneRatio/BgRatio, and renames enrichment columns.
- Primary fix: `fce840669249156fc454a6c73067e46ce659bfa8` (fix: fix calculating GeneRatio and BgRatio in PrepareEnrichrResult)
- Pre-fix commit: `242730566488c6e49ef2dd6b3ee9d7c72dcd18c2`
- Pre-fix demonstration: confirmed: ERRORED at pre-fix 2427305664
- Related commits: `caefc103a180aa9fdef585d9bbd288865086b11b`, `2cb5862e29251c9168d7dec41fb1c6d3846fac04`, `fce840669249156fc454a6c73067e46ce659bfa8`, `242730566488c6e49ef2dd6b3ee9d7c72dcd18c2`

### `tests/testthat/test-property_utils.R::gsea_running_score_is_finite_even_with_zero_ranks`

- Invariant: gsea_running_score returns finite named running enrichment scores even when total hit weights are zero.
- Primary fix: `3a5f485009d5e4c35f7969012fce04f690d7d139` (fix(gsea): handle zero normalization in running enrichment score calculation)
- Pre-fix commit: `17bb9c2bb5bdcbf1b561a050f5f8bb35d620d75d`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 17bb9c2bb5
- Related commits: `3a5f485009d5e4c35f7969012fce04f690d7d139`

### `tests/testthat/test-property_utils.R::facet_plot_supports_two_facet_variables`

- Invariant: facet_plot supports one facet variable as FacetWrap and two facet variables as FacetGrid.
- Primary fix: `1c5aa2114d1c8bfb1af487665bb66f98994f405e` (fix(BoxPlot/ViolinPlot): fix error when facetting by two variables (#11))
- Pre-fix commit: `bee40cbb704f6ce8e47809921a826e4836abb8e4`
- Pre-fix demonstration: not demonstrated: PASSED at pre-fix bee40cbb70
- Related commits: `1c5aa2114d1c8bfb1af487665bb66f98994f405e`, `91ccf2bebc023c7bc08a097d3c10cb0595bd3e63`

### `tests/testthat/test-property_utils.R::combine_plots_preserves_split_by_combined_data`

- Invariant: combine_plots with split_by exposes row-bound sub-plot data tagged by split level with layer-specific data intact.
- Primary fix: `9cc949a7d7ec90699ea2e46e25ccb5d5397c0f49` (fix(combine_plots): refine data handling in combine_plots function for layer-specific data integrity)
- Pre-fix commit: `59aea934cd09c11c4e6a509e4741907e1c027c22`
- Pre-fix demonstration: not demonstrated: PASSED at pre-fix 59aea934cd
- Related commits: `9cc949a7d7ec90699ea2e46e25ccb5d5397c0f49`

### `tests/testthat/test-property_utils.R::combine_plots_dimensions_scale_by_grid_layout`

- Invariant: combine_plots computes combined dimensions as grid rows times max sub-plot height and grid columns times max sub-plot width.
- Primary fix: `a84951a7ccaa63a0d40d191b309b73c8e960316a` (fix: fix dimension calculation when combining plots)
- Pre-fix commit: `ec071738d54acc3b7bdd020acfefc200edaa9231`
- Pre-fix demonstration: confirmed: ERRORED at pre-fix ec071738d5
- Related commits: `67893e984bb4867d0f17acf4e1f35522498ffa06`, `a84951a7ccaa63a0d40d191b309b73c8e960316a`

### `tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure`

- Invariant: heatmap data processing rejects empty data and identical rows_by/columns_by while preserving processed table structure.
- Primary fix: `e0a2864e21e1b7ab9cdfb41012fb909bc6c545f2` (fix(Heatmap): add validation to ensure data is not empty in process_heatmap_data function)
- Pre-fix commit: `2769ffd4d818e8d5aac81a360130a0a509cb2289`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 2769ffd4d8
- Related commits: `2f81cabf5db9b71f86cbd8e99bc6ee8918599470`, `bdeffe50f1c92e66e1528b75547b63e56e29719f`, `e0a2864e21e1b7ab9cdfb41012fb909bc6c545f2`, `6a0f4311fd19bc490f89e87e27a7a784e513e482`, `071a3ecacd4a8ae087191f5a46facc9101c76b98`, `740086355e786200a9c267171eb1e5e670baef66`, `73ca1f0d39732c46530660185e99be7a49b47537`, `1fed7e40e90e694abb79796738f14c542476330a`, `bdeb52e3b46892b9643de5b615048aae06090935`, `ea43f74b35c8c32700eab737bb7e2474ff326ca2`, `db993b1df10a5ba9200fdca840c5f1d6357b214b`, `f085681b6293945abbe5f94fec9f7aa23860fa73`, `bf7a804f6f16c5c35430988e6a5d7168d71d4ab5`, `fccb574c408f5f93f3ed7115202be0786a27750f`, `296728615fe86ac5a327d7336ac0929b9bcd28a8`, `15ce4954730857e7aeb49c2d12adc22d97d9009f`, `71f30f4c7ad6f26d25c471f94273e7f3a32086fd`, `3c13c6dce74f265a714aa5b533c7b577cfcc15c4`, `2046aee3ee214836dc587957c42d7e860731a25c`, `1885016ea43b1f5470b5a844121ec0e84a62fc24`, `92e7962d880218f291a306829aad201b61e4cccf`, `51ad090531804ca1cdbfc676569f0abfdca6c1d8`, `8116b8c222b19dc3bc9c93783c7977591da2ff82`, `3c315c4d1e52eb542488f351a784c75a58b748d5`

### `tests/testthat/test-property_theming.R::palette_this_preserves_named_custom_colors_and_reverses_values`

- Invariant: palette_this preserves custom color-to-label associations and reverses values without changing names or losing custom colors.
- Primary fix: `553e5c3bc006ec4fb14f946d166dbbd8bef735cd` (fix: handle named colors when reversing the color palette in palette_this())
- Pre-fix commit: `7832b87bbe4608df130b0962c1dfbd126c2bb7f4`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 7832b87bbe
- Related commits: `553e5c3bc006ec4fb14f946d166dbbd8bef735cd`, `9b4c9c37e850341740478be70785da322ebbf205`

### `tests/testthat/test-property_theming.R::palette_this_handles_custom_na_color_and_all_na_input`

- Invariant: palette_this assigns the configured custom or default NA color and accepts all-NA continuous input.
- Primary fix: `fdf44ff91593b29b90586cb8ea3e08ac9b8a6cde` (fix: enhance palette_this function to support custom colors and NA handling)
- Pre-fix commit: `e168fb75370f930db44c9ed28d48a10fa6ab53d4`
- Pre-fix demonstration: confirmed: FAILED at pre-fix e168fb7537
- Related commits: `72b588b7da12e3d697ebdda4f997dd4eaeca0a63`, `fdf44ff91593b29b90586cb8ea3e08ac9b8a6cde`, `e168fb75370f930db44c9ed28d48a10fa6ab53d4`, `aadd4fceae6c9a1dd5b78bfdcf648533cc61c9f4`, `e57366eda064b72a3e5145a89f56b6d07693f783`

### `tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons`

- Invariant: BoxPlot returns a valid plot when comparisons are requested on groups with constant values.
- Primary fix: `eb454e68eb7545fa6486406c0f52fa6bb382a0a1` (fix(boxviolinplot): enhance pairwise comparison handling when tests fail)
- Pre-fix commit: `cffd200e459c752dcf8bd2e295f620b13ba484d3`
- Pre-fix demonstration: not demonstrated: PASSED at pre-fix cffd200e45
- Related commits: `9a4f1fe181863a6ebe5ad44487b154833fb26cf3`, `5b49596df90e46deac7005da81d55c01e7597d0f`, `dd77835c89fbbc5d1b29c54e1c248af19b7578c5`, `915b82fecf91036f6d97e57ec3ccb593e8f4a3a2`, `3abae4762a41216af8804019d6826b5803219f36`, `f1a062761b1e3f4270e38854a34e5c11ac205493`, `a0ad354e3a0d2d274b65f64ffaba805fa9c9e2b9`, `9673e9f9d3a81bfaf18a7bdcd8d2962be0e28147`, `0f7a464d6ae0c73be2a806d50c4820c8f13eab44`, `eb454e68eb7545fa6486406c0f52fa6bb382a0a1`, `99cbfcc2753b6bfc581fbd0c29748fa689e8e3cb`, `5a36ec9fa9021e40faaa1247f520f6a35bbbcd79`, `dfba58c8c2926d4bb3e5f5a3d35fdaf05739a9e3`, `d8ac316ed5a4997bbb58e262020a9b28f5f4d9b8`, `bee40cbb704f6ce8e47809921a826e4836abb8e4`, `811a04674d060783cfeeee37bdeb88113151a9bb`, `357c7a7d4199f7fbe6677ff52311e607049cda22`

### `tests/testthat/test-property_theming.R::gsea_summary_plot_handles_all_insignificant_terms`

- Invariant: GSEASummaryPlot builds a valid plot when all terms are below significance cutoff and must render grey/insignificant.
- Primary fix: `3e12833f68d4b42cbe203e370389fbc365d4218e` (fix(GSEASummaryPlot): fix when all terms are insignificant)
- Pre-fix commit: `e16048bd82b92e1135f7edabfc63939d3b0c7299`
- Pre-fix demonstration: confirmed: ERRORED at pre-fix e16048bd82
- Related commits: `2e9c607168b5f2ac192cab0046747dff1c3bd2cd`, `3e12833f68d4b42cbe203e370389fbc365d4218e`, `e8e2070af256d313d556ef9555c099a0dc266e56`

### `tests/testthat/test-property_theming.R::roccurve_cutoffs_computed_for_non_binary_truth_labels`

- Invariant: ROCCurve computes finite cutoff ROC coordinates for non-binary truth labels and stores multiple cutoffs in the cutoffs attribute.
- Primary fix: `5e5a095b923b17acc4ae4626353e3b124e95f828` (fix(ROCCurve): fix cutoffs_at not working when truth_by values are not 0/1.)
- Pre-fix commit: `75500a65751589d6f31e6ec8c53bb99cbef6e675`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 75500a6575
- Related commits: `e9148cd0b3598b63333b8593095935b218cd33e8`, `9d4c46b12db19545e93246463bc4169ac5712c85`, `5e5a095b923b17acc4ae4626353e3b124e95f828`

### `tests/testthat/test-property_theming.R::venn_diagram_formats_prepare_to_venn_plot_data`

- Invariant: Venn input preparation accepts list and long formats and returns equivalent VennPlotData structures.
- Primary fix: `ef4cb61a35d987d718c0bc6269353ac0c6f1521b` (fix(VennDiagram): update 'in_form' parameter to accept multiple data types)
- Pre-fix commit: `9d4c46b12db19545e93246463bc4169ac5712c85`
- Pre-fix demonstration: not demonstrated: PASSED at pre-fix 9d4c46b12d
- Related commits: `ef4cb61a35d987d718c0bc6269353ac0c6f1521b`

### `tests/testthat/test-property_plots.R::split_by_plots_drop_unused_factor_levels`

- Invariant: split_by plotting drops unused factor levels so the number of sub-plots equals the number of present split levels.
- Primary fix: `cb2c22600db0a5e29f7b86756c9dcd1755dbedb6` (fix: apply droplevels to split_by columns in multiple plot functions)
- Pre-fix commit: `555a5285487eab19a04ad3c8603eb60654a54c55`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 555a528548
- Related commits: `23a43832451f67f321ff1ae443bb7327926c4628`, `a51d0e7dc596326c7d7494c4ea8bfb3c9a26dfef`, `d59a7a95008f75b4e78dca23b5de44243e456d52`, `9d7f1f77cb25fa08303e37e8754501e577f52616`, `cb2c22600db0a5e29f7b86756c9dcd1755dbedb6`, `3a34132be859754da3f4282bfa1ce5ffe914efd6`

### `tests/testthat/test-property_plots.R::areaplot_completes_missing_x_group_combinations`

- Invariant: AreaPlot completes missing x-by-group combinations with zero values so stacked areas do not interpolate across gaps.
- Primary fix: `9adfaa91a988bb88425de1620048e6dcc01eb9c9` (fix(AreaPlot): complete missing combinations for x, group_by, and facet_by to prevent interpolation issues)
- Pre-fix commit: `511b4b02f9f37fbae735b74d91ff744b3e96dd73`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 511b4b02f9
- Related commits: `9adfaa91a988bb88425de1620048e6dcc01eb9c9`, `511b4b02f9f37fbae735b74d91ff744b3e96dd73`, `31763c7362c3ae813ba788528c3cce9e278d8816`

### `tests/testthat/test-property_plots.R::dimplot_order_places_na_last_for_high_and_low_top`

- Invariant: DimPlot ordering high-top/low-top places NA group values last and sorts non-NA values in the requested direction.
- Primary fix: `ec976d30181dfc05c5e7878b9a80ea4deb867883` (fix(DimPlot): handle NA values in ordering for high-top and low-top options)
- Pre-fix commit: `cf7b507d49020991c7eee9d59863496acc04c85e`
- Pre-fix demonstration: not demonstrated: PASSED at pre-fix cf7b507d49
- Related commits: `5437599e787e2c5e58946bba1564d1e025515510`, `ec976d30181dfc05c5e7878b9a80ea4deb867883`, `1a78fc8556d3f3cd93912e5544d47f67e13462d4`, `6d02bcecd3f6f5f5ca451b5225f93d9af5610377`

### `tests/testthat/test-property_plots.R::dimplot_highlight_indices_use_provided_rownames`

- Invariant: DimPlot numeric highlight indices select the corresponding rows even when the data carry custom rownames.
- Primary fix: `3f14ca9d34d039a55f99516d30d1ef40941fabf0` (fix(DimPlot): fix when highlight is given as indexes but rownames are provided in data)
- Pre-fix commit: `eeef37fe2cd1a446dee42fac83800d6fd4d44629`
- Pre-fix demonstration: confirmed: ERRORED at pre-fix eeef37fe2c
- Related commits: `9359d3f1d3de28a460d6289cd11ef3df00dc87fc`, `bba9f6c34d8facef2a16023e2cc98bd9d4f82db9`, `3f14ca9d34d039a55f99516d30d1ef40941fabf0`, `5becd2abc42945ffb6ea18913201e6fe3d75b8b2`

### `tests/testthat/test-property_plots.R::barplot_handles_multiple_x_columns_and_default_labels`

- Invariant: BarPlot supports multi-column x concatenation and label=TRUE without an explicit y column.
- Primary fix: `fd825e0602277642ce9e34b8b19ea64f287e98e3` (fix(BarPlot): fix when x has multiple columns)
- Pre-fix commit: `4e81f8a9cabc4bbcf9adf554b98da083afdb29a2`
- Pre-fix demonstration: confirmed: ERRORED at pre-fix 4e81f8a9ca
- Related commits: `fd825e0602277642ce9e34b8b19ea64f287e98e3`, `d823aea869284065e940dd1d9dce9d5ab22d3618`, `38f23a5634e2bbd72babda02ac4068629922a347`, `b3d0b70fb9f88f82768ba8ab031502e64f70f681`, `c997d28a15347de87ac023574dcd38661c48eee8`, `420d11dbac84a1564d338aed7b7898b2b6381369`, `8121781dd5b5f125565a53f374f51b00a837705b`, `f0eb725e44737fae08bbc14674ce34a9a909c7cf`, `a3bbd364912bc5a696c70f6f153a6d496e745ba3`, `5af82da8e0b8e4956aeb4f93355ccdcfa55e6f50`, `fa521d18a003826bd7b8939b885bbe474fbea438`, `6d9de235c514556e66fc03f8304de1b853b5675e`

### `tests/testthat/test-property_plots.R::volcano_highlight_rows_follow_highlight_selection`

- Invariant: VolcanoPlot highlight layer selects exactly the highlighted labels in the supplied highlight order.
- Primary fix: `3b6f95e1e297fcf36187d3b28a701d155a93cecc` (fix(VolcanoPlot): update highlight data selection to use match function for improved accuracy)
- Pre-fix commit: `eb980872336fe6a7a31af856dda671a81b6a179f`
- Pre-fix demonstration: confirmed: FAILED at pre-fix eb98087233
- Related commits: `3b6f95e1e297fcf36187d3b28a701d155a93cecc`, `6efc1d290b8efb314a2e5cded987a9c30efd8e8b`, `0026138fd24cb274d53f66063bb7b2cdcbf4ea25`

### `tests/testthat/test-property_plots.R::volcano_cutoff_lines_use_linewidth_parameter`

- Invariant: VolcanoPlot cutoff guide lines use the linewidth parameters rather than deprecated size.
- Primary fix: `0f42dafc5aba3e209ab7fdf1c7e8b31939192c6f` (fix(volcanoplot): use parameter linewidth for cutoffs instead of deprecated size)
- Pre-fix commit: `077d2f3a2c5d0f0839972513c4aa85a4a45f3ec4`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 077d2f3a2c
- Related commits: `0f42dafc5aba3e209ab7fdf1c7e8b31939192c6f`

### `tests/testthat/test-property_plots.R::jitterplot_handles_group_by_without_dodge_aesthetic_error`

- Invariant: JitterPlot with group_by builds without the position_jitterdodge aesthetic error.
- Primary fix: `e29d1e77b23e74baf6fa880dcbd97ba841c3b730` (fix(JitterPlot): fix `position_jitterdodge()` requires at least one aesthetic to dodge by for ggplot2 v3)
- Pre-fix commit: `915b82fecf91036f6d97e57ec3ccb593e8f4a3a2`
- Pre-fix demonstration: not demonstrated: PASSED at pre-fix 915b82fecf
- Related commits: `e29d1e77b23e74baf6fa880dcbd97ba841c3b730`

### `tests/testthat/test-property_plots.R::corplot_handles_zero_variance_columns`

- Invariant: CorPlot builds a valid ggplot when x or y has zero variance.
- Primary fix: `1f27937b87124d8ece347596fc1ffc1507de836f` (fix(CorPlot): handle when x has zero stard variation (#23))
- Pre-fix commit: `e2b79fe3790df80a2c56c730a67d180294cfd725`
- Pre-fix demonstration: confirmed: ERRORED at pre-fix e2b79fe379
- Related commits: `1f27937b87124d8ece347596fc1ffc1507de836f`

### `tests/testthat/test-property_plots.R::velocity_stream_scales_linewidth_not_size`

- Invariant: VelocityPlot stream plots scale linewidth (not size) using the streamline_width range.
- Primary fix: `786bc8401a188a0803575abb1796b25aaff9c703` (0.14.2-1 (#33))
- Pre-fix commit: `5382432451b56e9c111086b772959b257312aa77`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 5382432451
- Related commits: `786bc8401a188a0803575abb1796b25aaff9c703`, `8ff2b7d85c98852c07c6cd76f5d09401fee309df`

### `tests/testthat/test-property_plots.R::network_handles_multiple_split_by_columns`

- Invariant: Network supports multiple split_by columns, returning one networked sub-plot per present combination and combinable output.
- Primary fix: `e9c503aa303676663cd076da89957663bb4b335e` (fix(Network): fix multiple split_by columns not working)
- Pre-fix commit: `72d302de22efb0e4179214a35bba2c399e31ffa0`
- Pre-fix demonstration: not demonstrated: PASSED at pre-fix 72d302de22
- Related commits: `7613e9b05eeb7d445ad1e70ad80d58e4a6fc06cc`, `e9c503aa303676663cd076da89957663bb4b335e`

## Per-commit mapping

| sha | date | module | subject | test / reason |
|---|---|---|---|---|
| 786bc8401a | 2026-11-08 | R/velocityplot.R | 0.14.2-1 (#33) | tests/testthat/test-property_plots.R::velocity_stream_scales_linewidth_not_size |
| a472e86ee6 | 2026-09-05 | - | fix: update r-ggpubr dependency to require version >1.0.0 (https://github.com/kassambara/ggpubr/pull/752) | unmapped: noncode: conda recipe dependency metadata only |
| 3b6f95e1e2 | 2026-08-23 | R/volcanoplot.R | fix(VolcanoPlot): update highlight data selection to use match function for improved accuracy | tests/testthat/test-property_plots.R::volcano_highlight_rows_follow_highlight_selection |
| 14cc25ec5d | 2026-08-17 | R/heatmap-utils.R | fix(Heatmap): `show_row_names`/`show_column_names` "none" mode now hides the name display and legend when the annotation is user-configured | unmapped: visual annotation name/legend visibility option only |
| 6f1d23b2b8 | 2026-08-15 | R/heatmap.R | fix(Heatmap): center slice titles on their respective slices for improved readability for cell_type = "bars" | unmapped: visual slice-title centering layout only |
| 23a4383245 | 2026-08-13 | R/linkedheatmap.R | fix(LinkedHeatmap): handle multiple split_by values and set default for NULL | tests/testthat/test-property_plots.R::split_by_plots_drop_unused_factor_levels |
| 9eae81625d | 2026-08-12 | R/areaplot.R | fix: correctly clear keep_na and keep_empty for multiple split_by | tests/testthat/test-property_utils.R::keep_na_and_keep_empty_normalize_to_named_lists |
| 7613e9b05e | 2026-08-12 | R/clustreeplot.R | fix: fix links placement for graph-based plots after combining with split_by | tests/testthat/test-property_plots.R::network_handles_multiple_split_by_columns |
| e9c503aa30 | 2026-08-12 | R/network.R | fix(Network): fix multiple split_by columns not working | tests/testthat/test-property_plots.R::network_handles_multiple_split_by_columns |
| 9359d3f1d3 | 2026-07-30 | R/dimplot.R | fix(DimPlot): fix gtable conversion destroys ggplot structure | tests/testthat/test-property_plots.R::dimplot_highlight_indices_use_provided_rownames |
| eefee3e576 | 2026-07-27 | R/densityplot.R | fix(RidgePlot): update x-axis limit to reflect usage of scale_x_continuous | unmapped: RidgePlot axis scale limit adjustment only |
| 9a4f1fe181 | 2026-07-27 | R/boxviolinplot.R | fix(BoxViolinPlotAtomic): handle cases with fewer than 2 levels for comparisons | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| 8491e0a9c6 | 2026-07-08 | R/barplot.R | fix: update documentation for bar and dot plots to use LaTeX syntax for comparisons | unmapped: docs only (roxygen LaTeX comparisons) |
| 5b49596df9 | 2026-07-08 | R/boxviolinplot.R | fix(ViolinPlot): conditionally load ggpubr for pairwise comparisons (kassambara/ggpubr#751) | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| cf9c66c563 | 2026-07-07 | R/linkedheatmap.R | fix(LinkedHeatmap): fix alignment when columnt_title provided for either heatmap | unmapped: visual alignment layout for LinkedHeatmap column titles |
| 48c4e100b8 | 2026-07-02 | R/heatmap.R | fix(heatmap): update row and column title checks to use annotation parameters | unmapped: Heatmap title/annotation metadata check only (layout) |
| 2f81cabf5d | 2026-07-02 | R/heatmap-utils.R | fix(heatmap): fix name annotation error when it has empty levels | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| 5446e1b055 | 2026-07-01 | R/dotplot.R | fix(utils): adjust color scale handling for edge cases in prepare_continuous_color_scale | tests/testthat/test-property_utils.R::continuous_color_scale_has_finite_monotone_limits |
| 602dc70c58 | 2026-06-30 | R/dotplot.R | fix(DotPlot): add warning for single unique value in 'fill_by' after processing | tests/testthat/test-property_utils.R::continuous_color_scale_has_finite_monotone_limits |
| c3b2e7e350 | 2026-06-30 | R/linkedheatmap.R | fix(LinkedHeatmap): fix left_title and right_title for left and right heatmaps | unmapped: visual left/right title layout only |
| 1b8599d1cd | 2026-06-30 | R/dimplot.R | fix: include split_by in keep_na and keep_empty checks for FeatureDimPlot function | tests/testthat/test-property_utils.R::keep_na_and_keep_empty_normalize_to_named_lists |
| 14973a9175 | 2026-06-29 | R/linkedheatmap.R | fix(linkedheatmap): add values_fill parameter to LinkedHeatmap function | unmapped: LinkedHeatmap values_fill parameter styling only |
| bb66dc2d96 | 2026-06-29 | R/heatmap.R | fix(heatmap): streamline grid function calls by removing redundant namespace prefixes | unmapped: refactor/namespace prefix cleanup only |
| 0fd4ea921c | 2026-06-28 | R/linkedheatmap.R | fix(linkedheatmap): simplify legend dimension calculations and remove debug output | unmapped: visual legend dimension layout only |
| fb6dcea736 | 2026-06-28 | R/linkedheatmap.R | fix(linkedheatmap): adjust x-coordinates for link spline to improve visual alignment | unmapped: visual link spline x-coordinate alignment only |
| ec7e1a5253 | 2026-06-26 | R/linkedheatmap.R | fix(linkedheatmap): adjust total width calculation to improve layout accuracy | unmapped: visual total width layout calculation only |
| 30f13f406b | 2026-06-26 | R/linkedheatmap.R | fix(linkedheatmap): adjust default dimensions for better scaling of heatmaps | unmapped: visual default dimension scaling only |
| 7b90f1d577 | 2026-06-22 | R/barplot.R | feat: add color scale quantile/cutoff params to DotPlot, ScatterPlot, BarPlot, SplitBarPlot (#30) | tests/testthat/test-property_utils.R::continuous_color_scale_has_finite_monotone_limits |
| 9cc949a7d7 | 2026-06-21 | R/utils.R | fix(combine_plots): refine data handling in combine_plots function for layer-specific data integrity | tests/testthat/test-property_utils.R::combine_plots_preserves_split_by_combined_data |
| f0fcc25e23 | 2026-06-21 | R/dotplot.R | feat(dotplot): update fill_cutoff parameter to accept string operators and improve documentation (#31) | tests/testthat/test-property_utils.R::continuous_color_scale_has_finite_monotone_limits |
| de8e8f76e1 | 2026-06-21 | R/dotplot.R | feat(dotplot): add border customization options for dots and lollipop bars (#32) | unmapped: DotPlot border styling option only |
| a51d0e7dc5 | 2026-06-20 | R/radarplot.R | fix(radarplot): correct assignment of split_by variable and update combine_plots call | tests/testthat/test-property_plots.R::split_by_plots_drop_unused_factor_levels |
| fcebfadd82 | 2026-06-20 | R/heatmap.R | fix(heatmap): remove return_grob parameter and wrap heatmap with patchwork | unmapped: Heatmap return_grob API removal and patchwork wrapping only |
| d59a7a9500 | 2026-06-20 | R/chordplot.R | fix(chordplot): correct handling of split_by parameter when combining plots | tests/testthat/test-property_plots.R::split_by_plots_drop_unused_factor_levels |
| 30cfaf7668 | 2026-06-08 | R/heatmap-utils.R | fix(heatmap): update annotation handling for block type and improve error messaging | unmapped: Heatmap annotation type validation and error message only |
| 17fc0e42b4 | 2026-06-05 | R/dotplot.R | feat(dotplot): add size_min and size_max parameters for dot size control (#29) | unmapped: DotPlot point size range feature only |
| dc8bd861ba | 2026-06-05 | - | fix(.Rbuildignore): add CLAUDE.md and PDF files to ignore list | unmapped: noncode: .Rbuildignore metadata only |
| bdeffe50f1 | 2026-06-04 | R/heatmap-utils.R | fix(Heatmap): fix continuous annotation order with split_by given | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| 722095b74f | 2026-06-04 | R/heatmap.R | fix(Heatmap): correct annotation type checks from "block" to "label" for consistency | unmapped: Heatmap annotation type check consistency only |
| 59618dfcda | 2026-04-10 | R/heatmap.R | fix(Heatmap): improve handling of annotation names to prevent overlap with legends | unmapped: visual annotation-name/legend overlap layout only |
| fb3a576683 | 2026-04-10 | R/heatmap.R | fix(Heatmap): update cell dimension calculations to use actual matrix dimensions | unmapped: visual cell dimension calculation only |
| e0a2864e21 | 2026-04-09 | R/heatmap.R | fix(Heatmap): add validation to ensure data is not empty in process_heatmap_data function | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| ae8abc9ca2 | 2026-04-04 | R/heatmap.R | fix(Heatmap): resolve annotation name and legend overlap issue in ComplexHeatmap | unmapped: visual annotation-name/legend overlap layout only |
| 3f93b068cb | 2026-03-10 | R/dotplot.R | fix(DotPlot): improve plot dimension calculations and aspect ratio handling | unmapped: DotPlot dimension/aspect-ratio calculation only |
| dd77835c89 | 2026-03-09 | R/boxviolinplot.R | fix(Box/Violin/BeeswarmPlot): update variance check to allow more unique values for comparison | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| bba9f6c34d | 2026-03-09 | R/dimplot.R | fix(DimPlot): disable legend for line width scale in dimension plot when graph is given | tests/testthat/test-property_plots.R::dimplot_highlight_indices_use_provided_rownames |
| 5437599e78 | 2026-03-09 | R/dimplot.R | fix(DimPlot): ensure all levels are included in the legend by keeping empty levels for stat plots | tests/testthat/test-property_plots.R::dimplot_order_places_na_last_for_high_and_low_top |
| 26625dbe0f | 2026-03-09 | R/dimplot.R | fix(DimPlot): hide legend for fill and color scales for marks in dimension plot | unmapped: DimPlot legend suppression styling only |
| 6a0f4311fd | 2026-03-02 | R/heatmap.R | fix(Heatmap): handle empty string cases for row and column name parameters in process_heatmap_data | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| ba91492428 | 2026-02-25 | R/upsetplot.R | fix(UpsetPlot): fix ytrans not working | unmapped: UpsetPlot y-axis transformation plumbing only |
| f8f3403d27 | 2026-02-25 | R/upsetplot.R | fix(UpsetPlot): nudge label position in geom_text_repel for better visibility | unmapped: visual label nudge in UpsetPlot only |
| d7e6a02695 | 2026-02-17 | - | fix(meta): update package version to 0.10.2 and reset build number to 1 | unmapped: noncode: package version metadata only |
| 46be61512e | 2026-02-14 | - | fix(meta): increment build number to 11 | unmapped: noncode: package build number metadata only |
| 071a3ecacd | 2026-02-14 | R/heatmap.R | fix(heatmap): ensure unique values in processed data for heatmap | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| 9d7f1f77cb | 2026-02-12 | R/barplot.R | fix: ensure unique values in for loops for grouping in bar, pie, ring, and trend plots | tests/testthat/test-property_plots.R::split_by_plots_drop_unused_factor_levels |
| e63b452381 | 2026-02-11 | R/radarplot.R | fix(RadarPlot): clarify groups parameter documentation and its implications on keep_empty | unmapped: docs only (RadarPlot groups parameter documentation) |
| 9adfaa91a9 | 2026-02-11 | R/areaplot.R | fix(AreaPlot): complete missing combinations for x, group_by, and facet_by to prevent interpolation issues | tests/testthat/test-property_plots.R::areaplot_completes_missing_x_group_combinations |
| 511b4b02f9 | 2026-02-11 | R/trendplot.R | fix(TrendPlot): complete missing combinations for area layer to prevent interpolation issues | tests/testthat/test-property_plots.R::areaplot_completes_missing_x_group_combinations |
| 740086355e | 2026-02-11 | R/heatmap.R | fix(Heatmap): ensure ordered factors are converted to character for proper processing | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| fd825e0602 | 2026-02-10 | R/barplot.R | fix(BarPlot): fix when x has multiple columns | tests/testthat/test-property_plots.R::barplot_handles_multiple_x_columns_and_default_labels |
| d823aea869 | 2026-02-10 | R/barplot.R | fix(BarPlot): correct conditional assignment for `fill_by` parameter | tests/testthat/test-property_plots.R::barplot_handles_multiple_x_columns_and_default_labels |
| e29d1e77b2 | 2026-02-09 | R/jitterplot.R | fix(JitterPlot): fix `position_jitterdodge()` requires at least one aesthetic to dodge by for ggplot2 v3 | tests/testthat/test-property_plots.R::jitterplot_handles_group_by_without_dodge_aesthetic_error |
| 915b82fecf | 2026-02-09 | R/boxviolinplot.R | fix(BeeswarmPlot):fix highlight not working | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| 3abae4762a | 2026-02-09 | R/boxviolinplot.R | fix(Box/ViolinPlo): hide legends for color, size, and alpha scales for highlighted points | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| 38f23a5634 | 2026-02-09 | R/barplot.R | fix: update BarPlotSingle to conditionally use geom_text for flipped plots and adjust height/width calculations | tests/testthat/test-property_plots.R::barplot_handles_multiple_x_columns_and_default_labels |
| 72b588b7da | 2026-02-06 | R/areaplot.R | fix: update color handling in various plot functions to ensure consistent NA value representation | tests/testthat/test-property_theming.R::palette_this_handles_custom_na_color_and_all_na_input |
| fdf44ff915 | 2026-02-06 | R/theming.R | fix: enhance palette_this function to support custom colors and NA handling | tests/testthat/test-property_theming.R::palette_this_handles_custom_na_color_and_all_na_input |
| e168fb7537 | 2026-02-06 | R/barplot.R | fix: add na.value parameter to scale_fill_manual in BarPlotSingle for consistent NA handling | tests/testthat/test-property_theming.R::palette_this_handles_custom_na_color_and_all_na_input |
| 329981bab8 | 2026-02-06 | R/utils.R | fix: update check_keep_na and check_keep_empty functions to return named lists for better handling of NA and empty values | tests/testthat/test-property_utils.R::keep_na_and_keep_empty_normalize_to_named_lists |
| b3d0b70fb9 | 2026-02-06 | R/barplot.R | fix: update fill_by condition in BarPlotAtomic to handle missing values correctly | tests/testthat/test-property_plots.R::barplot_handles_multiple_x_columns_and_default_labels |
| aadd4fceae | 2026-02-06 | R/lineplot.R | fix: update na.value parameter in scale_color_manual and scale_fill_manual for LinePlot to handle NA values consistently | tests/testthat/test-property_theming.R::palette_this_handles_custom_na_color_and_all_na_input |
| c997d28a15 | 2026-02-06 | R/barplot.R | fix: update breaks and limits parameters in scale_fill_manual for BarPlotSingle to use fill_vals | tests/testthat/test-property_plots.R::barplot_handles_multiple_x_columns_and_default_labels |
| e57366eda0 | 2026-02-06 | R/lineplot.R | fix: add na.value parameter to scale_color_manual and scale_fill_manual in LinePlot to keep na colors consistent | tests/testthat/test-property_theming.R::palette_this_handles_custom_na_color_and_all_na_input |
| 420d11dbac | 2026-02-06 | R/barplot.R | feat: Allow continuous color mapping for BarPlot (#28) | tests/testthat/test-property_plots.R::barplot_handles_multiple_x_columns_and_default_labels |
| 8121781dd5 | 2026-02-06 | R/barplot.R | feat: Allow continuous color mapping for SplitBarPlot (#28) | tests/testthat/test-property_plots.R::barplot_handles_multiple_x_columns_and_default_labels |
| 2436e03131 | 2026-01-27 | R/dimplot.R | fix: make sure keep_empty only works for DimPlot not FeatureDimPlot | tests/testthat/test-property_utils.R::keep_na_and_keep_empty_normalize_to_named_lists |
| cb2c22600d | 2026-01-12 | R/areaplot.R | fix: apply droplevels to split_by columns in multiple plot functions | tests/testthat/test-property_plots.R::split_by_plots_drop_unused_factor_levels |
| 47189f15e8 | 2026-01-08 | R/theming.R | fix(docs): remove outdated link to all available palettes in documentation | unmapped: docs only (palette link in roxygen) |
| e9f62e6e2f | 2026-01-08 | R/theming.R | fix(docs): update link format for all available palettes in palette_this documentation | unmapped: docs only (palette link format in roxygen) |
| 6711fa832a | 2026-01-08 | - | fix(docs): update link to all available color palettes in basic design vignette | unmapped: noncode: docs vignette link only |
| ec976d3018 | 2026-01-07 | R/dimplot.R | fix(DimPlot): handle NA values in ordering for high-top and low-top options | tests/testthat/test-property_plots.R::dimplot_order_places_na_last_for_high_and_low_top |
| 3a34132be8 | 2026-01-07 | R/densityplot.R | fix(RidgePlot): drop unused levels from split_by variable | tests/testthat/test-property_plots.R::split_by_plots_drop_unused_factor_levels |
| f1a062761b | 2026-01-07 | R/boxviolinplot.R | Add beeswarm plot support to BoxPlot and ViolinPlot (#26) | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| a0ad354e3a | 2025-12-10 | R/boxviolinplot.R | fix(boxviolinplot): make sig_labelsize relative to theme base_size | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| c78375b7b8 | 2025-11-29 | R/theming.R | fix(list_fonts): exclude font families without a Regular face | unmapped: font-family filtering depends on system fonts; no stable offline invariant |
| 8ff2b7d85c | 2025-11-25 | R/velocityplot.R | fix(velocityplot): update ggplot2 version check for arrow length handling (#19, #22) | tests/testthat/test-property_plots.R::velocity_stream_scales_linewidth_not_size |
| 37887b9aa6 | 2025-11-25 | R/network.R | fix(network): update ggplot2 version check for link_type_by support (#21) | unmapped: ggplot2 version compatibility check only |
| 9673e9f9d3 | 2025-11-17 | R/boxviolinplot.R | fix(boxviolinplot): skip processing for data frames with less than 2 rows | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| 0f7a464d6a | 2025-11-14 | R/boxviolinplot.R | fix(box/violinplot): comment out error message for group_by comparisons | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| 2e9c607168 | 2025-11-05 | R/gsea.R | fix(GSEASummaryPlot): remove debug print statement | tests/testthat/test-property_theming.R::gsea_summary_plot_handles_all_insignificant_terms |
| 0a5c65d334 | 2025-10-28 | R/gsea.R | fix(prepare_fgsea_result): correct NES NA handling and add print statement | tests/testthat/test-property_utils.R::prepare_fgsea_result_normalizes_columns_and_na_values |
| 64ec337f85 | 2025-10-21 | R/gsea.R | fix(prepare_fgsea_result): handle NA values in p.adjust and NES columns | tests/testthat/test-property_utils.R::prepare_fgsea_result_normalizes_columns_and_na_values |
| 73ca1f0d39 | 2025-10-12 | R/heatmap.R | fix(heatmap): fix default dot size data for flipped plot | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| 1fed7e40e9 | 2025-10-12 | R/heatmap.R | fix(heatmap): optimize data grouping and processing for dot_size | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| bdeb52e3b4 | 2025-10-11 | R/heatmap.R | fix(heatmap): ensure grouping retains all levels | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| 0f42dafc5a | 2025-10-11 | R/volcanoplot.R | fix(volcanoplot): use parameter linewidth for cutoffs instead of deprecated size | tests/testthat/test-property_plots.R::volcano_cutoff_lines_use_linewidth_parameter |
| ea43f74b35 | 2025-10-11 | R/heatmap.R | fix(heatmap): preserve the column/row order if given as factor in long form | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| 26fa9b5475 | 2025-10-09 | R/heatmap.R | fix(heatmap): prevent double printing in pkgdown with return_grob flag | unmapped: printing/return_grob behavior for pkgdown only |
| 665c076298 | 2025-10-09 | R/heatmap.R | fix(heatmap): update viewport handling for pie and boxviolin layers | unmapped: visual grob viewport handling for pie/boxviolin layers only |
| eb454e68eb | 2025-10-08 | R/boxviolinplot.R | fix(boxviolinplot): enhance pairwise comparison handling when tests fail | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| cffd200e45 | 2025-10-08 | R/heatmap.R | fix(heatmap): prevent double printing in pkgdown with ggplot2 >= 4 | unmapped: printing/return_grob behavior for ggplot2 v4 only |
| 8a7128956a | 2025-10-08 | R/radarplot.R | feat(RadarPlot/SpiderPlot): add background color and transparency options and fix radial grid lines across y=0 | unmapped: visual background color/alpha and radial grid styling only |
| f0eb725e44 | 2025-10-07 | R/barplot.R | fix(barplot): correct label positioning and scaling in BarPlotGrouped | tests/testthat/test-property_plots.R::barplot_handles_multiple_x_columns_and_default_labels |
| dec10724c9 | 2025-09-24 | R/dotplot.R | fix(dotplot): update color handling in DotPlotAtomic function due to ggplot2 v4 | tests/testthat/test-property_utils.R::continuous_color_scale_has_finite_monotone_limits |
| 1fbea49220 | 2025-09-15 | R/heatmap.R | fix(Heatmap): update return_grob logic for ggplot2 v4 compatibility | unmapped: printing/return_grob behavior for ggplot2 v4 only |
| a3bbd36491 | 2025-09-15 | R/barplot.R | fix(BarPlot): adjust label_nudge parameter for bar plot functions | tests/testthat/test-property_plots.R::barplot_handles_multiple_x_columns_and_default_labels |
| 64d8febc98 | 2025-09-07 | R/heatmap.R | fix(Heatmap): update return_grob logic to adopt ggplot2 v4 (#20) | unmapped: printing/return_grob behavior for ggplot2 v4 only |
| 1f27937b87 | 2025-08-29 | R/corplot.R | fix(CorPlot): handle when x has zero stard variation (#23) | tests/testthat/test-property_plots.R::corplot_handles_zero_variance_columns |
| 3a5f485009 | 2025-08-22 | R/gsea.R | fix(gsea): handle zero normalization in running enrichment score calculation | tests/testthat/test-property_utils.R::gsea_running_score_is_finite_even_with_zero_ranks |
| db993b1df1 | 2025-08-06 | R/heatmap.R | fix(heatmap): ensure grouping retains all levels in pie chart data | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| 99cbfcc275 | 2025-08-04 | R/boxviolinplot.R | fix(BoxPlot/ViolinPlot): fix comparisons when there is only one group in a `x` | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| 5a36ec9fa9 | 2025-08-04 | R/boxviolinplot.R | fix(BoxPlot/ViolinPlot): fix sort_x not working as expected (#12) | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| dfba58c8c2 | 2025-08-04 | R/boxviolinplot.R | fix(BoxPlot/ViolinPlot): fix when failure of some tests causing all failure of tests at x | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| 419af4ff9d | 2025-08-04 | - | chore: remove names of palettes (#13) | unmapped: noncode: palette names removal docs only |
| d8ac316ed5 | 2025-08-04 | R/boxviolinplot.R | fix(BoxPlot/ViolinPlot): default jitter_height to 0 to avoid misleading y values of data points (#14) | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| 1c5aa2114d | 2025-08-04 | R/utils.R | fix(BoxPlot/ViolinPlot): fix error when facetting by two variables (#11) | tests/testthat/test-property_utils.R::facet_plot_supports_two_facet_variables |
| bee40cbb70 | 2025-08-04 | R/boxviolinplot.R | fix(BoxPlot/ViolinPlot): fix error when y_max is given as `qXX` (#10) | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| f085681b62 | 2025-07-25 | R/heatmap.R | fix(heatmap): correct factor levels assignment for rows in process_heatmap_data | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| 495c50f228 | 2025-07-18 | R/theming.R | fix(docs): update link to all available palettes in documentation | unmapped: docs only (palette link in roxygen) |
| bf7a804f6f | 2025-07-03 | R/heatmap.R | fix(Heatmap): respect the order by the levels of rows_by, columns_by, rows_split_by and columns_split_by | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| fccb574c40 | 2025-07-03 | R/heatmap.R | fix(Heatmap): fix handling of identical rows_name and columns_name | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| 296728615f | 2025-07-03 | R/heatmap.R | fix(Heatmap): prevent error when rows_by and columns_by are identical and not NULL | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| fdf365497f | 2025-07-03 | R/heatmap.R | fix(Heatmap): fix flipping with splits | unmapped: visual flip layout with splits only |
| 15ce495473 | 2025-07-02 | R/heatmap.R | fix(Heatmap): ensure group_by retains all levels with .drop = FALSE | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| 71f30f4c7a | 2025-07-02 | R/heatmap.R | fix(Heatmap): allow identical rows_name and columns_name | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| 811a04674d | 2025-06-30 | R/boxviolinplot.R | fix(Box/ViolinPlot): fix trend_color not working without group_by | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| 1a78fc8556 | 2025-06-26 | R/dimplot.R | feat(DimPlot/FeatureDimPlot): add order parameter to control point ordering in plots (pwwang/scplotter#29) | tests/testthat/test-property_plots.R::dimplot_order_places_na_last_for_high_and_low_top |
| 3f14ca9d34 | 2025-06-24 | R/dimplot.R | fix(DimPlot): fix when highlight is given as indexes but rownames are provided in data | tests/testthat/test-property_plots.R::dimplot_highlight_indices_use_provided_rownames |
| 10ca451b39 | 2025-06-16 | R/spatialplot.R | style(SpatShapesPlot): fix argument list for generic function | unmapped: SpatShapesPlot S3 generic argument-list style fix only |
| de0e69d96f | 2025-06-14 | R/spatialplot.R | fix(SpatPointsPlot): fix scale when rasterized when shape has border | unmapped: visual raster border scaling only |
| 4c2f279288 | 2025-05-31 | R/spatialplot.R | fix(spatialplot): fix border_alpha not working | unmapped: visual border alpha styling only |
| 5becd2abc4 | 2025-05-23 | R/dimplot.R | fix(dimplot): force label to TRUE when label_repel or label_insitu is TRUE | tests/testthat/test-property_plots.R::dimplot_highlight_indices_use_provided_rownames |
| e9148cd0b3 | 2025-05-22 | R/roccurve.R | fix(ROCCurve): show multiple cutoffs if detected and attach cutoffs info as an attribute of plot | tests/testthat/test-property_theming.R::roccurve_cutoffs_computed_for_non_binary_truth_labels |
| 098ee7c799 | 2025-05-20 | R/heatmap.R | fix(Heatmap): fix row_names_max_width not working when plot is flipped | unmapped: visual row-name max width when flipped only |
| 491d92a768 | 2025-05-19 | R/heatmap.R | fix(Heatmap): set default max width for row names if not specified in case row names are too long | unmapped: visual default row-name max width layout only |
| 133a9965bc | 2025-05-17 | R/gsea.R | fix(prepare_fgsea_result): handle leadingEdge as character | tests/testthat/test-property_utils.R::prepare_fgsea_result_normalizes_columns_and_na_values |
| ef4cb61a35 | 2025-05-16 | R/venndiagram.R | fix(VennDiagram): update 'in_form' parameter to accept multiple data types | tests/testthat/test-property_theming.R::venn_diagram_formats_prepare_to_venn_plot_data |
| 9d4c46b12d | 2025-05-14 | R/roccurve.R | fix(ROCCurve): fix error when multiple cutoff points detected by given cutoffs_at methods | tests/testthat/test-property_theming.R::roccurve_cutoffs_computed_for_non_binary_truth_labels |
| 3e12833f68 | 2025-05-14 | R/gsea.R | fix(GSEASummaryPlot): fix when all terms are insignificant | tests/testthat/test-property_theming.R::gsea_summary_plot_handles_all_insignificant_terms |
| e8e2070af2 | 2025-05-14 | R/gsea.R | fix(GSEASummaryPlot): fix the order of the rows of the plot to align with fgsea table plot | tests/testthat/test-property_theming.R::gsea_summary_plot_handles_all_insignificant_terms |
| d8b6f9c358 | 2025-04-18 | R/scatterplot.R | fix(ScatterPlot): adjust legend display logic for border and fill colors | unmapped: visual ScatterPlot legend styling only |
| caefc103a1 | 2025-04-14 | R/enrich.R | fix(EnrichMap): ensure geneID is unlisted for accurate weight calculation in edges | tests/testthat/test-property_utils.R::prepare_enrichr_result_preserves_ratios_and_counts |
| 357c7a7d41 | 2025-04-12 | R/boxviolinplot.R | fix(BoxViolinPlotAtomic): enforce 'sig_label' constraints for multiple group comparisons | tests/testthat/test-property_theming.R::boxviolin_plot_handles_constant_group_comparisons |
| 3c13c6dce7 | 2025-04-11 | R/heatmap.R | fix(Heatmap): allow irregular characters in `name` argument | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| 2ceb6ed547 | 2025-04-07 | R/densityplot.R | fix(DensityPlot): fix unnecessary message about binwidth | unmapped: suppress informational DensityPlot binwidth message only |
| 203c2ea85e | 2025-04-07 | R/heatmap.R | fix(heatmap): fix colors for series annotations | unmapped: visual Heatmap series annotation colors only |
| caee243810 | 2025-04-07 | R/heatmap.R | fix: fix r-check when _R_CHECK_DEPENDS_ONLY_ is true | unmapped: R CMD check DEPENDS_ONLY namespace import fix only |
| 4b349aae4f | 2025-04-07 | R/heatmap.R | fix(heatmap): ensure palette colors are passed as a list in plotting functions | unmapped: visual Heatmap series palette color list conversion only |
| b0d2eb6a22 | 2025-04-05 | R/heatmap.R | fix: fix r-check when _R_CHECK_DEPENDS_ONLY_ is true | unmapped: R CMD check DEPENDS_ONLY namespace import fix only |
| 5af82da8e0 | 2025-04-02 | R/barplot.R | fix(BarPlot): fix label not working when y is not specified | tests/testthat/test-property_plots.R::barplot_handles_multiple_x_columns_and_default_labels |
| 553e5c3bc0 | 2025-04-01 | R/theming.R | fix: handle named colors when reversing the color palette in palette_this() | tests/testthat/test-property_theming.R::palette_this_preserves_named_custom_colors_and_reverses_values |
| fe60cfafb7 | 2025-03-31 | R/heatmap.R | fix(heatmap): fix error when legend.position is set to 'none' | unmapped: Heatmap legend.position=none rendering fix only |
| 2046aee3ee | 2025-03-31 | R/heatmap.R | fix(heatmap): ensure 'columns_by' is factorized before split | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| 5e5a095b92 | 2025-03-15 | R/roccurve.R | fix(ROCCurve): fix cutoffs_at not working when truth_by values are not 0/1. | tests/testthat/test-property_theming.R::roccurve_cutoffs_computed_for_non_binary_truth_labels |
| acf5dad1d3 | 2025-01-13 | R/heatmap.R | fix: fix wrong position of labels of Heatmap with cell_type = "label" | unmapped: visual Heatmap label cell positioning only |
| 185da6a210 | 2025-01-11 | R/sankeyplot.R | fix: improve links guide handling in SankeyPlot for better color differentiation | unmapped: visual SankeyPlot links guide handling only |
| 0b9ad4d26e | 2024-12-30 | R/piechart.R | fix: fix wrong labels for faceted pie chart | unmapped: PieChart faceted label rendering/positioning only |
| 9b4c9c37e8 | 2024-11-21 | R/theming.R | feat: support named palcolor and keep the order (pwwang/scplotter#12) | tests/testthat/test-property_theming.R::palette_this_preserves_named_custom_colors_and_reverses_values |
| 38fc906ca7 | 2024-11-21 | R/lineplot.R | docs: fix multiple palcolor example for `ScatterPlot` | unmapped: docs only (palcolor example) |
| 85b8235941 | 2024-11-21 | R/corplot.R | fix: rename 'add_lines' to 'add_bars' in `CorPairsPlot` (#6) | unmapped: CorPairsPlot parameter rename compatibility only |
| 6efc1d290b | 2024-11-18 | R/volcanoplot.R | fix: fix color_by being a column for VolcanoPlot | tests/testthat/test-property_plots.R::volcano_highlight_rows_follow_highlight_selection |
| aeffa2e1eb | 2024-11-08 | R/heatmap.R | fix: fix creating annotations for Heatmap | unmapped: Heatmap annotation layer construction visual only |
| d4d49c44b2 | 2024-11-07 | - | docs: fix links in README.md | unmapped: noncode: README link documentation only |
| 0026138fd2 | 2024-11-06 | R/volcanoplot.R | fix: fix problem with VolcanoPlot labels (#3) | tests/testthat/test-property_plots.R::volcano_highlight_rows_follow_highlight_selection |
| 2cb5862e29 | 2024-11-02 | R/enrich.R | fix: add Count to data in PrepareEnrichrResult | tests/testthat/test-property_utils.R::prepare_enrichr_result_preserves_ratios_and_counts |
| fce8406692 | 2024-11-02 | R/enrich.R | fix: fix calculating GeneRatio and BgRatio in PrepareEnrichrResult | tests/testthat/test-property_utils.R::prepare_enrichr_result_preserves_ratios_and_counts |
| 2427305664 | 2024-11-02 | R/enrich.R | fix: fix wrong column names in PrepareEnrichrResult | tests/testthat/test-property_utils.R::prepare_enrichr_result_preserves_ratios_and_counts |
| edf125914f | 2024-11-01 | R/utils.R | style: fix cran submission (remove examples for internal functions) | unmapped: style/docs only (CRAN examples for internal functions) |
| df1d01c77a | 2024-10-31 | R/upsetplot.R | fix: fix #2 for UpsetPlot | unmapped: UpsetPlot intersection/legend rendering fix only |
| e8fd8fbbac | 2024-10-29 | R/boxviolinplot.R | style: fix cran submission | unmapped: style/CRAN submission cleanup only |
| 1885016ea4 | 2024-10-28 | R/heatmap.R | fix(Heatmap): fix where are NAs in labels | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| faf10f1383 | 2024-10-25 | - | style: fix package title in DESCRIPTION | unmapped: noncode: package title style only |
| 829f5d4b5f | 2024-10-25 | - | style: fix cran submission | unmapped: noncode: CRAN submission style only |
| fb26648b67 | 2024-10-17 | R/network.R | fix: fix extra theme_args not supported by some themes. | unmapped: theme_args extra-argument compatibility only |
| fa521d18a0 | 2024-10-17 | R/dotplot.R | fix: fix when x or y has multiple columns for DotPlot family | tests/testthat/test-property_plots.R::barplot_handles_multiple_x_columns_and_default_labels |
| 77c6fdd91f | 2024-10-17 | R/sankeyplot.R | fix: fix duplicate levels in nodes_by for SankeyPlot | unmapped: SankeyPlot duplicate node level deduplication visual only |
| 92e7962d88 | 2024-10-16 | R/heatmap.R | fix: fix error when multiple split_by columns are provided | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| e74307b12c | 2024-10-16 | R/dimplot.R | style: fix arrow not imported in DimPlot | unmapped: style/NAMESPACE arrow import only |
| 51ad090531 | 2024-10-14 | R/heatmap.R | fix: fix item order for row annotation | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| 8116b8c222 | 2024-10-14 | R/heatmap.R | fix: fix columns_name not availabe for Heatmap | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| f212727bbf | 2024-10-13 | R/barplot.R | style: fix R CMD check issues | unmapped: style/R CMD check issues only |
| 93c770f27a | 2024-10-11 | R/scatterplot.R | fix: fix duplicated colorbar in ScatterPlot | unmapped: visual ScatterPlot colorbar duplication styling only |
| 6d9de235c5 | 2024-10-08 | R/barplot.R | fix: fix facet_scales not found in BarPlot | tests/testthat/test-property_plots.R::barplot_handles_multiple_x_columns_and_default_labels |
| 6d02bcecd3 | 2024-10-04 | R/dimplot.R | fix: fix plotting NA values in DimPlot | tests/testthat/test-property_plots.R::dimplot_order_places_na_last_for_high_and_low_top |
| 3c315c4d1e | 2024-10-01 | R/heatmap.R | fix: fix frac calculation when multiple columns_by are given | tests/testthat/test-property_utils.R::heatmap_data_processing_validates_and_preserves_structure |
| cded6b751e | 2024-10-01 | R/dimplot.R | fix: improve cutoff calculation in DimPlot and Heatmap | tests/testthat/test-property_utils.R::continuous_color_scale_has_finite_monotone_limits |
| 8e04705ec5 | 2024-09-30 | R/dimplot.R | fix: improve cutoff calculation in DimPlot | tests/testthat/test-property_utils.R::continuous_color_scale_has_finite_monotone_limits |
| 31763c7362 | 2024-09-29 | R/areaplot.R | fix: fix group_by argument being overwritten by dplyr::group_by | tests/testthat/test-property_plots.R::areaplot_completes_missing_x_group_combinations |
| bcd48cad96 | 2024-09-29 | R/densityplot.R | fix: fix hjust and vjust for RidgePlot | unmapped: visual RidgePlot axis text hjust/vjust only |
| 91ccf2bebc | 2024-09-29 | R/barplot.R | fix: fix facet scales free not working | tests/testthat/test-property_utils.R::facet_plot_supports_two_facet_variables |
| 67893e984b | 2024-09-28 | R/areaplot.R | enh: recalculate the width/height for faceted plots taking merged legends into account; fix legend without colors when keep_empty is TRUE for empty values | tests/testthat/test-property_utils.R::combine_plots_dimensions_scale_by_grid_layout |
| ac8c61d14c | 2024-09-25 | R/upsetplot.R | docs: update package description with URLs and bug report link | unmapped: docs only (package description URLs) |
| c84119fa50 | 2024-09-25 | R/sankeyplot.R | fix(SankeyPlot): fix wrong label position | unmapped: visual SankeyPlot label position only |
| a84951a7cc | 2024-09-10 | R/utils.R | fix: fix dimension calculation when combining plots | tests/testthat/test-property_utils.R::combine_plots_dimensions_scale_by_grid_layout |
