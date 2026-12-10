for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

# Edit in Graph editor (10 Dec 2026): every Drosophila graph opens as a graph on the Graph page,
# including graphs drawn as panels (body weight by sex, metabolites), never as raw data.

test_that("each Drosophila graph view hands over a valid table that draws", {
  cases <- list(
    list("body_weight", run_droso_weight(droso_extra_example("body_weight")), NULL, "grouped"),
    list("metabolites", run_droso_metabolites(droso_extra_example("metabolites")), NULL, "grouped"),
    list("ymaze", run_droso_ymaze(droso_extra_example("ymaze")), NULL, "column"),
    list("openfield", run_droso_openfield(droso_extra_example("openfield")), NULL, "column"),
    list("bang", run_droso_bang(droso_extra_example("bang")), NULL, "survival"),
    list("eye", run_droso_eye(droso_extra_example("eye_score")), NULL, "contingency"),
    list("climbing", run_droso_climbing(drosophila_example("climbing")), NULL, "grouped"),
    list("cafe", run_droso_cafe(drosophila_example("cafe")), "daily", "grouped"),
    list("cafe", run_droso_cafe(drosophila_example("cafe")), "preference", "grouped"),
    list("tmaze", run_droso_tmaze(drosophila_example("tmaze")), NULL, "column"),
    list("courtship", run_droso_courtship(drosophila_example("courtship"), n_boot = 20), "ci", "grouped"),
    list("courtship", run_droso_courtship(drosophila_example("courtship"), n_boot = 20), "latency", "survival"),
    list("ccrt", run_droso_ccrt(drosophila_example("ccrt")), NULL, "survival"),
    list("dam", run_droso_dam(drosophila_example("dam_ld_dd")), "sleep_profile", "grouped"),
    list("development", run_droso_dev(drosophila_example("development")), "timing", "grouped"),
    list("fecundity", run_droso_fecundity(drosophila_example("fecundity")), "cumulative", "grouped"),
    list("smurf", run_droso_smurf(drosophila_example("smurf")), NULL, "grouped"),
    list("viability", run_droso_viability(drosophila_example("cross_viability")), NULL, "contingency"))
  for (cs in cases) {
    h <- suppressWarnings(droso_handoff(cs[[1]], cs[[2]], cs[[3]]))
    lab <- paste(cs[[1]], cs[[3]] %||% "")
    expect_false(is.null(h), info = lab)
    expect_equal(h$tbl$type, cs[[4]], info = lab)
    expect_length(validate_table(h$tbl), 0)
    p <- suppressWarnings(build_plot(h$tbl, utils::modifyList(default_spec(h$tbl$type), h$spec)))
    expect_true(inherits(p, "ggplot"), info = lab)
  }
  # a graph with no Graph page version says so instead of opening something else
  expect_null(droso_handoff("recomb", run_droso_recomb(drosophila_example("cross_recomb"))))
})

test_that("panel graphs keep their panels and the values the module compared", {
  r <- run_droso_weight(droso_extra_example("body_weight"))
  h <- droso_handoff("body_weight", r)
  expect_true(isTRUE(h$spec$panels))
  expect_equal(sort(h$tbl$data$Value), sort(r$data$Value[is.finite(r$data$Value)]))
  p <- build_plot(h$tbl, utils::modifyList(default_spec("grouped"), h$spec))
  expect_s3_class(p$facet, "FacetWrap")
  # without the option there are no panels, and the script reproduces the split
  p0 <- build_plot(h$tbl, utils::modifyList(default_spec("grouped"), utils::modifyList(h$spec, list(panels = FALSE))))
  expect_false(inherits(p0$facet, "FacetWrap"))
  expect_match(paste(plot_script(h$tbl, utils::modifyList(default_spec("grouped"), h$spec)), collapse = "\n"), "facet_wrap", fixed = TRUE)
})
