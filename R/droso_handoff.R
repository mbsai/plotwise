# "Edit in Graph editor" for the Drosophila assays: the values behind each module graph as a Plotwise
# table and the Graph page settings that draw the same picture. Shiny-free; tested in
# tests/testthat/test-droso-handoff.R. Returns list(tbl, spec, note) or NULL when the graph has no
# Graph page equivalent (e.g. the actogram); `note` explains any difference to the user.
#
#   key    assay: lifespan is handled in app_drosophila.R; here climbing, cafe, tmaze, courtship, ccrt,
#          body_weight, metabolites, ymaze, openfield, bang, eye, dam, development, fecundity, smurf,
#          viability, recomb
#   r      the assay result (run_droso_*())
#   view   the module's plot view (e.g. "daily", "cumulative", "preference", "latency", "sleep_profile")

dh_wide <- function(v, g) {                       # values by group -> column table (one column per group)
  g <- as.character(g); lv <- unique(g[!is.na(g)])
  cols <- lapply(lv, function(l) v[g == l & is.finite(v)]); mx <- max(lengths(cols), 1L)
  as.data.frame(stats::setNames(lapply(cols, function(x) c(x, rep(NA_real_, mx - length(x)))), lv), check.names = FALSE)
}
dh_column <- function(v, g, y) list(tbl = list(type = "column", paired = FALSE, data = dh_wide(v, g)), spec = list(graph_type = "dot", y_title = y))
# x: first factor (panels, days, ages), g: group, v: value, s: optional subject (vial or fly) for one line each
dh_grouped <- function(x, g, v, y, s = NULL, x_name = "Factor", graph = "grouped_dot", extra = list()) {
  ok <- !is.na(x) & !is.na(g) & is.finite(v)
  d <- data.frame(X = as.character(x[ok]), Group = as.character(g[ok]), Value = v[ok], stringsAsFactors = FALSE)
  if (!is.null(s)) d$Subject <- as.character(s[ok])
  # grouped tables need 2+ values in every cell: drop levels of x where a group has fewer
  tab <- table(d$X, d$Group); keep <- rownames(tab)[apply(tab, 1, min) >= 2]
  d <- d[d$X %in% keep, , drop = FALSE]; if (!nrow(d) || length(unique(d$X)) < 2 || length(unique(d$Group)) < 2) return(NULL)
  names(d)[1] <- x_name
  list(tbl = list(type = "grouped", paired = FALSE, data = d), spec = utils::modifyList(list(graph_type = graph, y_title = y), extra))
}
dh_time <- function(t, g, v, s, y, x_name) dh_grouped(t, g, v, y, s, x_name, graph = "rm_spaghetti", extra = list(rm_numeric_x = TRUE, x_title = x_name))

droso_handoff <- function(key, r, view = NULL) {
  if (is.null(r) || !is.null(r$.err)) return(NULL)
  d <- r$data
  out <- switch(key,
    body_weight = , metabolites = , ymaze = , openfield = {
      y <- r$y_label %||% "Value"
      if (!is.null(d$Facet) && length(unique(d$Facet)) > 1) {
        h <- dh_grouped(d$Facet, d$Group, d$Value, y, x_name = r$facet_name %||% "Panel", extra = list(panels = TRUE))
        if (!is.null(h)) h$note <- "Each panel keeps its own Y axis (Split into panels, under Options for this graph)."
        h
      } else dh_column(d$Value, d$Group, y)
    },
    eye = {
      tb <- table(as.character(d$Group), factor(d$Value, levels = sort(unique(d$Value))))
      m <- as.data.frame.matrix(tb); names(m) <- paste("Score", names(m))
      list(tbl = list(type = "contingency", paired = FALSE, data = cbind(Group = rownames(m), m, stringsAsFactors = FALSE)),
           spec = list(graph_type = "percent_bar", y_title = "Flies (%)"))
    },
    bang = , ccrt = {
      tcol <- if (!is.null(d$time)) d$time else d$Time; ecol <- if (!is.null(d$event)) d$event else d$Event
      list(tbl = list(type = "survival", paired = FALSE, data = data.frame(Time = tcol, Event = ecol, Group = as.character(d$Group), stringsAsFactors = FALSE)),
           spec = list(graph_type = "cum_incidence", km_risk = FALSE))
    },
    tmaze = dh_column(d$PI, d$Group, "Preference index"),
    climbing = {
      vd <- r$vial_data
      dh_time(vd$Age_Days, vd$Group, vd$Value, vd$Vial, "Climbing (% passed)", "Age (days)")
    },
    cafe = switch(view %||% "daily",
      cumulative = dh_time(d$Day, d$Group, d$Cum_uL_per_Fly, d$Vial, "Cumulative intake (\u00b5L per fly)", "Day"),
      preference = if (length(unique(d$Day)) > 1) dh_grouped(d$Day, d$Group, d$Pref_Index, "Preference index", x_name = "Day")
                   else dh_column(d$Pref_Index, d$Group, "Preference index"),
      dh_time(d$Day, d$Group, d$uL_per_Fly, d$Vial, "Intake (\u00b5L per fly per day)", "Day")),
    courtship = if (identical(view, "latency")) {
      list(tbl = list(type = "survival", paired = FALSE,
                      data = data.frame(Time = d$Copulation_Latency, Event = d$Mated, Group = as.character(d$Series), stringsAsFactors = FALSE)),
           spec = list(graph_type = "cum_incidence", km_risk = FALSE))
    } else if (length(unique(d$Training)) > 1) {
      dh_grouped(d$Training, d$Group, d$CI, "Courtship index", x_name = "Training")
    } else dh_column(d$CI, d$Group, "Courtship index"),
    dam = {
      # mean per fly for each hour of the day (Zeitgeber time), one line per fly; the actogram and the
      # periodogram have no Graph page equivalent, so they open as the profile
      val <- if (identical(view, "activity_profile")) d$Counts else d$Sleep_min
      zt <- floor(d$ZT_h)
      a <- stats::aggregate(val ~ zt + Group + Fly_ID, data.frame(val = val, zt = zt, Group = d$Group, Fly_ID = d$Fly_ID), mean)
      h <- dh_time(a$zt, a$Group, a$val, a$Fly_ID, if (identical(view, "activity_profile")) "Activity (counts per bin)" else "Sleep (min per bin)", "ZT (h)")
      if (!is.null(h) && view %in% c("actogram", "periodogram")) h$note <- "The actogram and periodogram have no Graph page version, so the daily profile opened instead."
      h
    },
    development = if (identical(view, "viability")) {
      last <- stats::aggregate(Pct_Ecl ~ Vial + Group, d, max)
      dh_column(last$Pct_Ecl, last$Group, "Eclosed (% of eggs)")
    } else dh_time(d$Hours_AEL, d$Group, d$Pct_Ecl, d$Vial, "Eclosed (% of eggs)", "Hours after egg laying"),
    fecundity = dh_time(d$Day, d$Group, if (identical(view, "cumulative")) d$Cum_Eggs_per_Female else d$Eggs_per_Female, d$Vial,
                        if (identical(view, "cumulative")) "Cumulative eggs per female" else "Eggs per female per day", "Day"),
    smurf = dh_grouped(d$Age_Days, d$Group, 100 * d$Smurf_N / pmax(d$Total_Alive, 1), "Smurf flies (%)", x_name = "Age (days)",
                       graph = "interaction", extra = list(x_title = "Age (days)")),
    viability = {
      s <- r$summary
      list(tbl = list(type = "contingency", paired = FALSE,
                      data = data.frame(Class = s$Class, Observed = round(s$Observed), Expected = round(s$Expected_Count), stringsAsFactors = FALSE, check.names = FALSE)),
           spec = list(graph_type = "grouped_bar", y_title = "Flies"))
    },
    NULL)
  out
}
