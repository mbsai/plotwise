# Raw TriKinetics DAM monitor files (DAMSystem3, 42 columns, no header) -> the binned long table that
# run_droso_dam() analyses. Shiny-free; tested in tests/testthat/test-dam-raw.R.
#
# A monitor file has one row per reading interval (usually 1 min) and tab-separated fields:
#   1 index, 2 date ("4 Dec 26"), 3 time, 4 status, 5-9 instrument fields, 10 light sensor (0/1),
#   11-42 counts of channels 1-32.
# The user supplies what the file cannot say: which flies are which condition, when the lights come
# on, which days to analyse and which are constant darkness. The processing conventions (condition
# layout over consecutive channels, light onset defining Zeitgeber time, whole 24-h days only, dead
# flies removed by a daily-count threshold) follow ShinyR-DAM (Cichewicz & Hirsh 2018, ref cichewicz2018);
# the code is Plotwise's own. Sleep is the 5-min immobility definition (Hendricks 2000; Shaw 2000).

DAM_DATE_RE <- "^[0-9]{1,2} [A-Za-z]{3} [0-9]{2,4}$"
DAM_TIME_RE <- "^[0-9]{1,2}:[0-9]{2}:[0-9]{2}$"

# TRUE if the lines look like a DAMSystem3 monitor file (tab-separated, no header, date and time in
# columns 2 and 3, whole-number counts from column 11)
dam_is_monitor_lines <- function(lines, n = 25L) {
  lines <- sub("\r$", "", lines); lines <- lines[nzchar(trimws(lines))]
  if (length(lines) < 5L) return(FALSE)
  p <- strsplit(utils::head(lines, n), "\t", fixed = TRUE)
  all(vapply(p, function(x) length(x) >= 12L && grepl(DAM_DATE_RE, trimws(x[2L])) && grepl(DAM_TIME_RE, trimws(x[3L])) &&
               all(grepl("^[0-9]+$", trimws(x[11L:min(length(x), 42L)]))), TRUE))
}
dam_is_monitor_file <- function(path) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) return(FALSE)
  tryCatch(dam_is_monitor_lines(suppressWarnings(readLines(path, n = 40L, warn = FALSE))), error = function(e) FALSE)
}

# "4 Dec 26" + "17:30:00" -> POSIXct (UTC, i.e. the instrument's clock as written). Month names are matched
# against English abbreviations, so the result does not depend on the computer's language settings.
dam_parse_datetime <- function(date, time) {
  p <- strsplit(trimws(date), " ", fixed = TRUE)
  part <- function(i) vapply(p, function(x) if (length(x) >= i) x[i] else NA_character_, "")
  y <- suppressWarnings(as.integer(part(3L))); y <- ifelse(!is.na(y) & y < 100L, 2000L + y, y)
  m <- match(tolower(substr(part(2L), 1L, 3L)), tolower(month.abb))
  d <- suppressWarnings(as.integer(part(1L)))
  as.POSIXct(sprintf("%04d-%02d-%02d %s", y, m, d, trimws(time)), format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
}

# One monitor: list(name, time, light, counts (bins x channels), bin_min)
dam_read_monitor_lines <- function(lines, name = "Monitor") {
  lines <- sub("\r$", "", lines); lines <- lines[nzchar(trimws(lines))]
  parts <- strsplit(lines, "\t", fixed = TRUE)
  parts <- parts[lengths(parts) >= 12L]
  if (length(parts) < 5L) stop("This is not a TriKinetics monitor file: expected tab-separated rows with at least 12 columns.", call. = FALSE)
  nf <- min(42L, max(lengths(parts)))
  mat <- do.call(rbind, lapply(parts, function(x) { length(x) <- nf; x }))
  ts <- dam_parse_datetime(mat[, 2L], mat[, 3L])
  ok <- !is.na(ts)
  if (sum(ok) < 5L) stop("Could not read the date and time (columns 2 and 3, for example \"4 Dec 26\" and \"17:30:00\").", call. = FALSE)
  mat <- mat[ok, , drop = FALSE]; ts <- ts[ok]
  o <- order(ts); mat <- mat[o, , drop = FALSE]; ts <- ts[o]
  cnt <- suppressWarnings(matrix(as.numeric(mat[, 11L:nf]), nrow = nrow(mat)))
  cnt[is.na(cnt)] <- 0
  colnames(cnt) <- sprintf("Ch%02d", seq_len(ncol(cnt)))
  bin_min <- stats::median(diff(as.numeric(ts)) / 60, na.rm = TRUE)
  if (!is.finite(bin_min) || bin_min <= 0) stop("The readings are not in time order.", call. = FALSE)
  list(name = name, time = ts, status = suppressWarnings(as.integer(mat[, 4L])), light = suppressWarnings(as.integer(mat[, 10L])), counts = cnt, bin_min = round(bin_min, 2))
}
dam_read_monitor <- function(path, name = tools::file_path_sans_ext(basename(path)))
  dam_read_monitor_lines(suppressWarnings(readLines(path, warn = FALSE)), name)

# Several files: unique names, one common reading interval
dam_read_monitors <- function(paths, names = tools::file_path_sans_ext(basename(paths))) {
  names <- make.unique(as.character(names), sep = "_")
  raws <- Map(function(p, n) dam_read_monitor(p, n), paths, names); names(raws) <- NULL
  bins <- vapply(raws, `[[`, 0, "bin_min")
  if (length(unique(bins)) > 1L) stop(sprintf("The monitor files have different reading intervals (%s min). Upload files recorded at the same interval.", paste(unique(bins), collapse = ", ")), call. = FALSE)
  raws
}

# Light sensor (column 10): clock times of the 0 -> 1 and 1 -> 0 changes. Returns the typical lights-on and
# lights-off hour (to the nearest half hour), or NULL when the column does not change.
dam_detect_lights <- function(raw) {
  l <- raw$light; if (all(is.na(l)) || length(unique(stats::na.omit(l))) < 2L) return(NULL)
  l[is.na(l)] <- 0L
  ch <- which(diff(l) != 0L) + 1L
  hour <- function(ix) { s <- as.numeric(raw$time[ix]) %% 86400; s / 3600 }
  typical <- function(h) { if (!length(h)) return(NA_real_)       # median on a circle: shift around the first value
    ref <- h[1L]; sh <- ((h - ref + 12) %% 24) - 12; (stats::median(sh) + ref) %% 24 }
  on <- hour(ch[l[ch] == 1L]); off <- hour(ch[l[ch] == 0L])
  if (!length(on)) return(NULL)
  list(on = round(typical(on) * 2) / 2, off = if (length(off)) round(typical(off) * 2) / 2 else NA_real_, n_on = length(on))
}

# Condition names over consecutive channels (monitor 1 channel 1 ... monitor 1 channel 32, monitor 2 ...): `per` flies
# each; channels beyond the last condition stay unnamed and are left out.
# `per` is one number (the same for every condition) or one number per condition, as in ShinyR-DAM's "add a condition" list
dam_fill_conditions <- function(flies, names, per) {
  keep <- nzchar(trimws(names)); names <- trimws(names)[keep]
  per <- if (length(per) == length(keep)) per[keep] else rep_len(per, length(names))
  per <- pmax(0L, as.integer(per)); per[is.na(per)] <- 0L
  idx <- rep(seq_along(names), times = per)[seq_len(nrow(flies))]
  flies$Condition <- ifelse(is.na(idx), "", names[idx])
  flies
}

# The long table run_droso_dam() analyses (Plotwise's own tests of sleep and period between groups), from the
# analysis object of R/dam_sr.R: the analysed days, ZT in hours from light onset, Phase LD or DD, alive flies only.
dam_long <- function(D, S) {
  cols <- dam_sr_alive_idx(D); if (!length(cols)) stop("No fly is alive: every fly is below the dead-fly limit or unticked.", call. = FALSE)
  day <- as.integer(match(D$date, sort(unique(D$date))))
  do.call(rbind, lapply(cols, function(j) data.frame(Day = day, ZT_h = D$zt / 60, Phase = D$cycle,
    Light = as.integer(D$cycle == "LD" & D$zt < D$light_min), Fly_ID = D$flies$Fly[j], Group = as.character(D$flies$Condition[j]),
    Counts = D$counts[, j], Sleep_min = ifelse(is.na(S[, j]), 0, S[, j] * D$freq), stringsAsFactors = FALSE)))
}

# The sentence for the methods text
dam_sr_text <- function(raws, D, definition = "window") {
  hh <- function(h) sprintf("%02d:%02d", as.integer(floor(h)), as.integer(round((h - floor(h)) * 60)))
  st <- D$setup; nm <- length(raws); nc <- nlevels(D$flies$Condition)
  days <- function(x) if (length(x)) sprintf("%s to %s", format(min(x)), format(max(x))) else "none"
  ld <- if (length(st$ld) && !anyNA(st$ld) && st$ldd != "DD") sprintf("LD days %s", days(D$days$ld[D$days$ld %in% D$date])) else NULL
  dd <- if (length(D$days$dd) && st$ldd != "LD") sprintf("DD days %s", days(D$days$dd[D$days$dd %in% D$date])) else NULL
  sprintf("Raw TriKinetics DAM monitor files (%d monitor%s, %g-min readings) were analysed with the calculations of ShinyR-DAM (Cichewicz and Hirsh, 2018), ported to Plotwise: whole calendar days only (%s); Zeitgeber time 0 at light onset (%s%s) with %g h of light; flies with fewer than %g counts on any analysed day were excluded as dead or inactive (%d of %d); sleep was %s; %d flies in %d condition%s were analysed.",
          nm, if (nm > 1L) "s" else "", D$freq, paste(c(ld, dd), collapse = "; "), hh(st$onset), if (isTRUE(st$onset_detected)) ", read from the light sensor" else "", st$light_hours,
          st$dead_threshold, length(D$dead), nrow(D$flies),
          if (definition == "window") "a minute asleep when 5 min without counts start at it (ShinyR-DAM's sliding window)" else "every minute inside 5 min or more without counts (Hendricks et al. 2000; Shaw et al. 2000)",
          length(D$alive), nc, if (nc > 1L) "s" else "")
}

# A synthetic monitor for the built-in example, for trying the analysis (it is not data from any experiment): 30 flies in three
# conditions of 10 (channels 1 to 30; channels 31 and 32 are empty), 4 days of light-dark followed by 4 days of constant darkness, light on
# at 08:00, readings every minute from 12 May 2025. In constant darkness the "Control" flies keep a 24 h rhythm, the "Short-period" flies
# 22 h and the "Long-period" flies 26 h. One fly in each of the first two conditions is dead.
DAM_EXAMPLE_START <- as.Date("2025-05-12")
dam_example_raws <- function(seed = 11) {
  set.seed(seed); n <- 8L * 1440L
  tm <- as.POSIXct(DAM_EXAMPLE_START, tz = "UTC") + 60 * (seq_len(n) - 1L)
  hr <- (as.numeric(tm) %% 86400) / 3600; day <- (seq_len(n) - 1L) %/% 1440L + 1L; zt <- (hr - 8) %% 24; ld <- day <= 4L
  cont <- (as.numeric(tm) - as.numeric(tm[1L])) / 3600 - 8                           # hours since the first light onset
  tau <- c(rep(24, 10), rep(22, 10), rep(26, 10), 24, 24); scale <- c(rep(1, 10), rep(0.85, 10), rep(1.1, 10), 0, 0)
  dead <- c(10L, 20L)
  cnt <- vapply(seq_len(32L), function(j) {
    if (j %in% c(dead, 31L, 32L)) return(stats::rpois(n, 0.0005))
    ph <- ifelse(ld, zt, cont); per <- ifelse(ld, 24, tau[j])
    stats::rpois(n, scale[j] * (0.15 + 2.6 * pmax(0, cos(2 * pi * (ph - 7) / per))^1.5))
  }, integer(n))
  list(list(name = "Example monitor", time = tm, status = rep(1L, n), light = as.integer(ld & zt < 12), counts = cnt, bin_min = 1))
}
