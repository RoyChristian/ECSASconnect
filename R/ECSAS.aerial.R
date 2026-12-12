# Aerial survey extraction and aerial GPS tracks.
#
# ECSAS stores aerial surveys in their own tables (tblAerialSurvey,
# tblAerialTransect, tblAerialObs..., tblAerialPauseResume), not in tblWatch and
# tblSighting, and records only each transect's two end points: tblAerialPosn
# is empty. Positions along a transect come from the aircraft's GPS track,
# which lives outside the database, one or more files per survey.
#
# This file holds:
#   - ECSAS.read.gps.file(), ECSAS.load.gps(): read every GPS track file in a
#     folder, whatever its format, into one table of 1 Hz fixes.
#   - ECSAS.check.aerial.gps(): lay each transect out at 1 Hz against the track,
#     flag gaps, bunched fixes and jumps, and repair them by interpolation.
#   - ecsas.read.aerial.tables(), ecsas.build.aerial(): internal, used by
#     ECSAS.extract(survey.type = "Aerial") to give aerial watches and sightings
#     the same columns as ship ones.
#
# Written for the Atlantic-DSM project (dfifield/Atlantic-DSM issue 214), where
# it was first proven on ECSAS 4.04's surveys of 2015-2023, and moved here so
# every ECSAS user gets the same aerial extraction (ECSASconnect issue 6).

# ---------------------------------------------------------------------------
# Small helpers
# ---------------------------------------------------------------------------

# Implied ground speed in knots over each step between consecutive rows.
# Returns one value per row: the speed over the step from the previous row,
# NA for the first row. Not exported.
step.speed.kn <- function(lat, long, datetime) {
  n <- length(lat)
  if (n < 2) return(rep(NA_real_, n))
  # distGeo() between row i-1 and row i, metres on the WGS84 ellipsoid.
  d.m <- geosphere::distGeo(cbind(long[-n], lat[-n]), cbind(long[-1], lat[-1]))
  dt.s <- as.numeric(difftime(datetime[-1], datetime[-n], units = "secs"))
  # metres per second to knots: x 3600 s/h / 1852 m/nmi.
  c(NA_real_, d.m / dt.s * 3600 / 1852)
}

# Seconds since the epoch, rounded to whole seconds. ECSAS aerial times and
# GPS fixes are whole seconds, and every match between them below is exact, so
# all the matching is done on these integers rather than on POSIXct.
epoch.sec <- function(x) round(as.numeric(x))

# Initial bearing in degrees (0-360) from each watch's start to its end; NA
# where either end has no position. geosphere::bearing() refuses NA rows and
# zero-row input, so only complete rows are passed to it.
watch.bearing <- function(lat0, long0, lat1, long1) {
  out <- rep(NA_real_, length(lat0))
  ok <- !is.na(lat0) & !is.na(long0) & !is.na(lat1) & !is.na(long1)
  if (any(ok)) {
    out[ok] <- geosphere::bearing(cbind(long0[ok], lat0[ok]), cbind(long1[ok], lat1[ok])) %% 360
  }
  out
}

# Back from epoch seconds to POSIXct in UTC.
sec.to.posix <- function(s) as.POSIXct(s, origin = "1970-01-01", tz = "UTC")

# Run an SQL statement on an open RODBC channel and stop with the driver's
# message if it fails. RODBC returns its error messages as a character vector
# instead of signalling an error, so a failed query would otherwise travel on
# as a string.
ecsas.sql <- function(channel, sql) {
  res <- RODBC::sqlQuery(channel, sql, stringsAsFactors = FALSE)
  if (!is.data.frame(res)) {
    stop("ECSASconnect: query failed:\n", paste(res, collapse = "\n"), "\nSQL: ", sql)
  }
  res
}

# Access's DatePart('ww', date): week of the year, Sunday the first day, week 1
# the week holding 1 January. strftime's %U also starts weeks on Sunday but
# numbers the days before the year's first Sunday week 0, so Access's number is
# one higher except in a year that starts on a Sunday, where both start at 1.
access.week <- function(x) {
  u <- as.integer(strftime(x, "%U", tz = "UTC"))
  jan1 <- as.POSIXct(paste0(strftime(x, "%Y", tz = "UTC"), "-01-01"), tz = "UTC")
  jan1.is.sunday <- strftime(jan1, "%w", tz = "UTC") == "0"
  u + ifelse(jan1.is.sunday, 0L, 1L)
}

# ---------------------------------------------------------------------------
# GPS tracks
# ---------------------------------------------------------------------------

#'@export
#'@title Read one aerial GPS track file, whatever its format
#'
#'@description Reads a GPS track file into a data frame of fixes. The format
#'  is worked out from the file's contents, never its name:
#'  \itemize{
#'    \item \strong{GPX} (text starting, after any byte-order mark and white
#'      space, with \code{<?xml} or \code{<gpx}): read with \pkg{sf}'s GPX
#'      driver, layer \code{track_points}; \code{ele} becomes \code{alt}.
#'      Needs the \pkg{sf} package.
#'    \item \strong{CSV with a header}: a first line whose first field is not
#'      a date-time. Columns are found by name, case ignored: time
#'      (\code{datetime}, \code{time}, \code{timestamp}, \code{date_time}),
#'      latitude (\code{lat}, \code{latitude}), longitude (\code{long},
#'      \code{lon}, \code{lng}, \code{longitude}) and optional altitude
#'      (\code{alt}, \code{altitude}, \code{ele}, \code{elevation}).
#'    \item \strong{CSV without a header}: columns \code{time, lat, long[, alt]}
#'      in that order.
#'  }
#'
#'@param path \[character(1)]\cr Path to the file.
#'
#'@details Times are read as UTC, as ECSAS records times in UTC; a time with no
#'  zone is taken to be UTC. The function stops if the format is not
#'  recognised, a needed column is missing, any time, latitude or longitude
#'  cannot be read, or a position is outside \[-90, 90] x \[-180, 180] (which
#'  usually means projected coordinates, or latitude and longitude swapped
#'  where the longitude is beyond 90 degrees).
#'
#'@return A data frame with columns \code{datetime} (POSIXct, UTC), \code{lat},
#'  \code{long}, \code{alt} (numeric, \code{NA} if the file has none) and
#'  \code{file} (the file's base name), in the file's own row order.
#'
#'@seealso \code{\link{ECSAS.load.gps}}
#'@section Author:Dave Fifield
ECSAS.read.gps.file <- function(path) {
  checkmate::assert_file_exists(path, access = "r")
  name <- basename(path)

  # Sniff the first 512 bytes: enough for an XML declaration or a CSV's first
  # line. Read as raw so a UTF-8 byte-order mark (GPX files from Garmin units
  # start with one) can be stripped before the test.
  head.raw <- readBin(path, "raw", n = 512)
  if (length(head.raw) >= 3 && all(head.raw[1:3] == as.raw(c(0xEF, 0xBB, 0xBF)))) {
    head.raw <- head.raw[-(1:3)]
  }
  # Drop NUL bytes (rawToChar() refuses them) and leading white space.
  head.txt <- trimws(rawToChar(head.raw[head.raw != as.raw(0)]), which = "left")

  if (grepl("^<[?]xml|^<gpx", head.txt)) {
    # --- GPX. Track points carry time and elevation. Route points and
    # waypoints are not a track, so only track_points is read.
    if (!requireNamespace("sf", quietly = TRUE)) {
      stop("ECSAS.read.gps.file: ", name, " is a GPX file; reading it needs the sf package")
    }
    pts <- sf::st_read(path, layer = "track_points", quiet = TRUE)
    if (nrow(pts) == 0) stop("ECSAS.read.gps.file: ", name, " has no track points")
    xy <- sf::st_coordinates(pts)   # matrix with columns X = longitude, Y = latitude
    out <- data.frame(
      datetime = lubridate::with_tz(as.POSIXct(pts$time), "UTC"),
      lat = unname(xy[, "Y"]),
      long = unname(xy[, "X"]),
      alt = as.numeric(pts$ele)
    )
  } else {
    # --- CSV. Is the first line a header? In a headerless file its first
    # field is the first fix's time, which ymd_hms() can read.
    first.line <- strsplit(head.txt, "\r?\n")[[1]][1]
    first.field <- trimws(gsub('"', "", strsplit(first.line, ",")[[1]][1]))
    has.header <- is.na(lubridate::ymd_hms(first.field, quiet = TRUE, tz = "UTC"))

    # Read every column as text so that a bad value is reported below rather
    # than silently becoming NA. strip.white trims padding around fields.
    raw <- utils::read.csv(path, header = has.header, colClasses = "character",
                           strip.white = TRUE, check.names = FALSE,
                           fileEncoding = "UTF-8-BOM")

    if (has.header) {
      nm <- tolower(names(raw))
      # The first column whose (lower-cased) name is one of the synonyms, or NA.
      pick <- function(syn) {
        i <- which(nm %in% syn)
        if (length(i)) names(raw)[i[1]] else NA_character_
      }
      cols <- c(datetime = pick(c("datetime", "time", "timestamp", "date_time")),
                lat = pick(c("lat", "latitude")),
                long = pick(c("long", "lon", "lng", "longitude")),
                alt = pick(c("alt", "altitude", "ele", "elevation")))
      if (anyNA(cols[c("datetime", "lat", "long")])) {
        stop("ECSAS.read.gps.file: ", name, " has a header (",
             paste(names(raw), collapse = ", "),
             ") but no recognisable time, latitude or longitude column")
      }
      raw <- data.frame(
        datetime = raw[[cols[["datetime"]]]],
        lat = raw[[cols[["lat"]]]],
        long = raw[[cols[["long"]]]],
        alt = if (is.na(cols[["alt"]])) NA_character_ else raw[[cols[["alt"]]]])
    } else {
      # Headerless: positional columns time, lat, long and optionally alt.
      if (!ncol(raw) %in% 3:4) {
        stop("ECSAS.read.gps.file: ", name, " has no header and ", ncol(raw),
             " columns; expected time, lat, long[, alt]")
      }
      raw <- data.frame(datetime = raw[[1]], lat = raw[[2]], long = raw[[3]],
                        alt = if (ncol(raw) == 4) raw[[4]] else NA_character_)
    }

    # ymd_hms() reads ISO 8601 with or without the "T" and the "Z"; a time
    # with no zone is labelled UTC by tz = "UTC".
    out <- data.frame(
      datetime = lubridate::ymd_hms(raw$datetime, tz = "UTC", quiet = TRUE),
      lat = suppressWarnings(as.numeric(raw$lat)),
      long = suppressWarnings(as.numeric(raw$long)),
      alt = suppressWarnings(as.numeric(raw$alt))
    )
    # Fail loudly on anything that did not parse, naming the first bad lines
    # (data row + 1 for a header line). An empty altitude is allowed.
    bad <- which(is.na(out$datetime) | is.na(out$lat) | is.na(out$long))
    if (length(bad)) {
      stop("ECSAS.read.gps.file: ", name, ": ", length(bad),
           " rows with an unreadable time, latitude or longitude, first at line(s) ",
           paste(utils::head(bad + has.header, 5), collapse = ", "))
    }
  }

  # Positions must be plausible longitude/latitude. This catches swapped
  # columns and files in projected coordinates.
  if (any(abs(out$lat) > 90) || any(abs(out$long) > 180)) {
    stop("ECSAS.read.gps.file: ", name,
         " has latitudes or longitudes out of range; are the columns swapped or projected?")
  }
  out$file <- name
  out
}


#'@export
#'@title Load every aerial GPS track in a folder into one table of fixes
#'
#'@description Reads each file in \code{dir} with
#'  \code{\link{ECSAS.read.gps.file}} (so the files may be in different
#'  formats), then removes fixes repeated within or across files: the same
#'  second can appear in a GPX file and in the CSV exported from the same
#'  logger, or twice in one file where part of a track was pasted in again.
#'
#'@param dir \[character(1)]\cr Folder holding the track files. Every file in
#'  it is read; sub-folders are not.
#'@param tol.m \[numeric(1), default: \sQuote{1}]\cr Largest distance in metres
#'  between two fixes with the same time that still counts as the same fix.
#'  Copies of one fix agree to ~1e-9 m; 1 m leaves room for files written at
#'  different precision.
#'@param verbose \[logical(1), default: \sQuote{TRUE}]\cr Print the per-file and
#'  per-day summaries.
#'
#'@details A repeated second is kept once, but only if every copy is within
#'  \code{tol.m} of the first. Copies further apart mean two loggers disagree
#'  about where the aircraft was, which cannot be resolved here, so the function
#'  stops and lists examples.
#'
#'@return A data frame of fixes, at most one per second, sorted by time:
#'  \code{datetime} (UTC), \code{lat}, \code{long}, \code{alt} and \code{file}
#'  (the first file listing that second). Attributes \code{files} (per file:
#'  fixes, repeats dropped, first and last time) and \code{days} (per UTC day:
#'  fixes, first and last time, the files contributing) hold the summaries.
#'
#'@seealso \code{\link{ECSAS.read.gps.file}}, \code{\link{ECSAS.check.aerial.gps}}
#'@section Author:Dave Fifield
ECSAS.load.gps <- function(dir, tol.m = 1, verbose = TRUE) {
  checkmate::assert_directory_exists(dir, access = "r")
  checkmate::assert_number(tol.m, lower = 0)
  checkmate::assert_flag(verbose)

  files <- list.files(dir, full.names = TRUE)
  files <- files[!dir.exists(files)]   # files only, no sub-folders
  if (length(files) == 0) stop("ECSAS.load.gps: no files in ", dir)

  # One data frame per file, stacked. A file that cannot be read stops the
  # whole load; ECSAS.read.gps.file() says which file and why.
  fixes <- purrr::map_dfr(files, ECSAS.read.gps.file)

  # Repeated seconds. Within each, measure every copy's distance from the
  # first copy; any beyond tol.m is a conflict.
  rep.groups <- fixes %>%
    dplyr::group_by(datetime) %>%
    dplyr::filter(dplyr::n() > 1) %>%
    dplyr::mutate(d.m = geosphere::distGeo(cbind(long, lat),
                                           cbind(dplyr::first(long), dplyr::first(lat)))) %>%
    dplyr::ungroup()
  conflicts <- dplyr::filter(rep.groups, d.m > tol.m)
  if (nrow(conflicts) > 0) {
    ex <- utils::head(conflicts, 5)
    stop("ECSAS.load.gps: ", dplyr::n_distinct(conflicts$datetime),
         " seconds have fixes more than ", tol.m, " m apart in different files or rows, e.g. ",
         paste0(format(ex$datetime, "%Y-%m-%d %H:%M:%S"), " (", ex$file, ", ",
                round(ex$d.m), " m)", collapse = "; "))
  }

  # Per-file summary, taken before repeats are removed so each file's own
  # coverage shows. "repeats" counts the file's seconds already seen earlier
  # (in the same or an earlier file), which are the ones dropped.
  fixes$repeat_fix <- duplicated(fixes$datetime)
  file.summary <- fixes %>%
    dplyr::group_by(file) %>%
    dplyr::summarise(fixes = dplyr::n(), repeats = sum(repeat_fix),
                     first = min(datetime), last = max(datetime), .groups = "drop")

  fixes <- fixes %>%
    dplyr::filter(!repeat_fix) %>%
    dplyr::select(-repeat_fix) %>%
    dplyr::arrange(datetime)

  # Per-day summary of what remains: which days have a track, from which files.
  day.summary <- fixes %>%
    dplyr::mutate(day = as.Date(datetime, tz = "UTC")) %>%
    dplyr::group_by(day) %>%
    dplyr::summarise(fixes = dplyr::n(), first = min(datetime), last = max(datetime),
                     files = paste(sort(unique(file)), collapse = ", "), .groups = "drop")

  if (verbose) {
    message("ECSAS.load.gps: ", nrow(fixes), " fixes from ", length(files),
            " files, ", nrow(day.summary), " days")
    print(as.data.frame(file.summary))
    print(as.data.frame(day.summary))
  }
  attr(fixes, "files") <- file.summary
  attr(fixes, "days") <- day.summary
  fixes
}


#'@export
#'@title Check, flag and repair the GPS track over every aerial transect
#'
#'@description Aerial watches are cut from transects by time, and each watch
#'  takes its start and end positions from the GPS fix at exactly that second.
#'  This prepares the track they are read from, one transect at a time:
#'  \enumerate{
#'    \item \strong{Coverage.} The transect's seconds from start to end are
#'      laid out at 1 Hz and filled from the track. A transect with no fixes at
#'      all is "no track"; one with any second missing is "partial".
#'    \item \strong{Flags.} A fix is suspect when the step into it implies a
#'      ground speed below \code{min.kn} ("bunched") or above \code{max.kn}
#'      ("jump"). A second with no fix is a "gap". Seconds strictly inside a
#'      recorded pause are left alone: no watch spans a pause, and the aircraft
#'      may well be turning or slowing then.
#'    \item \strong{Repair.} Each run of suspect or missing seconds is filled
#'      by linear interpolation in time between the good fixes either side, if
#'      the straight-line speed between them is itself within
#'      \code{[min.kn, max.kn]} and the run is no longer than
#'      \code{max.interp.s}. If not, the run is widened a second at a time on
#'      each side that can move (a single bad fix also spoils the step after
#'      it) until it passes or reaches \code{max.interp.s}, in which case its
#'      seconds stay "missing".
#'  }
#'
#'@param gps \[data.frame]\cr Fixes from \code{\link{ECSAS.load.gps}}:
#'  \code{datetime}, \code{lat}, \code{long}, \code{alt}, at most one per second.
#'@param transects \[data.frame]\cr One row per transect: \code{AerialSurveyID},
#'  \code{AerialTransectID}, \code{StartDateTime}, \code{EndDateTime} (UTC).
#'@param pauses \[data.frame]\cr \code{tblAerialPauseResume}: \code{TransectID},
#'  \code{PauseDateTime}, \code{ResumeDateTime} (UTC).
#'@param min.kn,max.kn \[numeric(1), default: \sQuote{40}, \sQuote{200}]\cr
#'  Plausible ground-speed range in knots.
#'@param max.interp.s \[integer(1), default: \sQuote{600}]\cr Longest run of
#'  seconds that may be interpolated.
#'
#'@details The defaults were set on ECSAS 4.04's 349 tracked transects
#'  (260,264 on-transect one-second steps, surveys 2015-2023). The loggers there
#'  never left a gap in time on a transect. They failed differently: the track
#'  stalls, creeps on at a constant 4-6 m/s for 3-5 minutes, then catches up
#'  with jumps of 4-10 km in two or three seconds (three times, all in
#'  September 2015). On transects 99.9\% of steps are below 150 kn and only 56
#'  fall between 20 and 40 kn, so 40 and 200 kn separate the artefacts from
#'  flight. The speed test on the interpolation itself stops a fill across a
#'  turn, where a straight line between the anchors would be wrong: there the
#'  straight-line speed falls far below flight speed. On that data the check
#'  found 105 runs (87 of them a single second, three the 2015 stalls of
#'  206-320 s) and filled all of them. Positions inside a stall were up to
#'  12.5 km out before the repair.
#'
#'@return A list:
#'  \describe{
#'    \item{\code{gps}}{The track to build watches from: every fix of
#'      \code{gps} outside the transects, unchanged, plus one row per
#'      on-transect second that has a position, sorted by time. Columns
#'      \code{datetime}, \code{lat}, \code{long}, \code{alt} and
#'      \code{gps_status} (\code{"ok"}, \code{"interpolated"},
#'      \code{"off transect"}, \code{"pause"}). Seconds left missing have no
#'      row.}
#'    \item{\code{seconds}}{One row per on-transect second:
#'      \code{AerialSurveyID}, \code{AerialTransectID}, \code{datetime},
#'      \code{lat}, \code{long}, \code{flag} (\code{"ok"}, \code{"gap"},
#'      \code{"bunched"}, \code{"jump"}, \code{"pause"}) and \code{gps_status}
#'      (\code{"ok"}, \code{"interpolated"}, \code{"missing"}, \code{"pause"}).}
#'    \item{\code{transects}}{Per transect: \code{coverage} (\code{"covered"},
#'      \code{"partial"}, \code{"no track"}), \code{seconds}, and counts of
#'      each flag and status.}
#'    \item{\code{runs}}{One row per run of suspect seconds: its transect,
#'      start, length in seconds, what was in it, the straight-line speed
#'      between its final anchors and whether it was interpolated.}
#'  }
#'
#'@seealso \code{\link{ECSAS.load.gps}}, \code{\link{ECSAS.extract}}
#'@section Author:Dave Fifield
ECSAS.check.aerial.gps <- function(gps, transects, pauses,
                                   min.kn = 40, max.kn = 200, max.interp.s = 600) {
  checkmate::assert_data_frame(gps)
  checkmate::assert_names(names(gps), must.include = c("datetime", "lat", "long", "alt"))
  checkmate::assert_data_frame(transects)
  checkmate::assert_names(names(transects),
                          must.include = c("AerialSurveyID", "AerialTransectID",
                                           "StartDateTime", "EndDateTime"))
  checkmate::assert_data_frame(pauses)
  checkmate::assert_names(names(pauses),
                          must.include = c("TransectID", "PauseDateTime", "ResumeDateTime"))
  checkmate::assert_number(min.kn, lower = 0)
  checkmate::assert_number(max.kn, lower = min.kn)
  checkmate::assert_count(max.interp.s, positive = TRUE)

  # The track has at most one fix per second (ECSAS.load.gps() removed
  # repeats), sorted by time, so a second is looked up by its integer epoch
  # time with match().
  gps <- dplyr::arrange(gps, datetime)
  gps.sec <- epoch.sec(gps$datetime)
  if (anyDuplicated(gps.sec)) {
    stop("ECSAS.check.aerial.gps: gps has repeated seconds; load it with ECSAS.load.gps()")
  }

  transects <- dplyr::distinct(transects, AerialTransectID, .keep_all = TRUE)
  # Pauses as epoch seconds, for quick membership tests below.
  pauses <- data.frame(TransectID = pauses$TransectID,
                       p0 = epoch.sec(pauses$PauseDateTime),
                       p1 = epoch.sec(pauses$ResumeDateTime))

  # One transect at a time; each returns its per-second table and its runs.
  per.transect <- purrr::map(seq_len(nrow(transects)), function(i) {
    tr <- transects[i, ]
    t0 <- epoch.sec(tr$StartDateTime)
    t1 <- epoch.sec(tr$EndDateTime)
    secs <- seq(t0, t1)                       # every second of the transect, 1 Hz

    # Fill each second from the track: match() gives the row of gps holding
    # that exact second, or NA where the track has none.
    row <- match(secs, gps.sec)
    s <- data.frame(
      AerialSurveyID = tr$AerialSurveyID,
      AerialTransectID = tr$AerialTransectID,
      sec = secs,
      lat = gps$lat[row],
      long = gps$long[row],
      alt = gps$alt[row]
    )

    # Seconds strictly inside a recorded pause of this transect. The pause and
    # resume seconds themselves are watch end and start times, so they are
    # checked and repaired like any other second.
    tp <- pauses[pauses$TransectID == tr$AerialTransectID, , drop = FALSE]
    in.pause <- rep(FALSE, length(secs))
    for (k in seq_len(nrow(tp))) in.pause <- in.pause | (secs > tp$p0[k] & secs < tp$p1[k])

    # Flags. The speed is taken over the step from the previous second that
    # has a fix, so a gap cannot hide a jump across it. Seconds inside a pause
    # take no part, and a step that spans a pause gets no speed: the aircraft
    # may have turned or circled during the pause, so the straight line across
    # it says nothing about the fixes either side.
    has.fix <- !is.na(s$lat)
    kn <- rep(NA_real_, length(secs))
    fix.idx <- which(has.fix & !in.pause)      # indices into secs
    if (length(fix.idx) >= 2) {
      kn[fix.idx] <- step.speed.kn(s$lat[fix.idx], s$long[fix.idx], sec.to.posix(secs[fix.idx]))
      # cumsum(in.pause)[i] counts pause seconds up to second i, so it differs
      # between two consecutive fixes exactly when a pause lies between them.
      n.pause <- cumsum(in.pause)
      spans <- c(FALSE, n.pause[fix.idx[-1]] != n.pause[fix.idx[-length(fix.idx)]])
      kn[fix.idx[spans]] <- NA_real_
    }
    flag <- dplyr::case_when(
      in.pause ~ "pause",
      !has.fix ~ "gap",
      !is.na(kn) & kn < min.kn ~ "bunched",
      !is.na(kn) & kn > max.kn ~ "jump",
      TRUE ~ "ok")

    # Repair. Anchors for interpolation are "ok" seconds, or seconds an
    # earlier run filled. Everything else outside pauses is to be filled.
    status <- ifelse(flag == "ok", "ok", ifelse(flag == "pause", "pause", "missing"))
    runs <- list()
    todo <- which(status == "missing")
    while (length(todo) > 0) {
      # The current run: consecutive missing seconds a..b (indices into secs).
      a <- todo[1]
      b <- a
      while (b < length(secs) && status[b + 1] == "missing") b <- b + 1
      lo <- a - 1                      # candidate anchors either side; may be
      hi <- b + 1                      # 0 or past the end, i.e. no anchor there
      usable <- function(k) k >= 1 && k <= length(secs) && status[k] %in% c("ok", "interpolated")
      filled <- FALSE
      v <- NA_real_
      repeat {
        if (usable(lo) && usable(hi) && (hi - lo - 1) <= max.interp.s) {
          # The straight-line speed between the anchors must be a flight speed.
          v <- step.speed.kn(s$lat[c(lo, hi)], s$long[c(lo, hi)], sec.to.posix(secs[c(lo, hi)]))[2]
          if (v >= min.kn && v <= max.kn) {
            # Interpolate every second strictly between the anchors, linearly
            # in time. Over a few km a straight line in lon/lat is within
            # metres of the geodesic. Seconds that were "ok" inside a widened
            # run are replaced too: widening means a neighbour was not
            # trustworthy.
            idx <- (lo + 1):(hi - 1)
            w <- (secs[idx] - secs[lo]) / (secs[hi] - secs[lo])
            s$lat[idx] <- s$lat[lo] + w * (s$lat[hi] - s$lat[lo])
            s$long[idx] <- s$long[lo] + w * (s$long[hi] - s$long[lo])
            s$alt[idx] <- s$alt[lo] + w * (s$alt[hi] - s$alt[lo])
            status[idx] <- "interpolated"
            filled <- TRUE
            break
          }
        }
        # Not filled yet: widen by a second on each side that can move. A side
        # moves past an unusable second (that is what widening is for) but not
        # off the transect's ends or into a pause.
        can.lo <- lo - 1 >= 1 && status[max(lo - 1, 1)] != "pause"
        can.hi <- hi + 1 <= length(secs) && status[min(hi + 1, length(secs))] != "pause"
        if ((!can.lo && !can.hi) || (hi - lo - 1) >= max.interp.s) break
        if (can.lo) lo <- lo - 1
        if (can.hi) hi <- hi + 1
      }
      runs[[length(runs) + 1]] <- data.frame(
        AerialSurveyID = tr$AerialSurveyID,
        AerialTransectID = tr$AerialTransectID,
        start = sec.to.posix(secs[a]),
        seconds = b - a + 1,
        n_gap = sum(flag[a:b] == "gap"),
        n_bunched = sum(flag[a:b] == "bunched"),
        n_jump = sum(flag[a:b] == "jump"),
        anchor_kn = if (filled) round(v, 1) else NA_real_,
        filled_seconds = if (filled) hi - lo - 1 else 0L,
        interpolated = filled)
      # Unfilled seconds stay "missing"; move on past this run either way.
      todo <- todo[todo > b & status[todo] == "missing"]
    }

    s$flag <- flag
    s$gps_status <- status
    list(seconds = s, runs = dplyr::bind_rows(runs))
  })

  seconds <- purrr::map_dfr(per.transect, "seconds")
  seconds$datetime <- sec.to.posix(seconds$sec)
  runs <- purrr::map_dfr(per.transect, "runs")

  # Per-transect summary. Coverage describes the track itself, before repair:
  # any fix at all, and any second without one.
  tr.summary <- seconds %>%
    dplyr::group_by(AerialSurveyID, AerialTransectID) %>%
    dplyr::summarise(
      seconds = dplyr::n(),
      n_gap = sum(flag == "gap"),
      n_bunched = sum(flag == "bunched"),
      n_jump = sum(flag == "jump"),
      n_interpolated = sum(gps_status == "interpolated"),
      n_missing = sum(gps_status == "missing"),
      .groups = "drop") %>%
    dplyr::mutate(coverage = dplyr::case_when(
      n_gap == seconds ~ "no track",
      n_gap > 0 ~ "partial",
      TRUE ~ "covered"))

  # The track to build watches from: off-transect fixes as they were, plus
  # every on-transect second with a position. ECSAS does not let two
  # transects overlap in time, so a second belongs to one transect at most;
  # distinct() guards against it anyway.
  on.rows <- seconds %>%
    dplyr::filter(gps_status != "missing", !is.na(lat)) %>%
    dplyr::distinct(sec, .keep_all = TRUE)
  off.rows <- gps[!gps.sec %in% on.rows$sec, c("datetime", "lat", "long", "alt")]
  off.rows$gps_status <- rep("off transect", nrow(off.rows))
  track <- dplyr::bind_rows(
    off.rows,
    on.rows[, c("datetime", "lat", "long", "alt", "gps_status")]) %>%
    dplyr::arrange(datetime)

  list(gps = track,
       seconds = seconds[, c("AerialSurveyID", "AerialTransectID", "datetime",
                             "lat", "long", "flag", "gps_status")],
       transects = tr.summary,
       runs = runs)
}

# ---------------------------------------------------------------------------
# Aerial data from the database (internal)
# ---------------------------------------------------------------------------

# Read the aerial tables ECSAS.extract() needs, on an open channel.
#
# Reproduces the database's saved query "q Aerial on-effort data". That query
# cannot run over ODBC: it calls two VBA functions defined in the database's
# own modules (GetTransectLength() and ECount()), and the ODBC driver has no
# VBA, so it fails with "Undefined function". So the transect half is the SQL
# of "q Aerial transect subquery" without those two columns, the observation
# half is the saved query "q Aerial observations" (which has no VBA), and the
# rest is done in R.
#
# Returns a list:
#   transects - one row per transect, with survey-level columns, the survey's
#               Width (m, the far edge of its last in-transect bin), the
#               number of sides observed and each side's left truncation (m).
#   obs       - one row per aerial observation, with dist_begin/dist_end (m,
#               the bin with left truncation applied), Distance_m (m, the
#               truncated bin's midpoint) and logical InTransect.
#   pauses    - tblAerialPauseResume.
#   observers - lkpObserver (ObserverID, ObserverName).
# All times are UTC.
ecsas.read.aerial.tables <- function(channel) {
  # RODBC turns Access date-times into POSIXct in the session's time zone. In
  # a zone with daylight saving a clock time inside the spring-forward hour
  # does not exist there and becomes NA. ECSAS stores UTC clock times, so run
  # the queries with the session in UTC, which has no such gap, and restore
  # the zone on exit.
  old.tz <- Sys.getenv("TZ", unset = NA)
  Sys.setenv(TZ = "UTC")
  on.exit(if (is.na(old.tz)) Sys.unsetenv("TZ") else Sys.setenv(TZ = old.tz), add = TRUE)

  # The transect half. The joins are copied from the saved query, including
  # the double condition joining a transect to its survey and to its design
  # (a transect design belongs to one survey design).
  transect.sql <- paste(
    "SELECT tblAerialSurvey.AerialSurveyID, tblAerialStudyArea.StudyAreaName,",
    "tblAerialSurveyDesign.DsgnName, tblAerialSurvey.Program,",
    "lkpAerialPlatformType.PlatformType, tblAerialSurvey.Speed,",
    "tblAerialSurvey.Altitude, tblAerialSurvey.DistScheme,",
    "tblAerialSurvey.DistMeth, tblAerialSurvey.DataSharing,",
    "tblAerialSurvey.Atlantic, tblAerialSurvey.Quebec, tblAerialSurvey.Arctic,",
    "tblAerialSurvey.Notes AS SurveyNotes, tblAerialTrnsctDesign.TrnsctName,",
    "tblAerialTransect.StartDateTime, tblAerialTransect.EndDateTime,",
    "tblAerialTransect.LatStart, tblAerialTransect.LongStart,",
    "tblAerialTransect.LatEnd, tblAerialTransect.LongEnd,",
    "tblAerialTransect.Notes AS TransectNotes, tblAerialTransect.AerialTransectID",
    "FROM (tblAerialStudyArea INNER JOIN (tblAerialSurveyDesign INNER JOIN",
    "(lkpAerialPlatformType INNER JOIN tblAerialSurvey ON",
    "lkpAerialPlatformType.PlatformTypeID = tblAerialSurvey.PlatformType) ON",
    "tblAerialSurveyDesign.SurvDesignID = tblAerialSurvey.SurvDesign) ON",
    "tblAerialStudyArea.StudyAreaID = tblAerialSurveyDesign.StudyArea) INNER JOIN",
    "(tblAerialTrnsctDesign INNER JOIN tblAerialTransect ON",
    "tblAerialTrnsctDesign.TrnsctID = tblAerialTransect.TransectName) ON",
    "(tblAerialSurvey.AerialSurveyID = tblAerialTransect.AerialSurveyID) AND",
    "(tblAerialSurveyDesign.SurvDesignID = tblAerialTrnsctDesign.SurvDesign);")

  # Survey width: the far edge of the survey distance scheme's last
  # in-transect bin, i.e. trackline to the transect's outer edge on one side,
  # before left truncation.
  width.sql <- paste(
    "SELECT tblAerialSurvey.AerialSurveyID, Max(lkpDstBinDetails.DistEnd) AS Width",
    "FROM (lkpDstScheme INNER JOIN tblAerialSurvey ON lkpDstScheme.SchmID = tblAerialSurvey.DistScheme)",
    "INNER JOIN lkpDstBinDetails ON lkpDstScheme.SchmID = lkpDstBinDetails.SchemeID",
    "WHERE (((lkpDstBinDetails.InTransect)=True)) GROUP BY tblAerialSurvey.AerialSurveyID;")

  # Observer positions: which sides of the aircraft were watched on each
  # transect, and each observer's blind width (the strip under the aircraft
  # they cannot see, i.e. their left truncation).
  side.sql <- "SELECT TransectID, Side, BlindWidth FROM tblAerialObsPosBlnd;"

  transects <- ecsas.sql(channel, transect.sql)
  widths <- ecsas.sql(channel, width.sql)
  sides <- ecsas.sql(channel, side.sql)
  obs <- ecsas.sql(channel, "SELECT * FROM [q Aerial observations];")
  pauses <- ecsas.sql(channel, "SELECT * FROM tblAerialPauseResume;")
  observers <- ecsas.sql(channel, "SELECT ObserverID, ObserverName FROM lkpObserver;")

  # Per transect and side, the smallest blind width (the left truncation when
  # two observers share a side), then spread to one column per side. A side
  # with no observer gets 0 truncation: it contributes no strip at all, and
  # TotalWidthKm below counts only the sides watched.
  side.trunc <- sides %>%
    dplyr::mutate(Side = tolower(Side)) %>%
    dplyr::group_by(TransectID, Side) %>%
    dplyr::summarise(LeftTrunc = min(BlindWidth, na.rm = TRUE), .groups = "drop")
  per.transect <- side.trunc %>%
    dplyr::group_by(TransectID) %>%
    dplyr::summarise(
      TransectSides = dplyr::n(),
      LeftTruncPort = sum(LeftTrunc[Side == "port"]),
      LeftTruncStarboard = sum(LeftTrunc[Side == "starboard"]),
      .groups = "drop")

  transects <- transects %>%
    dplyr::left_join(widths, by = "AerialSurveyID") %>%
    dplyr::left_join(per.transect, by = c("AerialTransectID" = "TransectID")) %>%
    dplyr::mutate(
      TransectSides = dplyr::coalesce(TransectSides, 0L),
      LeftTruncPort = dplyr::coalesce(LeftTruncPort, 0),
      LeftTruncStarboard = dplyr::coalesce(LeftTruncStarboard, 0),
      # Total strip width surveyed, km: each watched side's full width less
      # the truncated strip under the aircraft.
      TotalWidthKm = (Width * TransectSides - (LeftTruncPort + LeftTruncStarboard)) / 1000)

  # Observation distances. dist_begin is the observer's blind width where that
  # falls inside the bin (left truncation), otherwise the bin's own start,
  # rounded to the metre; dist_end is the bin's end. Access's Round() and R's
  # round() both round half to even, so they agree.
  obs <- obs %>%
    dplyr::mutate(
      dist_begin = round(dplyr::if_else(
        !is.na(BlindWidth) & !is.na(DistBegin) & !is.na(DistEnd) &
          BlindWidth >= DistBegin & BlindWidth <= DistEnd,
        BlindWidth, as.numeric(DistBegin))),
      dist_end = as.numeric(DistEnd),
      # Midpoint of the left-truncated bin, half rounded up: 35-50 m gives 43.
      # (The saved query's Distance_m is the untruncated bin's centre, 25 for
      # that bin, which overstates distances in a truncated first bin.)
      Distance_m = floor((dist_begin + dist_end) / 2 + 0.5),
      # Access gives 1 / 0, or NA where the distance code matched no bin.
      InTransect = dplyr::coalesce(InTransect == 1, FALSE)
    ) %>%
    dplyr::select(-DistBegin, -DistEnd)

  # Label every time UTC explicitly (they were read in a UTC session) so they
  # stay UTC whatever the calling session's zone.
  utc <- function(x) lubridate::with_tz(x, "UTC")
  transects <- dplyr::mutate(transects, StartDateTime = utc(StartDateTime), EndDateTime = utc(EndDateTime))
  obs <- dplyr::mutate(obs, ObsTime = utc(ObsTime))
  pauses <- dplyr::mutate(pauses, PauseDateTime = utc(PauseDateTime), ResumeDateTime = utc(ResumeDateTime))

  list(transects = transects, obs = obs, pauses = pauses, observers = observers)
}


# Build ship-shaped aerial watches and sightings.
#
# tabs      - from ecsas.read.aerial.tables(), already filtered to the surveys
#             wanted.
# gps       - fixes from ECSAS.load.gps(), or NULL.
# watchlen  - watch length in seconds for transects with a usable track.
# min.kn, max.kn, max.interp.s - passed to ECSAS.check.aerial.gps().
# species.info - tblSpeciesInfo's Alpha, English, Latin, Class, Seabird,
#             Waterbird, as ECSAS.extract() reads it.
#
# Each transect is first cut into on-effort chunks at its pauses. A transect
# whose every chunk second has a position on the repaired track is then cut
# into watchlen-second watches placed from the track ("GPS track"). Any other
# transect (no track supplied, no track for that day, or a stretch the repair
# could not fill) gives one watch per chunk, placed from the database's
# transect end points and pause/resume positions ("Transect ends").
#
# Returns list(watches, sightings, gps.check); gps.check is NULL without gps.
ecsas.build.aerial <- function(tabs, gps, watchlen, min.kn, max.kn, max.interp.s,
                               species.info) {
  transects <- tabs$transects
  # A transect with no start or end time cannot be cut into watches or matched
  # to a track; drop it, with a count.
  no.time <- is.na(transects$StartDateTime) | is.na(transects$EndDateTime)
  if (any(no.time)) {
    message("ECSAS.extract: ", sum(no.time), " aerial transects have no start or end time and are dropped")
    transects <- transects[!no.time, , drop = FALSE]
  }
  pauses <- tabs$pauses %>% dplyr::filter(TransectID %in% transects$AerialTransectID)

  # No transects left (the filters matched no aerial survey): return empty
  # tables with the usual columns. They are all-NA logical columns, which
  # ecsas.bind.survey.types() turns into the ship columns' own types when the
  # two survey types are stacked. Without this the steps below fail on
  # zero-row input (purrr::map_dfr() over nothing returns a frame with no
  # columns at all).
  if (nrow(transects) == 0) {
    empty <- function(cols) {
      as.data.frame(stats::setNames(rep(list(logical(0)), length(cols)), cols))
    }
    return(list(watches = empty(c(ecsas.watch.cols, ecsas.aerial.watch.cols)),
                sightings = empty(c(ecsas.sighting.cols, ecsas.aerial.sighting.cols)),
                gps.check = NULL))
  }

  # --- 1. On-effort chunks. For each transect the bounds, in time order, are
  # its start, each pause/resume pair and its end; a chunk runs from a start
  # or resume to the next pause or the end. The positions at those bounds come
  # from the transect's end points and from the pause/resume records, which
  # hold the aircraft's position at each.
  chunks <- purrr::map_dfr(seq_len(nrow(transects)), function(i) {
    tr <- transects[i, ]
    tp <- pauses[pauses$TransectID == tr$AerialTransectID, , drop = FALSE]
    tp <- tp[order(tp$PauseDateTime), , drop = FALSE]
    data.frame(
      AerialTransectID = tr$AerialTransectID,
      chunk = seq_len(nrow(tp) + 1),
      ChunkStart = c(tr$StartDateTime, tp$ResumeDateTime),
      ChunkEnd = c(tp$PauseDateTime, tr$EndDateTime),
      LatStart = c(tr$LatStart, tp$ResumeLat),
      LongStart = c(tr$LongStart, tp$ResumeLong),
      LatEnd = c(tp$PauseLat, tr$LatEnd),
      LongEnd = c(tp$PauseLong, tr$LongEnd))
  })
  # A pause at the very start or end of a transect leaves an empty chunk.
  chunks <- dplyr::filter(chunks, ChunkEnd > ChunkStart)

  # --- 2. Check and repair the track, and decide which transects it serves.
  gps.check <- NULL
  use.gps <- character(0)
  if (!is.null(gps) && nrow(transects) > 0) {
    gps.check <- ECSAS.check.aerial.gps(gps, transects, pauses,
                                        min.kn = min.kn, max.kn = max.kn,
                                        max.interp.s = max.interp.s)
    track <- gps.check$gps
    track.sec <- epoch.sec(track$datetime)
    # A transect uses the track only if every second of every chunk, ends
    # included, has a position. Anything less would leave some watch without
    # a start or end, so such a transect falls back to its end points whole
    # rather than mixing the two kinds of watch.
    chunk.ok <- purrr::map_lgl(seq_len(nrow(chunks)), function(j) {
      s <- seq(epoch.sec(chunks$ChunkStart[j]), epoch.sec(chunks$ChunkEnd[j]))
      r <- match(s, track.sec)
      !anyNA(r) && !anyNA(track$lat[r])
    })
    use.gps <- chunks %>%
      dplyr::mutate(ok = chunk.ok) %>%
      dplyr::group_by(AerialTransectID) %>%
      dplyr::summarise(ok = all(ok), .groups = "drop") %>%
      dplyr::filter(ok) %>%
      dplyr::pull(AerialTransectID)
  }
  n.fallback <- dplyr::n_distinct(chunks$AerialTransectID[!chunks$AerialTransectID %in% use.gps])
  if (!is.null(gps) && n.fallback > 0) {
    message("ECSAS.extract: ", n.fallback, " of ", dplyr::n_distinct(chunks$AerialTransectID),
            " aerial transects have no complete GPS track; each gives one watch per",
            " on-effort stretch, placed from its end points (PositionSource = \"Transect ends\")")
  }

  # --- 3a. Watches placed from the track: cut each chunk into watchlen-second
  # watches. The last watch of a chunk ends at the chunk's end and so may be
  # shorter, as in ECSAS.create.aerial.watches().
  gps.chunks <- dplyr::filter(chunks, AerialTransectID %in% use.gps)
  gps.watches <- purrr::map_dfr(seq_len(nrow(gps.chunks)), function(j) {
    ch <- gps.chunks[j, ]
    s0 <- epoch.sec(ch$ChunkStart)
    s1 <- epoch.sec(ch$ChunkEnd)
    n <- ceiling((s1 - s0) / watchlen)
    starts <- s0 + (seq_len(n) - 1) * watchlen
    ends <- pmin(starts + watchlen, s1)
    data.frame(AerialTransectID = ch$AerialTransectID,
               WatchID = paste(ch$AerialTransectID, ch$chunk, seq_len(n), sep = "_"),
               s0 = starts, s1 = ends)
  })
  if (nrow(gps.watches) > 0) {
    # Positions at each watch's first and last second, looked up exactly.
    r0 <- match(gps.watches$s0, track.sec)
    r1 <- match(gps.watches$s1, track.sec)
    # Along-track length: the sum of the 1 s steps between them. Step k runs
    # from track row k-1 to row k. Off-transect gaps or pause seconds with no
    # fix give NA steps; no watch spans one, so they count as 0, which keeps
    # the cumulative sum defined everywhere.
    step.m <- c(0, geosphere::distGeo(cbind(track$long[-nrow(track)], track$lat[-nrow(track)]),
                                      cbind(track$long[-1], track$lat[-1])))
    step.m[is.na(step.m)] <- 0
    cum.m <- cumsum(step.m)
    gps.watches <- gps.watches %>%
      dplyr::mutate(StartTime = sec.to.posix(s0), EndTime = sec.to.posix(s1),
                    LatStart = track$lat[r0], LongStart = track$long[r0],
                    LatEnd = track$lat[r1], LongEnd = track$long[r1],
                    WatchLenKm = (cum.m[r1] - cum.m[r0]) / 1000,
                    WatchLenKmHow = "GPS track",
                    PositionSource = "GPS track") %>%
      dplyr::select(-s0, -s1)
  }

  # --- 3b. Watches placed from end points: one per chunk, length the
  # straight line between its ends (as ship watches' "distGeo").
  end.watches <- chunks %>%
    dplyr::filter(!AerialTransectID %in% use.gps) %>%
    dplyr::transmute(AerialTransectID,
                     WatchID = paste(AerialTransectID, chunk, "ends", sep = "_"),
                     StartTime = ChunkStart, EndTime = ChunkEnd,
                     LatStart, LongStart, LatEnd, LongEnd,
                     WatchLenKm = geosphere::distGeo(cbind(LongStart, LatStart),
                                                     cbind(LongEnd, LatEnd)) / 1000,
                     WatchLenKmHow = "distGeo",
                     PositionSource = "Transect ends")

  watches <- dplyr::bind_rows(gps.watches, end.watches)

  # --- 4. Give the watches the ship watch columns. Survey and transect
  # attributes come from the transect table; columns with no aerial meaning
  # (platform class, ship activity, watch-level weather: aerial glare and sea
  # state are recorded per observation) are NA.
  survey.dates <- transects %>%
    dplyr::group_by(AerialSurveyID) %>%
    dplyr::summarise(StartDate = lubridate::floor_date(min(StartDateTime), "day"),
                     EndDate = lubridate::floor_date(max(EndDateTime), "day"),
                     .groups = "drop")
  watches <- watches %>%
    dplyr::left_join(transects, by = "AerialTransectID", suffix = c("", ".tr")) %>%
    dplyr::left_join(survey.dates, by = "AerialSurveyID") %>%
    dplyr::mutate(
      SurveyType = "Aerial",
      CruiseID = AerialSurveyID,
      CruiseNote = SurveyNotes,
      PlatformName = PlatformType,
      # Aerial surveys have no ESRF, AZMP or FSRS flags; give the same 0 Access
      # uses for "No" so the sub.program columns stay one type.
      ESRF = 0L, AZMP = 0L, FSRS = 0L,
      TransectNo = NA_integer_,
      TransectName = TrnsctName,
      ObserverName = NA_character_,   # two observers per survey, one per side:
                                      # see the sightings' SightingObserver
      PlatformClass = NA_integer_,
      WhatCount = NA_integer_,
      # Near edge: the narrower left truncation of the sides watched (m).
      TransNearEdge = dplyr::case_when(
        TransectSides == 0 ~ NA_real_,
        LeftTruncPort > 0 & LeftTruncStarboard > 0 ~ pmin(LeftTruncPort, LeftTruncStarboard),
        TRUE ~ pmax(LeftTruncPort, LeftTruncStarboard)),
      TransFarEdge = Width,
      Date = lubridate::floor_date(StartTime, "day"),
      Year = lubridate::year(Date),
      Month = lubridate::month(Date),
      Week = access.week(Date),
      Day = lubridate::yday(Date),
      CalcDurMin = as.numeric(difftime(EndTime, StartTime, units = "mins")),
      # Ground speed over the watch, knots (km / h / 1.852 km per nmi).
      PlatformSpeed = WatchLenKm / (CalcDurMin / 60) / 1.852,
      PlatformDir = NA_character_,
      PlatformDirDeg = watch.bearing(LatStart, LongStart, LatEnd, LongEnd),
      PlatformActivity = NA_integer_,
      ObsLen = round(CalcDurMin),
      Snapshot = NA, Experience = NA, Visibility = NA, SeaState = NA, Swell = NA,
      Windspeed = NA, Windforce = NA, WindDir = NA, Weather = NA, Glare = NA,
      IceType = NA, IceConc = NA, ObsSide = NA, ObsOutIn = NA,
      # Nominal survey altitude in metres, as ship ObsHeight is the nominal
      # eye height.
      ObsHeight = Altitude,
      ScanType = NA, ScanDir = NA) %>%
    dplyr::select(dplyr::all_of(ecsas.watch.cols), dplyr::all_of(ecsas.aerial.watch.cols)) %>%
    dplyr::arrange(StartTime)

  # --- 5. Sightings. Each observation goes to the watch of its transect whose
  # time span holds it, start included and end excluded so an observation on a
  # shared second belongs to the later watch. An observation on the very last
  # second of a chunk has no later watch, so a second pass allows the end.
  # Observations still unmatched fell inside a pause or outside the transect's
  # times; they are not on effort and are dropped, with a count.
  obs <- tabs$obs %>%
    dplyr::filter(AerialTransectID %in% transects$AerialTransectID)
  w.times <- dplyr::select(watches, AerialTransectID, WatchID, StartTime, EndTime)
  first.pass <- obs %>%
    dplyr::left_join(w.times,
                     dplyr::join_by(AerialTransectID, dplyr::between(ObsTime, StartTime, EndTime, bounds = "[)")),
                     relationship = "many-to-one") %>%
    dplyr::select(-StartTime, -EndTime)
  unmatched <- dplyr::filter(first.pass, is.na(WatchID)) %>% dplyr::select(-WatchID)
  second.pass <- unmatched %>%
    dplyr::left_join(w.times,
                     dplyr::join_by(AerialTransectID, dplyr::between(ObsTime, StartTime, EndTime, bounds = "[]")),
                     multiple = "first") %>%
    dplyr::select(-StartTime, -EndTime)
  obs <- dplyr::bind_rows(dplyr::filter(first.pass, !is.na(WatchID)), second.pass)
  n.off <- sum(is.na(obs$WatchID))
  if (n.off > 0) {
    message("ECSAS.extract: ", n.off, " aerial observations fall in a pause or outside",
            " their transect's times and are dropped")
    obs <- dplyr::filter(obs, !is.na(WatchID))
  }

  # Ship sighting columns. Columns that are per-observation in aerial surveys
  # but per-watch in ship ones (observer, glare, sea state) get their own
  # names, so that joining sightings to watches cannot collide with the
  # watch columns of the same meaning.
  #
  # Both lookups join with na_matches = "never". dplyr's default matches NA to
  # NA, and tblSpeciesInfo has 130 rows with no Alpha code (ECSAS 4.04), so an
  # aerial observation with no species code was copied 130 times, once per
  # such row (0.7.0; 258 extra sightings). relationship = "many-to-one" makes
  # a duplicated key in either lookup an error instead of more copies.
  sightings <- obs %>%
    dplyr::left_join(dplyr::select(species.info, -dplyr::any_of("English")), by = "Alpha",
                     na_matches = "never", relationship = "many-to-one") %>%
    dplyr::left_join(tabs$observers, by = c("Observer" = "ObserverID"),
                     na_matches = "never", relationship = "many-to-one") %>%
    dplyr::mutate(
      SurveyType = "Aerial",
      FlockID = AerialObsID,
      # The query's Distance is the bin's code letter; the ship columns hold
      # the code in DistanceCode and the distance in metres in Distance.
      DistanceCode = Distance,
      Distance = Distance_m,
      FlightDir = NA_integer_,
      InGroup = NA, GroupID = NA,
      SightingObserver = as.character(gsub(", ", "_", as.character(ObserverName))),
      SightingGlare = Glare,
      SightingSeaState = SeaState,
      Ice = Ice,
      SightingNotes = Notes,
      DistBegin = dist_begin,
      DistEnd = dist_end) %>%
    dplyr::select(dplyr::all_of(ecsas.sighting.cols), dplyr::all_of(ecsas.aerial.sighting.cols))

  list(watches = watches, sightings = sightings, gps.check = gps.check)
}

# Column sets, in output order. The first of each pair is exactly what
# ECSAS.extract() returns for ship watches and sightings; the second is what
# aerial rows add (NA for ship rows when both survey types are extracted).
ecsas.watch.cols <- c(
  "CruiseID", "CruiseNote", "DataSharing", "Program", "PlatformName", "Atlantic",
  "Quebec", "Arctic", "ESRF", "AZMP", "FSRS", "StartDate", "EndDate", "WatchID",
  "TransectNo", "ObserverName", "PlatformClass", "WhatCount", "TransNearEdge",
  "TransFarEdge", "DistMeth", "Date", "Year", "Month", "Week", "Day",
  "StartTime", "EndTime", "CalcDurMin", "LatStart", "LongStart", "LatEnd", "LongEnd",
  "PlatformSpeed", "PlatformDir", "PlatformDirDeg", "PlatformActivity", "ObsLen",
  "WatchLenKm", "WatchLenKmHow", "Snapshot", "Experience", "Visibility", "SeaState",
  "Swell", "Windspeed", "Windforce", "WindDir", "Weather", "Glare", "IceType",
  "IceConc", "ObsSide", "ObsOutIn", "ObsHeight", "ScanType", "ScanDir")
ecsas.aerial.watch.cols <- c(
  "SurveyType", "AerialTransectID", "TransectName", "StudyAreaName", "DsgnName",
  "TransectSides", "LeftTruncPort", "LeftTruncStarboard", "TotalWidthKm",
  "PositionSource")
ecsas.sighting.cols <- c(
  "FlockID", "WatchID", "Alpha", "English", "Latin", "Class", "Seabird", "Waterbird",
  "ObsLat", "ObsLong", "ObsTime", "Distance", "DistanceCode", "InTransect",
  "Association", "Behaviour", "FlightDir", "FlySwim", "Count", "Age", "Plumage",
  "Sex", "InGroup", "GroupID")
ecsas.aerial.sighting.cols <- c(
  "SurveyType", "SightingObserver", "Side", "Posn", "BlindWidth", "DistBegin",
  "DistEnd", "ObsAlt", "SightingGlare", "SightingSeaState", "Ice", "SightingNotes")


# Stack ship and aerial rows of the same table. Shared columns can come back
# from Access with different types in the two halves (integer against double,
# factor against character, a Yes/No as integer against logical, POSIXct in
# different time zones), which bind_rows() refuses or resolves in ways that
# change the ship rows. The ship rows are what ECSAS.extract() has always
# returned and what existing code reads, so wherever it can, the aerial column
# is converted to the ship column's type and the ship column is left exactly
# as a ship-only extraction gives it:
#
# * POSIXct: the aerial times are given the ship column's time zone, keeping
#   their clock readings. RODBC reads Access date-times as clock readings in
#   the session time zone, and ship code works from those readings (the time of
#   day of StartTime, say). bind_rows() would instead keep the instants and
#   show both halves in one zone, moving every ship clock reading by the UTC
#   offset: 16:45 became 19:15 in America/St_Johns (ECSASconnect 0.7.0-0.7.1).
# * integer ship column: logical aerial values become Access Yes/No, -1 for
#   TRUE and 0 for FALSE (InTransect: TRUE would otherwise become 1, which no
#   ship code reads as in transect); whole-number aerial values become integer.
#   Only aerial values that are not whole numbers widen both halves to double.
# * factor ship column, character aerial column: both become character and the
#   result a factor again, as before.
# * anything else: double if both are numeric or logical, otherwise character.
#
# @param ship,aerial Data frames, the ship and aerial rows of one table.
# @return One data frame, ship rows first.
ecsas.bind.survey.types <- function(ship, aerial) {
  refactor <- character(0)
  for (col in intersect(names(ship), names(aerial))) {
    a <- ship[[col]]
    b <- aerial[[col]]

    # Date-times, checked before the class test below because two POSIXct
    # columns have identical classes even when their zones differ.
    if (inherits(a, "POSIXct") && inherits(b, "POSIXct")) {
      tz.a <- attr(a, "tzone")
      if (is.null(tz.a)) tz.a <- ""
      # force_tz() keeps each clock reading and changes the zone; "" is the
      # session zone, which is what RODBC used for the ship half.
      aerial[[col]] <- lubridate::force_tz(b, tzone = tz.a[1])
      next
    }
    if (identical(class(a), class(b))) next

    # An all-NA column on one side takes the other side's type: indexing a
    # vector with NA gives NAs of that vector's own class (factor levels,
    # POSIXct zone and all). The aerial side is checked first so the ship
    # column keeps its type whenever it can.
    if (all(is.na(b))) { aerial[[col]] <- a[rep(NA_integer_, length(b))]; next }
    if (all(is.na(a))) { ship[[col]] <- b[rep(NA_integer_, length(a))]; next }

    if (is.integer(a) && (is.logical(b) || is.numeric(b))) {
      if (is.logical(b)) {
        # Access Yes/No: TRUE is -1, FALSE 0.
        aerial[[col]] <- ifelse(b, -1L, 0L)
        next
      }
      # Whole numbers in integer range fit the ship column as they are.
      whole <- is.na(b) | (b == round(b) & abs(b) <= .Machine$integer.max)
      if (all(whole)) {
        aerial[[col]] <- as.integer(b)
        next
      }
    }

    num <- function(x) is.numeric(x) || is.logical(x)
    if (num(a) && num(b)) {
      ship[[col]] <- as.numeric(a)
      aerial[[col]] <- as.numeric(b)
    } else {
      if (is.factor(a)) refactor <- c(refactor, col)
      ship[[col]] <- as.character(a)
      aerial[[col]] <- as.character(b)
    }
  }
  out <- dplyr::bind_rows(ship, aerial)
  for (col in refactor) out[[col]] <- factor(out[[col]])
  out
}
