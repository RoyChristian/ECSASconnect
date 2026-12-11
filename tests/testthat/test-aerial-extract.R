# Tests that every ECSAS.extract() filter works on aerial surveys.
#
# These need a real ECSAS database with aerial surveys in it. Set the
# environment variable ECSAS_TEST_DB to its full path to run them, e.g.
#   Sys.setenv(ECSAS_TEST_DB = "C:/.../Master_ECSAS_v_4.04.accdb")
# Without it they are skipped. Written against ECSAS 4.04 (2026-12-11).
#
# The approach: extract everything once, unfiltered, then check that each
# filtered extraction returns exactly the subset of that full extraction that
# the filter describes, computed independently here in R. No GPS folder is
# used (each extraction is then a few seconds), except in the last test.

db <- Sys.getenv("ECSAS_TEST_DB")
skip_if(db == "" || !file.exists(db), "ECSAS_TEST_DB not set to an ECSAS database")

# Aerial-only, individual tables, nothing filtered: distMeth "All" and
# intransect.only FALSE turn off the two filters that are on by default.
air <- function(...) {
  suppressMessages(ECSAS.extract(survey.type = "Aerial", ind.tables.only = TRUE,
                                 ecsas.path = db, ...))
}
full <- air(distMeth = "All", intransect.only = FALSE)

# Sorted watch IDs and flock IDs, for comparing sets.
wids <- function(x) sort(x$watches$WatchID)
fids <- function(x) sort(x$sightings$FlockID)

test_that("the unfiltered aerial extraction is consistent", {
  expect_gt(nrow(full$watches), 0)
  expect_true(all(full$watches$SurveyType == "Aerial"))
  expect_false(anyDuplicated(full$watches$WatchID) > 0)
  # One row per observation. 0.7.0 copied every observation with no species
  # code once per tblSpeciesInfo row with no Alpha code (NA matched NA).
  expect_false(anyDuplicated(full$sightings$FlockID) > 0)
  # Every sighting belongs to a watch that was returned.
  expect_true(all(full$sightings$WatchID %in% full$watches$WatchID))
})

test_that("years selects surveys by year, single or range", {
  y1 <- air(years = 2016, distMeth = "All", intransect.only = FALSE)
  expect_gt(nrow(y1$watches), 0)
  expect_identical(wids(y1), sort(full$watches$WatchID[full$watches$Year == 2016]))
  y2 <- air(years = c(2015, 2016), distMeth = "All", intransect.only = FALSE)
  expect_identical(wids(y2), sort(full$watches$WatchID[full$watches$Year %in% 2015:2016]))
  # Sightings follow their watches.
  expect_identical(fids(y2), sort(full$sightings$FlockID[full$sightings$WatchID %in% y2$watches$WatchID]))
})

test_that("cruise.ids selects aerial surveys by AerialSurveyID", {
  ids <- utils::head(unique(full$watches$CruiseID), 2)
  x <- air(cruise.ids = ids, distMeth = "All", intransect.only = FALSE)
  expect_setequal(unique(x$watches$CruiseID), ids)
  expect_identical(wids(x), sort(full$watches$WatchID[full$watches$CruiseID %in% ids]))
})

test_that("sub.program uses the aerial Atlantic / Quebec / Arctic flags", {
  q <- air(sub.program = "Quebec", distMeth = "All", intransect.only = FALSE)
  expect_identical(wids(q), sort(full$watches$WatchID[full$watches$Quebec != 0]))
  a <- air(sub.program = "Atlantic", distMeth = "All", intransect.only = FALSE)
  expect_identical(wids(a), sort(full$watches$WatchID[full$watches$Atlantic != 0]))
  # Several sub-programs are OR-ed together, as for ships.
  qa <- air(sub.program = c("Quebec", "Atlantic"), distMeth = "All", intransect.only = FALSE)
  expect_identical(wids(qa), sort(c(wids(q), wids(a))))
  # A sub-program aerial surveys do not have matches none, and the result is
  # an empty table with the usual columns, not an error.
  e <- air(sub.program = "ESRF", distMeth = "All", intransect.only = FALSE)
  expect_equal(nrow(e$watches), 0)
  expect_equal(nrow(e$sightings), 0)
  expect_identical(names(e$watches), names(full$watches))
})

test_that("distMeth selects aerial surveys by their distance method", {
  m <- sort(unique(full$watches$DistMeth))
  x <- air(distMeth = m[1], intransect.only = FALSE)
  expect_identical(wids(x), sort(full$watches$WatchID[full$watches$DistMeth == m[1]]))
  # A method no aerial survey uses.
  none <- air(distMeth = 1, intransect.only = FALSE)
  expect_equal(nrow(none$watches), 0)
})

test_that("lat and long select watches by start position", {
  lat <- c(46, 47.5)
  long <- c(-56, -53)
  x <- air(lat = lat, long = long, distMeth = "All", intransect.only = FALSE)
  w <- full$watches
  inside <- !is.na(w$LatStart) & !is.na(w$LongStart) &
    w$LatStart >= lat[1] & w$LatStart <= lat[2] &
    w$LongStart >= long[1] & w$LongStart <= long[2]
  expect_gt(sum(inside), 0)
  expect_identical(wids(x), sort(w$WatchID[inside]))
  expect_true(all(x$sightings$WatchID %in% x$watches$WatchID))
})

test_that("species and intransect.only select sightings, not watches", {
  sp <- c("NOFU", "DOVE")
  x <- air(species = sp, distMeth = "All", intransect.only = FALSE)
  expect_identical(wids(x), wids(full))
  expect_identical(fids(x), sort(full$sightings$FlockID[full$sightings$Alpha %in% sp]))
  # Lower-case codes are accepted, as for ships.
  expect_identical(fids(air(species = tolower(sp), distMeth = "All", intransect.only = FALSE)), fids(x))

  it <- air(distMeth = "All", intransect.only = TRUE)
  expect_true(all(it$sightings$InTransect))
  expect_identical(fids(it), sort(full$sightings$FlockID[full$sightings$InTransect]))
})

test_that("obs.keep and obs.exclude select sightings by their observer", {
  who <- names(sort(table(full$sightings$SightingObserver), decreasing = TRUE))[1]
  k <- air(obs.keep = who, distMeth = "All", intransect.only = FALSE)
  expect_gt(nrow(k$sightings), 0)
  expect_true(all(k$sightings$SightingObserver == who))
  ex <- air(obs.exclude = who, distMeth = "All", intransect.only = FALSE)
  expect_false(who %in% ex$sightings$SightingObserver)
  # Together the two account for every sighting with a named observer.
  named <- full$sightings$FlockID[!is.na(full$sightings$SightingObserver)]
  expect_setequal(c(fids(k), fids(ex)) %>% intersect(named), named)
})

test_that("include.empty.watches and the combined table behave as for ships", {
  with0 <- suppressMessages(ECSAS.extract(survey.type = "Aerial", years = 2016, ecsas.path = db))
  without0 <- suppressMessages(ECSAS.extract(survey.type = "Aerial", years = 2016,
                                             include.empty.watches = FALSE, ecsas.path = db))
  expect_equal(sum(is.na(without0$FlockID)), 0)
  expect_equal(nrow(without0) + sum(is.na(with0$FlockID)), nrow(with0))
})

test_that("filters apply to both survey types in one call", {
  both <- suppressMessages(ECSAS.extract(survey.type = c("Ship", "Aerial"), years = 2016,
                                         lat = c(44, 48), long = c(-67, -52),
                                         ind.tables.only = TRUE, ecsas.path = db))
  w <- both$watches
  expect_setequal(unique(w$SurveyType), c("Ship", "Aerial"))
  expect_true(all(w$Year == 2016))
  expect_true(all(w$LatStart >= 44 & w$LatStart <= 48 & w$LongStart >= -67 & w$LongStart <= -52))
  expect_true(is.character(w$WatchID))
  expect_true(all(both$sightings$WatchID %in% w$WatchID))
})

test_that("ship rows of a combined extraction are what a ship-only one returns", {
  # The same query both ways, as one table.
  args <- list(years = 2016, lat = c(44, 48), long = c(-67, -52), ecsas.path = db)
  ship <- suppressMessages(do.call(ECSAS.extract, args))
  both <- suppressMessages(do.call(ECSAS.extract, c(args, list(survey.type = c("Ship", "Aerial")))))
  expect_gt(sum(both$SurveyType == "Aerial"), 0)
  s <- droplevels(both[both$SurveyType == "Ship", names(ship)])
  # WatchID is the one column that must change type: aerial IDs are text.
  expect_true(is.character(s$WatchID))
  s$WatchID <- as.integer(s$WatchID)
  rownames(s) <- NULL
  rownames(ship) <- NULL
  # Equal values (an integer column widened to double for non-whole aerial
  # values, such as TransNearEdge, still compares equal) ...
  expect_equal(s, ship)
  # ... and the same clock readings in the same zone: 0.7.0-0.7.1 kept the
  # instants and showed them in UTC, which moved every ship time of day.
  for (v in c("Date", "StartTime", "EndTime", "ObsTime")) {
    expect_identical(attr(s[[v]], "tzone"), attr(ship[[v]], "tzone"))
    expect_identical(format(s[[v]]), format(ship[[v]]))
  }
  # Aerial InTransect in Access's Yes/No, as on the ship rows.
  a <- both[both$SurveyType == "Aerial", ]
  expect_true(all(a$InTransect %in% c(-1, 0, NA)))
  expect_true(any(a$InTransect %in% -1))
})

test_that("aerial.watch.len sets the GPS watch length", {
  gps <- Sys.getenv("ECSAS_TEST_GPS_DIR")
  skip_if(gps == "" || !dir.exists(gps), "ECSAS_TEST_GPS_DIR not set to a GPS track folder")
  w30 <- air(years = 2019, gps.dir = gps, distMeth = "All", intransect.only = FALSE)$watches
  w60 <- air(years = 2019, gps.dir = gps, aerial.watch.len = 60, distMeth = "All",
             intransect.only = FALSE)$watches
  g30 <- w30[w30$PositionSource == "GPS track", ]
  g60 <- w60[w60$PositionSource == "GPS track", ]
  expect_gt(nrow(g30), 0)
  # Every watch is the full length except the last of each on-effort stretch.
  expect_lte(max(g30$CalcDurMin), 0.5)
  expect_lte(max(g60$CalcDurMin), 1)
  expect_equal(stats::median(g60$CalcDurMin), 1)
  # Same effort either way, to rounding.
  expect_equal(sum(g60$WatchLenKm), sum(g30$WatchLenKm), tolerance = 1e-6)
})
