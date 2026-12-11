# Tests for the aerial GPS functions (ECSAS.read.gps.file, ECSAS.load.gps,
# ECSAS.check.aerial.gps). All on synthetic tracks written to a temporary
# folder, so they need no ECSAS database.

# A straight track flown due south at a constant 100 kn, one fix a second,
# starting at 47 N 54 W. 100 kn = 51.44 m/s; one degree of latitude is about
# 111.2 km here, so each second moves 51.44 / 111200 degrees.
make.track <- function(n = 600, t0 = as.POSIXct("2020-02-24 15:00:00", tz = "UTC")) {
  step.deg <- 100 * 1852 / 3600 / 111200
  data.frame(datetime = t0 + 0:(n - 1),
             lat = 47 - (0:(n - 1)) * step.deg,
             long = -54,
             alt = 61)
}

# Write a track as a headerless CSV (time, lat, long, alt), the layout of
# ECSAS's own track exports.
write.headerless <- function(trk, path) {
  utils::write.table(data.frame(format(trk$datetime, "%Y-%m-%dT%H:%M:%SZ"),
                                trk$lat, trk$long, trk$alt),
                     path, sep = ",", row.names = FALSE, col.names = FALSE, quote = FALSE)
}

test_that("headerless and headed CSVs read to the same fixes", {
  d <- withr::local_tempdir()
  trk <- make.track(10)
  write.headerless(trk, file.path(d, "a.csv"))
  # A header with different names and column order, as another logger might write.
  utils::write.csv(data.frame(Latitude = trk$lat, Longitude = trk$long,
                              Time = format(trk$datetime, "%Y-%m-%d %H:%M:%S"),
                              Elevation = trk$alt),
                   file.path(d, "b.csv"), row.names = FALSE)
  a <- ECSAS.read.gps.file(file.path(d, "a.csv"))
  b <- ECSAS.read.gps.file(file.path(d, "b.csv"))
  expect_equal(a$datetime, trk$datetime)
  expect_equal(a[c("datetime", "lat", "long", "alt")], b[c("datetime", "lat", "long", "alt")])
  expect_identical(lubridate::tz(a$datetime), "UTC")
})

test_that("an unreadable row or projected coordinates stop the read", {
  d <- withr::local_tempdir()
  writeLines(c("2020-02-24T15:00:00Z,47,-54", "2020-02-24T15:00:01Z,abc,-54"), file.path(d, "bad.csv"))
  expect_error(ECSAS.read.gps.file(file.path(d, "bad.csv")), "unreadable")
  # UTM metres in place of degrees. (Swapped lat/long around Newfoundland,
  # -54 and 47, is still a valid position and cannot be caught here.)
  writeLines(c("2020-02-24T15:00:00Z,5205000,300000"), file.path(d, "utm.csv"))
  expect_error(ECSAS.read.gps.file(file.path(d, "utm.csv")), "out of range")
})

test_that("ECSAS.load.gps keeps a repeated second once, and stops on a conflict", {
  d <- withr::local_tempdir()
  trk <- make.track(20)
  write.headerless(trk[1:15, ], file.path(d, "a.csv"))
  write.headerless(trk[10:20, ], file.path(d, "b.csv"))   # seconds 10-15 repeated
  g <- ECSAS.load.gps(d, verbose = FALSE)
  expect_equal(nrow(g), 20)
  expect_equal(g$datetime, trk$datetime)
  expect_equal(sum(attr(g, "files")$repeats), 6)

  # The same second 1 km away in another file is a conflict.
  moved <- trk[12, ]
  moved$lat <- moved$lat + 0.01
  write.headerless(moved, file.path(d, "c.csv"))
  expect_error(ECSAS.load.gps(d, verbose = FALSE), "more than 1 m apart")
})

test_that("a logger stall is flagged and interpolated back onto the line", {
  trk <- make.track(600)
  truth <- trk
  # Stall: from second 200 the logger creeps at 5 m/s for 120 s, then the
  # next fix catches up. Seconds 201-320 are bunched; 321 is the jump.
  creep <- 5 / 111200
  idx <- 201:320
  trk$lat[idx] <- trk$lat[200] - (idx - 200) * creep
  transects <- data.frame(AerialSurveyID = 1L, AerialTransectID = 10L,
                          StartDateTime = trk$datetime[1], EndDateTime = trk$datetime[600])
  pauses <- data.frame(TransectID = integer(0),
                       PauseDateTime = as.POSIXct(character(0), tz = "UTC"),
                       ResumeDateTime = as.POSIXct(character(0), tz = "UTC"))
  chk <- ECSAS.check.aerial.gps(trk, transects, pauses)
  s <- chk$seconds
  expect_true(all(s$flag[idx] == "bunched"))
  expect_equal(s$flag[321], "jump")
  expect_equal(chk$transects$coverage, "covered")
  expect_equal(chk$transects$n_missing, 0)
  # Repaired positions lie on the true line to well under a metre.
  err <- geosphere::distGeo(cbind(s$long, s$lat), cbind(truth$long, truth$lat))
  expect_lt(max(err), 1)
  expect_true(all(chk$runs$interpolated))
})

test_that("a turn is not filled with a straight line, and pauses are left alone", {
  trk <- make.track(300)
  # Seconds 100-160 missing, and the aircraft comes back past where it was:
  # the straight-line speed between the anchors is far below flight speed.
  trk$lat[161:300] <- trk$lat[100] + (trk$lat[161:300] - trk$lat[161]) * -1
  trk <- trk[-(101:160), ]
  transects <- data.frame(AerialSurveyID = 1L, AerialTransectID = 10L,
                          StartDateTime = trk$datetime[1],
                          EndDateTime = trk$datetime[nrow(trk)])
  no.pause <- data.frame(TransectID = integer(0),
                         PauseDateTime = as.POSIXct(character(0), tz = "UTC"),
                         ResumeDateTime = as.POSIXct(character(0), tz = "UTC"))
  chk <- ECSAS.check.aerial.gps(trk, transects, no.pause, max.interp.s = 100)
  expect_gt(chk$transects$n_missing, 0)
  expect_equal(chk$transects$coverage, "partial")

  # The same gap inside a recorded pause is not a gap at all.
  pause <- data.frame(TransectID = 10L,
                      PauseDateTime = trk$datetime[100],
                      ResumeDateTime = trk$datetime[101])
  chk2 <- ECSAS.check.aerial.gps(trk, transects, pause, max.interp.s = 100)
  expect_equal(chk2$transects$n_missing, 0)
  expect_equal(chk2$transects$n_gap, 0)
})
