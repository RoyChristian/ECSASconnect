#'@export
#'@title Extract data from ECSAS database
#'
#'@description This function will connect to the Access database, create a
#'  series of queries and import the desired information in a data frame.
#'
#'@param species \[character, default: \sQuote{NULL}]\cr Optional. Alpha code (or vector
#'  of Alpha codes, e.g., c("COMU,"TBMU", "UNMU")) for the species desired in
#'  the extraction.
#'@param years \[integer, default: \sQuote{NULL}]\cr Optional. Either a single year or a
#'  vector of two years denoting "from" and "to" (inclusive).
#'@param cruise.ids \[integer, default: \sQuote{NULL}]\cr Optional. Integer vector of cruise ID's to extract.
#'@param lat \[numeric(2), default: \sQuote{\code{c(-90, 90)}}] \cr Vector of two numbers
#'  giving the southern and northern limits of the range desired.
#'@param long \[numeric(2), default: \sQuote{\code{c(-180, 180)}}] \cr Vector of two
#'  numbers giving the western and eastern limits of the range desired. Note
#'  that west longitude values must be negative.
#'@param obs.keep \[character, default: \sQuote{NA}]\cr Names of the observers to keep for
#'  the extraction. Name format: Surname_FirstName (eg: "Bolduc_Francois").
#'@param obs.exclude \[character, default: \sQuote{NA}]\cr Name of the observer to exclude
#'  for the extraction. Name format: Surname_FirstName (eg: "Bolduc_Francois").
#'@param sub.program
#'  \[character, default: \sQuote{\code{c("All","Atlantic","Quebec","Arctic","ESRF","AZMP","FSRS")}}]\cr
#'   From which sub.program the extraction must be made. \sQuote{\code{All}}
#'  subprograms will include the observations made in the PIROP program.
#'@param intransect DEPRECATED - please use \code{intransect.only.}
#'@param intransect.only \[logical(1), default: \sQuote{TRUE}]\cr If TRUE, return only
#'  observations coded as "In Transect", otherwise return all observations. See
#'  the ECSAS survey protocol for more details:
#'
#'  Gjerdrum, C., D.A. Fifield, and S.I. Wilhelm. 2012. Eastern Canada Seabirds
#'  at Sea (ECSAS) standardized protocol for pelagic seabird surveys from moving
#'  and stationary platforms. Canadian Wildlife Service Technical Report Series
#'  No. 515. Atlantic Region. vi + 37 pp.
#'@param distMeth \[integer or character, default: \sQuote{\code{c(14,20)}}]\cr Integer(s)
#'  specifying the distance sampling method code(s) (see tblWatch.DistMeth in
#'  ECSAS). Acceptable values are a single integer, a vector of integers, or
#'  \sQuote{\code{All}}. The default will includes all watches with
#'  perpendicular distances for both flying and swimming birds. If
#'  \sQuote{\code{All}}, then observations from all distance sampling methods
#'  will be returned, which may include observations from the PIROP program if
#'  no other options preclude this.
#'@param ind.tables.only \[logical(1), default: \sQuote{FALSE}]\cr Indicates if two
#'  individual tables for watch/cruise, and observations should be returned
#'  rather than a single table with all columns combined. See Value section.
#'@param include.empty.watches \[logical(1), default: \sQuote{TRUE}]\cr If \sQuote{TRUE},
#'  the output will contain a single row for each watch which contained no observations of the
#'  requested species, in addition to the rows for each observation. These so-called
#'  "zero" rows are distinguished by an \sQuote{NA} value in the \sQuote{FlockID} column.
#'  If \sQuote{FALSE}, the output only contains rows for the observations.
#'@param ecsas.path \[character, default: \sQuote{NULL}]\cr Full path name to the ECSAS
#'  database. If NULL, the path is built from \code{ecsas.drive} and
#'  \code{ecsas.file}.
#'@param ecsas.drive
#'  \[character, default: \sQuote{\code{"C:/Users/christian/Dropbox/ECSAS"}}]\cr Path to
#'  folder containing the ECSAS Access database. The default value is likely no
#'  longer useful and should be deprecated.
#'@param ecsas.file  \[character, default: \sQuote{\code{"Master ECSAS_backend v
#'  3.31.mdb"}}]\cr Name of the ECSAS Access database file. The default value is
#'  likely no longer useful and should be deprecated. Only used in \code{ecsas.path}
#'  is \code{NULL}.
#'@param channel \[optional, default: \sQuote{NULL}]\cr An existing open RODBC channel to the ECSAS database.
#'  Ignored if either \code{ecsas.path} or \code{ecsas.drive} and \code{ecsas.file} are provided.
#'@param survey.type \[character, default: \sQuote{\code{"Ship"}}]\cr Which surveys to
#'  extract: \code{"Ship"}, \code{"Aerial"} or both. With the default the
#'  result is exactly what earlier versions returned. See the Aerial surveys
#'  section.
#'@param gps.dir \[character(1), default: \sQuote{NULL}]\cr Optional folder of aerial
#'  GPS track files, read with \code{\link{ECSAS.load.gps}} (any mix of GPX and
#'  CSV, with or without a header). Used only for aerial surveys. Without it,
#'  or for transects it does not fully cover, aerial watches are placed from
#'  the transect end points in the database.
#'@param aerial.watch.len \[numeric(1), default: \sQuote{30}]\cr Length in seconds
#'  of the aerial watches cut from transects that have a GPS track.
#'@param gps.min.kn,gps.max.kn \[numeric(1), default: \sQuote{40}, \sQuote{200}]\cr
#'  Plausible aircraft ground speed in knots; GPS steps outside it are
#'  repaired. See \code{\link{ECSAS.check.aerial.gps}}.
#'@param gps.max.interp.s \[integer(1), default: \sQuote{600}]\cr Longest run of
#'  bad GPS seconds that may be interpolated.
#'
#'@details
#' Using the default values of \code{intransect.only = TRUE} and 
#' \code{distMeth = c(14,20)} has the side-effect of excluding data collected
#' under the old PIROP protocl. To include these data, set \code{intransect.only
#' = FALSE} and \code{distMeth = "All"}.
#'
#'
#'The distance traveled during the watch is returned in the column
#'\code{WatchLenKm}. If lat/long coordinates are available for both the start
#'and end locations of the watch, then it is calculated as the shortest distance
#'between these two points on the WGS84 ellipsoid using [geosphere::distGeo()]
#'and, in this case, \code{WatchLenKmHow} will contain \code{"distGeo"}.
#'Otherwise \code{WatchLenKm} is calculated as the \code{PlatformSpeed *
#'CalcDurMin} where \code{CalcDurMin} is the length of the watch in minutes
#'computed from start and end times. In this case, \code{WatchLenKmHow} will
#'contain \code{"Dead Reckoning"}.
#'
#'@section Aerial surveys:
#'  Aerial surveys live in their own tables (\code{tblAerial*}), and the
#'  database holds only each transect's two end points and the aircraft's
#'  position at each pause and resume. Each transect is cut at its pauses into
#'  on-effort stretches. Then:
#'  \itemize{
#'    \item where \code{gps.dir} gives a track covering every second of the
#'      transect (after \code{\link{ECSAS.check.aerial.gps}} has repaired
#'      stalls, bunched fixes and jumps), each stretch is cut into
#'      \code{aerial.watch.len}-second watches whose ends are the track's fixes
#'      at those seconds and whose \code{WatchLenKm} is the along-track
#'      distance (\code{WatchLenKmHow = "GPS track"});
#'    \item otherwise each stretch is one watch, placed from the transect's
#'      end points and pause/resume positions, its \code{WatchLenKm} the
#'      straight line between them (\code{WatchLenKmHow = "distGeo"}).
#'  }
#'  \code{PositionSource} says which (\code{"GPS track"} or
#'  \code{"Transect ends"}).
#'
#'  Aerial rows have the ship columns, with these mappings: \code{CruiseID} is
#'  the \code{AerialSurveyID}; \code{CruiseNote} the survey's notes;
#'  \code{PlatformName} the aircraft type; \code{PlatformSpeed} (knots) and
#'  \code{PlatformDirDeg} are computed from the watch's ends;
#'  \code{ObsHeight} is the survey's nominal altitude (m); \code{TransFarEdge}
#'  is the survey's strip width per side (m) and \code{TransNearEdge} the
#'  narrower left truncation of the sides watched (m); \code{FlockID} is the
#'  \code{AerialObsID}; \code{Distance} is the midpoint (m) of the
#'  observation's distance bin after left truncation and \code{DistanceCode}
#'  the bin's code. Ship-only columns (platform class and activity, watch-level
#'  weather, which aerial surveys record per observation) are \code{NA}.
#'  Aerial-only columns are added: \code{SurveyType}, \code{AerialTransectID},
#'  \code{TransectName}, \code{StudyAreaName}, \code{DsgnName},
#'  \code{TransectSides}, \code{LeftTruncPort}, \code{LeftTruncStarboard},
#'  \code{TotalWidthKm}, \code{PositionSource} on watches, and
#'  \code{SurveyType}, \code{SightingObserver}, \code{Side}, \code{Posn},
#'  \code{BlindWidth}, \code{DistBegin}, \code{DistEnd}, \code{ObsAlt},
#'  \code{SightingGlare}, \code{SightingSeaState}, \code{Ice},
#'  \code{SightingNotes} on sightings. When both survey types are extracted,
#'  ship rows get \code{SurveyType = "Ship"} and \code{NA} in the other
#'  aerial-only columns, and \code{WatchID} becomes character in both (aerial
#'  watch IDs are \code{<AerialTransectID>_<stretch>_<n>}). Otherwise the ship
#'  rows are exactly what a ship-only extraction returns: the aerial values
#'  take the ship columns' types. Aerial date-times are given the ship time
#'  zone with their clock readings kept, aerial \code{InTransect} becomes
#'  Access's -1/0, and whole-number aerial values become integer. A ship
#'  column is widened to double only where the aerial values are not whole
#'  numbers (\code{TransNearEdge}, say).
#'
#'  The filters apply to aerial surveys as follows: \code{years},
#'  \code{cruise.ids} (matched against \code{AerialSurveyID}),
#'  \code{sub.program} (aerial surveys carry only the Atlantic, Quebec and
#'  Arctic flags) and \code{distMeth} select surveys; \code{lat}/\code{long}
#'  select watches by their start position, as for ships; \code{species},
#'  \code{intransect.only}, \code{obs.keep} and \code{obs.exclude} select
#'  sightings (aerial observers are recorded per sighting, not per watch).
#'  Observations that fall inside a pause are not on effort and are dropped.
#'  All aerial times are UTC.
#'
#'  When \code{gps.dir} is given, the result carries the GPS check (the list
#'  \code{\link{ECSAS.check.aerial.gps}} returns) as the attribute
#'  \code{"aerial.gps.check"}.
#'
#'@return By default the function will produce a data frame that contains all
#'  the pertinent information. Note that watches with no observations (the so
#'  called "zeros" are included by default).
#'
#'  If \code{ind.tables.only} is \code{FALSE} (the default), then a single
#'  dataframe is returned containing all pertinent cruise, watch and sightings
#'  table info for each observation. If a given watch had no observations, then
#'  sighting related fields will be \code{NA}.
#'
#'  If \code{ind.tables.only} is \code{TRUE}, then a list is returned with the
#'  following elements:
#'
#'  \tabular{ll}{ \code{watches} \tab the combined columns from the watch and
#'  cruise tables only.\cr \code{sightings}\tab the columns from the sightings
#'  table only. }
#'
#'  Note it is not currently possible to extract the watch and cruise tables
#'  separately.
#'
#'@section Author:Christian Roy, Dave Fifield
#'
#'@seealso \code{\link{QC.extract}}

# debugging
# rm(list=ls())
# years <- c(2016)
# lat <- c(39.33489,74.65058)
# long <- c(-90.50775,-38.75887)
# sub.program <- "Atlantic"
# ecsas.drive <- "C:/Users/fifieldd/Documents/Offline/R/ECSASconnect Fresh/Test"
# ecsas.file <- "Master ECSAS v 3.51.mdb"
# intransect <- T
# distMeth <- 14
# species <- c("ATPU")
# obs.exclude <- NA
# obs.keep <- NA

ECSAS.extract <-  function(species = NULL, 
                           years = NULL, 
                           cruise.ids = NULL,
                           lat = c(-90,90), 
                           long = c(-180, 180), 
                           obs.keep = NA, 
                           obs.exclude = NA,
                           sub.program = c("All","Atlantic","Quebec","Arctic","ESRF","AZMP","FSRS"), 
                           intransect = NULL,
                           intransect.only = TRUE,
                           distMeth = c(14, 20),
                           ind.tables.only = FALSE,
                           include.empty.watches = TRUE,
                           ecsas.path = NULL,
                           ecsas.drive = "C:/Users/christian/Dropbox/ECSAS", 
                           ecsas.file = "Master ECSAS_backend v 3.31.mdb",
                           channel = NULL,
                           survey.type = "Ship",
                           gps.dir = NULL,
                           aerial.watch.len = 30,
                           gps.min.kn = 40,
                           gps.max.kn = 200,
                           gps.max.interp.s = 600
                           ) {

  if(!missing(intransect))
    stop("Function argument 'intransect' is deprecated - please use intransect.only instead.")
  
  # check args
  coll = checkmate::makeAssertCollection()
  
  checkmate::assert(
    checkmate::check_null(species),
    check_species_codes(species), 
    add = coll
  )
  
  checkmate::assert(
    checkmate::check_null(years),
    checkmate::check_integerish(years, any.missing = FALSE, len = 1),
    checkmate::check_integerish(years, any.missing = FALSE, len = 2, sorted = TRUE),
    add = coll
  )

  checkmate::assert(
    checkmate::check_null(cruise.ids),
    checkmate::check_integerish(cruise.ids, any.missing = FALSE),
    add = coll
  )

  checkmate::assert_numeric(lat, any.missing = FALSE, len = 2, sorted = TRUE, add = coll)
  checkmate::assert_numeric(long, any.missing = FALSE, len = 2, sorted = TRUE, add = coll)
  checkmate::assert_character(obs.keep, min.len = 1, add = coll)
  checkmate::assert_character(obs.exclude, min.len = 1, add = coll)
  checkmate::assert_subset(sub.program, eval(formals()$sub.program), add = coll)
  checkmate::assert_logical(intransect.only, len = 1, any.missing = FALSE, add = coll)
  
  checkmate::assert(
    checkmate::check_integerish(distMeth, any.missing = FALSE, min.len = 1), 
    checkmate::check_choice(distMeth, "All" ),
    add = coll
  )

  checkmate::assert(
    checkmate::check_null(ind.tables.only),
    checkmate::check_logical(ind.tables.only, any.missing = FALSE, len = 1),
    add = coll
  )
  
  checkmate::assert(
    checkmate::check_null(include.empty.watches),
    checkmate::check_logical(include.empty.watches, any.missing = FALSE, len = 1),
    add = coll
  )
  
  checkmate::assert_character(survey.type, min.len = 1, any.missing = FALSE, add = coll)
  checkmate::assert_subset(survey.type, c("Ship", "Aerial"), add = coll)
  checkmate::assert(
    checkmate::check_null(gps.dir),
    checkmate::check_directory_exists(gps.dir, access = "r"),
    add = coll
  )
  checkmate::assert_number(aerial.watch.len, lower = 1, add = coll)
  checkmate::assert_number(gps.min.kn, lower = 0, add = coll)
  checkmate::assert_number(gps.max.kn, lower = 0, add = coll)
  checkmate::assert_count(gps.max.interp.s, positive = TRUE, add = coll)

  checkmate::reportAssertions(coll)

  do.ship <- "Ship" %in% survey.type
  do.aerial <- "Aerial" %in% survey.type
  if (!is.null(gps.dir) && !do.aerial)
    warning("ECSAS.extract: gps.dir is used only for aerial surveys; add \"Aerial\" to survey.type")
  
  # initialize various SQL sub-clauses here. Simplifies if-then-else logic below.
  intransect.selection <- ""  
  year.selection <- ""
  cruise.ids.selection <- ""
  sp.selection <- ""
  distMeth.selection <- ""
  selected.sub.program <- ""
    
  # If no subprogram is specified then just leave sub-program out of it, which
  # allows sub-program to be blank. Prior to version 0.6.8 it would only return
  # watches where one of these was true.
  sub.program.names <- c("Atlantic","Quebec","Arctic","ESRF","AZMP","FSRS")
  if(any(is.na(match(sub.program, c(sub.program.names, "All"))))){
     stop(paste("Unknown sub.program(s) specified. Sub-program should be one of: ",
                paste(sub.program.names, collapse=" "), "or All"))
  }
  # Not sure how to make it check for all argument names
  sub.program <- match.arg(sub.program, several.ok = TRUE) 
  
  # If "All" is still in sub.program at this point then include all sub.programs
  # in results, which just means not including anything in the sql WHERE clause
  # for sub.program. Note that there are some cruises where none of the
  # sub.programs is TRUE. 
  #
  # "All" will be in sub.program when we get here either because it was
  # there by default (and thus no sub.program was supplied by user), or because
  # the user passed a sub.program arg which contains "All".
  if(!any(sub.program == "All")){
    selected.sub.program <- paste0("AND (", 
                                  paste0(
                                     paste0("(tblCruise.", sub.program[sub.program != "All"], ") = TRUE"), 
                                      collapse=" OR "
                                     ), 
                                  ")")
  }

  # Get channel
  ch <- ecsas.get.channel(ecsas.path, channel)
  
  # generic where-clause start and end. "1=1" is a valid expression that does
  # nothing but is syntactically correct in case there are no other where
  # conditions.
  where.start <-  "WHERE ((1=1)"
  where.end <- ")"

  # Write SQL selection for intransect birds
  if(intransect.only){
    intransect.selection <- "AND ((tblSighting.InTransect)=True)"
  }

  # write SQL selection for latitude and longitude
  lat.selection <-  paste("AND ((tblWatch.LatStart)>=", lat[1], " And (tblWatch.LatStart)<=", lat[2], ")", sep="")
  long.selection <- paste("AND ((tblWatch.LongStart)>=", long[1], " And (tblWatch.LongStart)<=", long[2], ")", sep="")

  # SQL for distMeth. 
  #
  # This is tricky...
  # Due to lazy evaluation, the second clause in the if-statement will only 
  #  ever be evaluated when length(distMeth) == 1, thus the second clause
  #  makes sense and doesn't need any(..) wrapped around it.
  # 
  # distMeth can be:
  #     a single number - if-statement executes,
  #     a vector of numbers, - if-statement executes,
  #     "All" - if-satement doesn't execute and thus distMeth is unconstrained.
  if (length(distMeth) != 1 || distMeth != "All"){
    distMeth.selection <- paste0("AND (",
                            paste0(
                              paste0("(tblWatch.DistMeth)=", distMeth), 
                            collapse = " OR "), ")")
  }

  # Deal with cruise.ids if supplied
  if (!is.null(cruise.ids)) {
  cruise.ids.selection <- paste0("AND (",
                            paste0(
                              paste0("(tblWatch.CruiseID)=", cruise.ids), 
                            collapse = " OR "), ")")
  }
  
  #write SQL selection for year
  if (!missing(years) && !is.null(years)) { # Years provided and not null?
    if(length(years) == 1)
      year.selection <- paste0("AND ((DatePart('yyyy',[Date])) = ", years, ")")
    else if (length(years) == 2)
      year.selection <- paste0("AND ((DatePart('yyyy',[Date]))Between ", years[1], " And ", years[2], ")")
    else
      stop("Years must be either a single number or a vector of two numbers.")
  }

  # SQL query to import the species table. Just go ahead and import whole thing
  # since it's short (~600 rows)
  query.species <- paste(
    paste(
      "SELECT tblSpeciesInfo.Alpha",
      "tblSpeciesInfo.English",
      "tblSpeciesInfo.Latin",
      "tblSpeciesInfo.Class",
      "tblSpeciesInfo.Seabird",
      "tblSpeciesInfo.Waterbird",      
      "tblSpeciesInfo.SpecInfoID",
      sep = ", "
    ),
    "FROM tblSpeciesInfo",
    sep = " "
  )

  # Execute query for species.  
  speciesInfo <-  RODBC::sqlQuery(ch$channel, query.species) %>% 
    ensure_data_is_returned 
    
  # handle species specification
  if (!missing(species)) {
    ### Make sure that species is in capital letters
    species <- toupper(species)

    ### make sure the species are in the database.
    wrong.sp <- species[!(species %in% speciesInfo$Alpha)]
    if (length(wrong.sp) > 0){
        if(length(wrong.sp) == 1){
          stop(paste("species code", wrong.sp, "is not included in the database", sep = " "))
        }else{
          stop(paste("species codes", paste(wrong.sp, collapse = " and "), "are not included in the database", sep = " "))
      }
    }

    # Form the WHERE clause that is based on the species number instead of the
    # alpha code
    spec.ids <- dplyr::filter(speciesInfo, Alpha %in% species) %>% 
      dplyr::pull("SpecInfoID")
    spec.clauses <- paste0(paste0("(tblSighting.SpecInfoID)=", spec.ids, sep = ""), collapse = " Or ")
    sp.selection <- paste("AND (", spec.clauses, ")", sep = "")
  } 

  # Write the query to import the table for sighting
  query.sighting <-  paste(paste("SELECT tblSighting.WatchID",
                                "tblSighting.SpecInfoID",
                                "tblSighting.FlockID",
                                "tblSighting.ObsLat",
                                "tblSighting.ObsLong",
                                "tblSighting.ObsTime",
                                "tblSighting.Distance AS [DistanceCode]",
                                "tblSighting.InTransect",
                                "tblSighting.Association",
                                "tblSighting.Behaviour",
                                "tblSighting.FlightDir",
                                "tblSighting.FlySwim",
                                "tblSighting.Count",
                                "tblSighting.Age",
                                "tblSighting.Plumage",
                                "tblSighting.Sex",
                                "tblSighting.InGroup",
                                "tblSighting.GroupID",
                                "tblWatch.LatStart",
                                "tblWatch.LongStart",
                                "tblWatch.Date", sep=", "),
                        "FROM tblWatch INNER JOIN tblSighting ON tblWatch.WatchID = tblSighting.WatchID",
                        paste(where.start,
                               lat.selection,
                               long.selection,
                               sp.selection,
                               intransect.selection,
                               distMeth.selection,
                               year.selection,
                               cruise.ids.selection,
                               where.end,
                               sep = " "
                        )
                    )

  #Write the query to import the watches table
  query.watches <-  paste(paste("SELECT tblWatch.CruiseID",
                                "tblCruise.Program",
                                "tblCruise.[Start Date] AS [StartDate]",
                                "tblCruise.[End Date] AS [EndDate]",
                                "tblCruise.DataSharing",
                                "tblWatch.WatchID",
                                "tblWatch.TransectNo",
                                "tblWatch.PlatformClass",
                                "tblWatch.WhatCount",
                                "tblWatch.TransNearEdge",
                                "tblWatch.TransFarEdge",
                                "tblWatch.DistMeth",
                                "tblWatch.Observer AS [ObserverID]",
                                "tblWatch.Observer2 AS [Observer2ID]",
                                "tblWatch.Date AS [Date]",
                                "tblWatch.StartTime",
                                "tblWatch.EndTime",
                                "tblWatch.LatStart",
                                "tblWatch.LongStart",
                                "tblWatch.LatEnd",
                                "tblWatch.LongEnd",
                                "tblWatch.PlatformSpeed",
                                "tblWatch.PlatformDir",
                                "tblWatch.PlatformDirDeg",
                                "tblWatch.ObsLen",
                                "tblWatch.PlatformActivity",
                                "tblWatch.Snapshot",
                                "tblWatch.ObservationType AS [Experience]",
                                "tblCruise.PlatformType AS [PlatformTypeID]",
                                "tblCruise.PlatformName AS [PlatformID]",
                                "tblWatch.Visibility",
                                "tblWatch.SeaState",
                                "tblWatch.Windspeed",
                                "tblWatch.Windforce",
                                "tblWatch.WindDir",
                                "tblWatch.Weather",
                                "tblWatch.Glare",
                                "tblWatch.Swell",
                                "tblWatch.IceType",
                                "tblWatch.IceConc",
                                "tblWatch.ObsSide",
                                "tblWatch.ObsOutIn",
                                "tblWatch.ObsHeight",
                                "tblWatch.ScanType",
                                "tblWatch.ScanDir",
                                "tblCruise.Atlantic",
                                "tblCruise.Quebec",
                                "tblCruise.Arctic",
                                "tblCruise.ESRF",
                                "tblCruise.AZMP",
                                "tblCruise.FSRS",
                                "DatePart('yyyy',[Date]) AS [Year]",
                                "DatePart('m',[Date]) AS [Month]",
                                "DatePart('ww',[Date]) AS Week",
                                "DatePart('y',[Date]) AS [Day]", sep = ", "),
                          "FROM tblCruise INNER JOIN tblWatch ON tblCruise.CruiseID = tblWatch.CruiseID",
                          paste(where.start,
                                lat.selection,
                                long.selection,
                                #"AND ((([PlatformSpeed]*[ObsLen]/60*1.852)) Is Not Null And (([PlatformSpeed]*[ObsLen]/60*1.852))>0)",
                                distMeth.selection,
                                cruise.ids.selection,
                                selected.sub.program,
                                year.selection,
                                where.end,
                                sep=" "),
                          sep=" ")

  # Import all the tables needed. The ship queries run only when ship surveys
  # are wanted; the aerial tables are read on the same channel, before it is
  # closed.
  if (do.ship) {
    sightings <- RODBC::sqlQuery(ch$channel, query.sighting) %>% ensure_data_is_returned 
    watches <- RODBC::sqlQuery(ch$channel, query.watches) %>% ensure_data_is_returned 
  }
  if (do.aerial)
    aerial.tabs <- ecsas.read.aerial.tables(ch$channel)
  cruise.notes <- RODBC::sqlFetch(ch$channel, "tblCruiseNotes") %>% 
    ensure_data_is_returned %>% 
    dplyr::rename(CruiseNote = Note)
  distance <- RODBC::sqlFetch(ch$channel, "lkpDistanceCenters") %>% ensure_data_is_returned 
  observer <- RODBC::sqlFetch(ch$channel, "lkpObserver") %>% ensure_data_is_returned 
  platform.name <- RODBC::sqlFetch(ch$channel, "lkpPlatform") %>% 
    ensure_data_is_returned %>% 
    dplyr::rename(PlatformName = PlatformText)
  platform.activity <- RODBC::sqlFetch(ch$channel, "lkpPlatformType") %>% ensure_data_is_returned 
  seastates <- RODBC::sqlFetch(ch$channel, "lkpSeastate") %>% ensure_data_is_returned 
  
  #close connection
  if (!ch$leave.open) RODBC::odbcClose(ch$channel)

  if (do.ship) {
  # Calculate watch length in km via dead reckoning if start and end positions
  # are not avail, otherwise use ellipsoid method. Note use of more accurate
  # CalcDurMin rather than the (integer) ObsLen.
  watches  %<>% 
    dplyr::mutate(CalcDurMin = as.numeric(difftime(EndTime, StartTime, units = "mins")),
      WatchLenKm = dplyr::case_when(
        is.na(LatStart) | is.na(LongStart) | is.na(LatEnd) | is.na(LongEnd) ~ 
                                                (PlatformSpeed * (CalcDurMin / 60) * 1.852),
        TRUE ~ geosphere::distGeo(cbind(LongStart, LatStart), cbind(LongEnd,  LatEnd))/1000),
      WatchLenKmHow = dplyr::case_when(
        is.na(LatStart) | is.na(LongStart) | is.na(LatEnd) | is.na(LongEnd) ~ "Dead Reckoning",
                                                                       TRUE ~ "distGeo")
      ) %>% 
    dplyr::rename(SeaStateID = SeaState) %>% 
    dplyr::left_join(seastates, by="SeaStateID") %>% 
    dplyr::left_join(observer, by = "ObserverID") %>% 
    dplyr::left_join(platform.name, by = "PlatformID") %>% 
    dplyr::left_join(platform.activity, by = "PlatformTypeID") %>% 
    dplyr::left_join(cruise.notes, by = "CruiseID") %>% 
    dplyr::mutate(ObserverName = as.factor(gsub(", " , "_", as.character(ObserverName)))) %>% 
    dplyr::select(CruiseID, CruiseNote, DataSharing, Program, PlatformName, Atlantic, Quebec, Arctic, ESRF, 
                  AZMP, FSRS, StartDate, EndDate, WatchID, TransectNo, ObserverName, PlatformClass, 
                  WhatCount, TransNearEdge, TransFarEdge, DistMeth, Date, Year, Month, Week, Day,
                  StartTime, EndTime, CalcDurMin, LatStart, LongStart, LatEnd, LongEnd, PlatformSpeed,
                  PlatformDir, PlatformDirDeg, PlatformActivity, ObsLen, WatchLenKm, WatchLenKmHow,
                  Snapshot, Experience, Visibility, SeaState, Swell, Windspeed, Windforce, WindDir, Weather, 
                  Glare, IceType, IceConc, ObsSide, ObsOutIn, ObsHeight, ScanType, ScanDir)

  # Select or exclude the observers
  if(!is.na(obs.exclude)){
    watches %<>% dplyr::filter(!(ObserverName %in% obs.exclude))
  }

  if(!is.na(obs.keep)){
    watches %<>% dplyr::filter(ObserverName %in% obs.keep)
  }

  # Merge and filter the tables for the sightings
  sightings %<>% 
    dplyr::left_join(speciesInfo, by = "SpecInfoID") %>% 
    dplyr::left_join(distance, by = "DistanceCode") %>% 
    dplyr::select(FlockID, WatchID, Alpha, English, Latin, Class, Seabird, Waterbird, ObsLat,
                 ObsLong, ObsTime, Distance, DistanceCode, InTransect, Association, Behaviour,
                 FlightDir, FlySwim, Count, Age, Plumage, Sex, InGroup, GroupID)
  } # end if (do.ship)

  # Aerial surveys: select surveys, build ship-shaped watches and sightings,
  # then apply the watch and sighting filters.
  gps.check <- NULL
  if (do.aerial) {
    tr <- aerial.tabs$transects
    # Survey-level filters, applied before the watches are built so that
    # unwanted surveys cost nothing. Access stores Yes/No as -1/0.
    if (!is.null(years)) {
      yr <- lubridate::year(tr$StartDateTime)
      tr <- tr[!is.na(yr) & yr >= min(years) & yr <= max(years), , drop = FALSE]
    }
    if (!is.null(cruise.ids))
      tr <- tr[tr$AerialSurveyID %in% cruise.ids, , drop = FALSE]
    if (!any(sub.program == "All")) {
      # Aerial surveys have only these three sub-program flags; any other
      # requested sub-program matches no aerial survey.
      flags <- intersect(sub.program, c("Atlantic", "Quebec", "Arctic"))
      keep <- rep(FALSE, nrow(tr))
      for (f in flags) keep <- keep | (!is.na(tr[[f]]) & tr[[f]] != 0)
      tr <- tr[keep, , drop = FALSE]
    }
    if (length(distMeth) != 1 || distMeth != "All")
      tr <- tr[tr$DistMeth %in% distMeth, , drop = FALSE]
    aerial.tabs$transects <- tr

    # The GPS tracks, if a folder was given.
    gps <- if (is.null(gps.dir)) NULL else ECSAS.load.gps(gps.dir, verbose = FALSE)

    air <- ecsas.build.aerial(aerial.tabs, gps, watchlen = aerial.watch.len,
                              min.kn = gps.min.kn, max.kn = gps.max.kn,
                              max.interp.s = gps.max.interp.s,
                              species.info = speciesInfo)
    gps.check <- air$gps.check

    # Watches by start position, as the ship query does in SQL. A watch with
    # no position cannot pass the test, as in SQL.
    air.watches <- air$watches %>%
      dplyr::filter(!is.na(LatStart), !is.na(LongStart),
                    LatStart >= lat[1], LatStart <= lat[2],
                    LongStart >= long[1], LongStart <= long[2])
    # Sightings: on a kept watch, of a wanted species, in transect if asked,
    # and by a wanted observer.
    air.sightings <- air$sightings %>%
      dplyr::filter(WatchID %in% air.watches$WatchID)
    if (!is.null(species))
      air.sightings <- dplyr::filter(air.sightings, Alpha %in% toupper(species))
    if (intransect.only)
      air.sightings <- dplyr::filter(air.sightings, InTransect)
    if (!all(is.na(obs.exclude)))
      air.sightings <- dplyr::filter(air.sightings, !(SightingObserver %in% obs.exclude))
    if (!all(is.na(obs.keep)))
      air.sightings <- dplyr::filter(air.sightings, SightingObserver %in% obs.keep)

    if (do.ship) {
      # Both survey types: mark the ship rows, make WatchID one type (aerial
      # IDs are text) and stack, reconciling column types.
      watches <- watches %>%
        dplyr::mutate(SurveyType = "Ship", WatchID = as.character(WatchID))
      sightings <- sightings %>%
        dplyr::mutate(SurveyType = "Ship", WatchID = as.character(WatchID))
      watches <- ecsas.bind.survey.types(watches, air.watches)
      sightings <- ecsas.bind.survey.types(sightings, air.sightings)
    } else {
      watches <- air.watches
      sightings <- air.sightings
    }
  }

  # Return the final product
  if (ind.tables.only) {
    out <- list(watches = droplevels(watches), sightings = droplevels(sightings))
  } else {
    # Both tables carry SurveyType when aerial surveys are included; it is the
    # same for a watch and its sightings, so join on it too rather than
    # getting two copies.
    by <- intersect(c("WatchID", "SurveyType"), intersect(names(watches), names(sightings)))
    if (include.empty.watches)
      out <- droplevels(dplyr::left_join(watches, sightings, by = by))
    else
      out <- droplevels(dplyr::right_join(watches, sightings, by = by))
  }
  # The aerial GPS check, when there was one (see ECSAS.check.aerial.gps()).
  if (!is.null(gps.check)) attr(out, "aerial.gps.check") <- gps.check
  out
  # End
}