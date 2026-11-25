#' Ordered LDV 4W vehicle classes of EDGE-T
#'
#' Five size tiers (market segments) followed by the body-type class. The order defines the distance between
#' classes that is used when demand or parameters of an absent class are assigned to the nearest present class.
#'
#' @author Johanna Hoppe
#' @return character vector of univocalNames
#' @export
toolLDV4Wclasses <- function() {
  c("Mini Car", "Small Car", "Lower Medium Car", "Upper Medium Car", "Large Car", "Light Truck and SUV")
}

#' Proposal for the LDV 4W vehicle classes per country
#'
#' Derives the LDV 4W classes of each country from the input sources. The result is a proposal for the LDV 4W rows
#' of \code{inst/extdata/mapCountrySpecificVehicleTypes.csv}, which declares the vehicle types of every country
#' (the country specific decision tree) and against which the input data are checked. The csv is the authority:
#' a change of the class set is made explicit by changing the csv, the model does not call this function at
#' runtime. Rules:
#' 1. TRACCS countries use the four TRACCS segments: Small Car, Lower Medium Car, Upper Medium Car, Large Car.
#' 2. All other countries use the class set of their UCD region (Mishra et al. 2013, Table 3.1), mapped to
#'    EDGE-T classes via mappingUCDtoEDGET.csv, restricted to the classes for which GCAM provides data in the
#'    country (GCAM and UCD regions differ for some countries).
#' 3. GCAM energy service demand of 2010 is mapped to these classes; demand in an absent class goes to the
#'    nearest present class (see toolRemapLDV4Wclasses). Classes below \code{threshold} of the LDV 4W demand of
#'    their EDGE-T region (regionCode21) are removed from the non-TRACCS countries of that region (the TRACCS
#'    segments are given by the source). This removes artefacts of small countries and territories whose source
#'    classes differ from the rest of the region, e.g. Mini Car and Van in European countries without TRACCS
#'    data, Van in LAM, OAS and SSA, or the UCD classes of PRI, BMU and MTQ.
#'
#' @author Johanna Hoppe
#' @param threshold minimum share of a class in the 2010 LDV 4W energy service demand of its EDGE-T region
#' @return data.table with columns region (ISO), univocalName and present (0/1) for all LDV 4W classes, in the
#'         format of mapCountrySpecificVehicleTypes.csv
#' @import data.table
#' @importFrom rmndt magpie2dt
#' @export
toolVehicleClassPresence <- function(threshold = 0.025) {
  region <- univocalName <- size_class <- GCAMsubsector <- tranSubsector <- supplysector <- sector <- period <- value <-
    share <- total <- regionCode21 <- present <- . <- NULL

  classes <- toolLDV4Wclasses()
  regionMap <- fread(system.file("extdata", "regionmappingISOto21to12.csv", package = "mrtransport",
                                 mustWork = TRUE))
  setnames(regionMap, "countryCode", "region")

  # 2: class set per country = UCD classes of the UCD region with GCAM data in the country
  mappingUCD <- fread(system.file("extdata", "mappingUCDtoEDGET.csv", package = "mrtransport", mustWork = TRUE))
  mappingUCD <- unique(mappingUCD[univocalName %in% classes, .(size_class, univocalName)])
  ucd <- magpie2dt(readSource("UCD", subtype = "energyIntensity"))
  ucd <- unique(ucd[, .(region, size_class)])
  presence <- unique(merge(ucd, mappingUCD, by = "size_class")[, .(region, univocalName)])
  # GCAM provides demand and energy intensity: classes without GCAM data in the country are not kept
  # (countries with different UCD and GCAM regions, e.g. VIR, UMI)
  mappingGCAM <- fread(system.file("extdata", "mappingGCAMtoEDGET.csv", package = "mrtransport", mustWork = TRUE))
  mappingGCAM <- unique(mappingGCAM[univocalName %in% classes, .(GCAMsubsector, univocalName)])
  gcamClasses <- magpie2dt(readSource("GCAM", subtype = "energyIntensity"))
  gcamClasses <- unique(gcamClasses[supplysector == "trn_pass_road_LDV_4W", .(region, tranSubsector)])
  gcamClasses <- unique(merge(gcamClasses, mappingGCAM, by.x = "tranSubsector", by.y = "GCAMsubsector",
                              allow.cartesian = TRUE)[, .(region, univocalName)])
  both <- presence[gcamClasses, on = c("region", "univocalName"), nomatch = NULL]
  presence <- rbind(both, presence[!region %in% both$region])
  # 1: TRACCS countries have the four TRACCS segments
  traccsClasses <- c("Small Car", "Lower Medium Car", "Upper Medium Car", "Large Car")
  traccsCountries <- unique(magpie2dt(readSource("TRACCS", subtype = "energyIntensity"))$region)
  presence <- rbind(presence[!region %in% traccsCountries],
                    CJ(region = traccsCountries, univocalName = traccsClasses))

  # 3: remove classes below the demand threshold in their EDGE-T region. The GCAM demand of all countries forms the
  # regional total (demand of TRACCS countries mapped to the TRACCS segments); classes are removed from the
  # non-TRACCS countries only.
  gcam <- magpie2dt(readSource("GCAM", subtype = "histESdemand"))
  gcam <- gcam[sector == "trn_pass_road_LDV_4W" & period == 2010]
  gcam <- merge(gcam, mappingGCAM, by.x = "subsector", by.y = "GCAMsubsector", allow.cartesian = TRUE)
  gcam <- gcam[, .(value = sum(value)), by = .(region, univocalName)]
  gcam <- merge(gcam, regionMap[, .(region, regionCode21)], by = "region")
  nonTRACCS <- regionMap[!region %in% traccsCountries, .(region, regionCode21)]
  repeat {
    demand <- toolRemapLDV4Wclasses(gcam, presence)
    demand <- demand[, .(value = sum(value)), by = .(regionCode21, univocalName)]
    totals <- demand[, .(total = sum(value)), by = regionCode21]
    # classes of the non-TRACCS countries without any demand in the region need to be listed as well
    regionClasses <- unique(merge(presence, nonTRACCS, by = "region")[, .(regionCode21, univocalName)])
    regionClasses <- merge(regionClasses, demand, by = c("regionCode21", "univocalName"), all.x = TRUE)
    regionClasses[is.na(value), value := 0]
    regionClasses <- merge(regionClasses, totals, by = "regionCode21")
    regionClasses[, share := value / total]
    below <- regionClasses[share < threshold, .(regionCode21, univocalName)]
    remove <- merge(nonTRACCS, below, by = "regionCode21", allow.cartesian = TRUE)
    if (nrow(presence[remove, on = c("region", "univocalName"), nomatch = NULL]) == 0) break
    presence <- presence[!remove, on = c("region", "univocalName")]
  }

  presence[, present := 1]
  presence <- merge(CJ(region = regionMap$region, univocalName = classes), presence,
                    by = c("region", "univocalName"), all.x = TRUE)
  presence[is.na(present), present := 0]
  return(presence[, .(region, univocalName, present)])
}

#' Declared presence of the LDV 4W vehicle classes per country
#'
#' Reads the LDV 4W rows of \code{inst/extdata/mapCountrySpecificVehicleTypes.csv}.
#'
#' @author Johanna Hoppe
#' @return data.table with columns region (ISO), univocalName and present (0/1)
#' @export
toolLDV4WclassPresence <- function() {
  univocalName <- NULL

  presence <- fread(system.file("extdata", "mapCountrySpecificVehicleTypes.csv", package = "mrtransport",
                                mustWork = TRUE))
  return(presence[univocalName %in% toolLDV4Wclasses()])
}

#' Lookup table from each LDV 4W class to the nearest present class per country
#'
#' @author Johanna Hoppe
#' @param presence output of toolLDV4WclassPresence() or a data.table with the present classes
#'                 (columns region, univocalName)
#' @return data.table with columns region, from, to
toolLDV4WclassLookup <- function(presence) {
  region <- present <- from <- to <- dist <- toPos <- univocalName <- . <- NULL

  classes <- toolLDV4Wclasses()
  if ("present" %in% names(presence)) presence <- presence[present == 1]
  lookup <- merge(CJ(region = unique(presence$region), from = classes),
                  presence[, .(region, to = univocalName)], by = "region", allow.cartesian = TRUE)
  lookup[, dist := abs(match(to, classes) - match(from, classes))][, toPos := match(to, classes)]
  # nearest class; if two classes are equally near, the smaller one is chosen
  setorder(lookup, region, from, dist, toPos)
  lookup <- lookup[, .SD[1], by = .(region, from)][, c("dist", "toPos") := NULL]
  return(lookup)
}

#' Map LDV 4W classes that are absent in a country to the nearest present class
#'
#' Applied to the region specific source mappings (GCAM, UCD). Demand of an absent class is added to the nearest
#' present class, intensive variables are weight-averaged by the source specific preparation.
#'
#' @author Johanna Hoppe
#' @param dt data.table with columns region (ISO) and univocalName
#' @param presence declared class presence, default the LDV 4W rows of mapCountrySpecificVehicleTypes.csv
#' @return dt with univocalName replaced for absent LDV 4W classes
toolRemapLDV4Wclasses <- function(dt, presence = toolLDV4WclassPresence()) {
  univocalName <- to <- NULL

  lookup <- toolLDV4WclassLookup(presence)
  dt <- merge(dt, lookup, by.x = c("region", "univocalName"), by.y = c("region", "from"),
              all.x = TRUE, sort = FALSE)
  dt[!is.na(to), univocalName := to][, to := NULL]
  return(dt)
}

#' Fill missing LDV 4W class parameters with the values of the nearest class
#'
#' Rows with NA value for an LDV 4W class get the rows (all variables) of the nearest class with data in the same
#' region, technology and period. If two classes are equally near, the smaller one is used.
#'
#' @author Johanna Hoppe
#' @param dt data.table with columns region, univocalName, technology, period, value and further columns
#' @return dt with filled LDV 4W rows
toolFillLDV4WclassGaps <- function(dt) {
  value <- univocalName <- donorClass <- dist <- donorPos <- . <- NULL

  classes <- toolLDV4Wclasses()
  byCols <- c("region", "technology", "period")
  missing <- unique(dt[is.na(value) & univocalName %in% classes, c(byCols, "univocalName"), with = FALSE])
  if (nrow(missing) == 0) return(dt)
  donors <- dt[!is.na(value) & univocalName %in% classes]
  donorClasses <- unique(donors[, c(byCols, "univocalName"), with = FALSE])
  setnames(donorClasses, "univocalName", "donorClass")
  candidates <- merge(missing, donorClasses, by = byCols, allow.cartesian = TRUE)
  candidates[, dist := abs(match(donorClass, classes) - match(univocalName, classes))]
  candidates[, donorPos := match(donorClass, classes)]
  setorderv(candidates, c(byCols, "univocalName", "dist", "donorPos"))
  chosen <- candidates[, .SD[1], by = c(byCols, "univocalName")][, c("dist", "donorPos") := NULL]
  filled <- merge(chosen, donors, by.x = c(byCols, "donorClass"), by.y = c(byCols, "univocalName"),
                  allow.cartesian = TRUE)
  filled[, donorClass := NULL]
  # rows without any donor are kept as they are
  unfilled <- dt[is.na(value) & univocalName %in% classes][!chosen, on = c(byCols, "univocalName")]
  dt <- rbind(dt[!(is.na(value) & univocalName %in% classes)], filled[, names(dt), with = FALSE], unfilled)
  return(dt)
}

#' Describe missing rows of a completeness check
#'
#' @author Johanna Hoppe
#' @param check data.table from the merge of the complete data set with the data; NA value marks missing rows
#' @param n maximum number of listed combinations
#' @return character string with the number of missing rows and the first combinations of region, univocalName
#'         and technology
toolMissingRows <- function(check, n = 20) {
  value <- univocalName <- technology <- region <- NULL

  missing <- check[is.na(value)]
  cols <- intersect(c("region", "univocalName", "technology"), names(missing))
  combos <- unique(missing[, do.call(paste, c(.SD, sep = "|")), .SDcols = cols])
  paste0(nrow(missing), " rows, e.g. ", paste(head(combos, n), collapse = "; "))
}
