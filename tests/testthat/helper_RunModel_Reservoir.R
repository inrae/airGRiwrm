# Small network with dam example

# Network
n_rsrvr <- loadSevernNodes()

# Reduce the network
n_rsrvr <- n_rsrvr[n_rsrvr$id %in% c("54095", "54001"), ]
n_rsrvr$down[n_rsrvr$id == "54001"] <- NA
n_rsrvr$length[n_rsrvr$id == "54001"] <- NA
# Insert a dam downstream the location the gauging station 54095
# The dam is a direct injection node
n_rsrvr$down[n_rsrvr$id == "54095"] <- "Dam"
n_rsrvr$length[n_rsrvr$id == "54095"] <- 0
n_rsrvr <- rbind(
  n_rsrvr,
  data.frame(
    id = "Dam",
    down = "54001",
    length = 42,
    area = NA,
    model = "RunModel_Reservoir"
  )
)

# Model input
Qinf_rsrvr <- data.frame(Dam = rep(0, 11536))

get_nodes_derived_reservoir <- function(n_rsrvr) {
  nodes_Severn <- loadSevernNodes()
  n_rsrvr$model[n_rsrvr$id == "54095"] <- "Diversion"
  n_rsrvr$area[n_rsrvr$id == "54095"] <- NA
  nodes_Severn$model[nodes_Severn$id == "54095"] <- "Ungauged"
  n_rsrvr <- rbind(n_rsrvr, nodes_Severn[nodes_Severn$id == "54095", ])
  return(n_rsrvr)
}
n_derived_rsrvr <- get_nodes_derived_reservoir(n_rsrvr)

getGriwrmDerivedReservoirUngauged <- function(donorByDerivation) {
  nodes <- loadSevernNodes()
  nodes <-
    nodes[nodes$id %in% c("54095", "54001", "54029", "54032"), ]
  nodes[nodes$id == "54032", c("down", "length")] <- c(NA, NA)
  nodes$model[nodes$id == "54095"] <- "Ungauged"
  nodes <- rbind(
    nodes,
    data.frame(
      id = c("54095", "Dam"),
      down = c("54029", "54029"),
      length = c(10, 0),
      area = rep(NA, 2),
      model = c("Diversion", "RunModel_Reservoir")
    )
  )
  nodes$down[
    nodes$id == "54095" &
      nodes$model == "Diversion"
  ] <- "Dam"
  nodes$donor <- as.character(NA)
  if (donorByDerivation) {
    nodes$donor[nodes$id == "54095"] <- "54029"
  }
  g <- CreateGRiwrm(nodes)
  return(g)
}

testDerivedUngauged <- function(donorByDerivation) {
  g <- getGriwrmDerivedReservoirUngauged(donorByDerivation)
  Qinf <- matrix(-1E9, ncol = 2, nrow = 11536)
  colnames(Qinf) <- c("54095", "Dam")
  Qinf[, "54095"] <- -1E9
  Qinf[, "Dam"] <- 1E9
  e <- setupRunModel(griwrm = g, runRunModel = FALSE, Qinf = Qinf)
  for (x in ls(e)) {
    assign(x, get(x, e))
  }

  CalibOptions <- CreateCalibOptions(
    InputsModel,
    FixedParam = list(Dam = c(650E6, 1))
  )
  e <- runCalibration(g, Qinf = Qinf, CalibOptions = CalibOptions)
  for (x in ls(e)) {
    assign(x, get(x, e))
  }
  expect_equal(
    Param[["54095"]][1:3],
    Param[[ifelse(donorByDerivation, "54029", "54001")]][2:4]
  )
}

get_OM <- function(
  nodes,
  ...,
  ParamMichel = getDefaultParamMichel(),
  Param = c(
    ParamMichel[names(ParamMichel) %in% griwrm$id],
    list(Dam = c(10E6, 1))
  )
) {
  e <- setupRunModel(
    runRunModel = FALSE,
    griwrm = CreateGRiwrm(nodes),
    ...
  )
  for (x in ls(e)) {
    assign(x, get(x, e))
  }
  RunModel(InputsModel, RunOptions = RunOptions, Param = Param)
}

#' Network with an unmodeled direct injection `Inj` feeding one or more
#' reservoirs in series, drained to the gauged catchment `Gauged`. Used by the
#' tests of the ignored `length` of a direct injection (#223) and of the unused
#' `Qmin` of a reservoir (#223)
#' @param damIds [character] ids of the reservoirs, from upstream to downstream
#' @param injLength [numeric] `length` declared for the `Inj` row (km)
#' @param damDown [character] downstream node of the last reservoir (`NA` when it
#'        is the downstream end of the network)
#' @param toReservoir [logical] `FALSE` removes the reservoirs: the injection
#'        then feeds the `Gauged` catchment directly
#' @param damDiversion [logical] add an abstraction Diversion row on each reservoir
#' @param riverDiversion [logical] add a Diversion row on the `Gauged` node
#' @param gaugedArea [numeric] area of the `Gauged` catchment (km2)
nodesInjToReservoir <- function(
  damIds = "Dam",
  injLength = 0,
  damDown = "Gauged",
  toReservoir = TRUE,
  damDiversion = FALSE,
  riverDiversion = FALSE,
  gaugedArea = 150
) {
  if (!toReservoir) {
    damIds <- character(0)
  }
  nDam <- length(damIds)
  nodes <- data.frame(
    id = c("Inj", damIds, "Gauged"),
    # the injection feeds the first reservoir, or the catchment when the network
    # has none; the last reservoir feeds `damDown`
    down = c(
      if (nDam > 0) damIds else "Gauged",
      if (nDam > 0) damDown,
      NA_character_
    ),
    # a reservoir that is the downstream end of the network must have `length = NA`
    length = c(
      injLength,
      rep(if (is.na(damDown)) NA_real_ else 0, nDam),
      NA_real_
    ),
    area = c(rep(NA_real_, nDam + 1), gaugedArea),
    model = c(
      NA_character_,
      rep("RunModel_Reservoir", nDam),
      "RunModel_GR4J"
    ),
    stringsAsFactors = FALSE
  )
  divIds <- character(0)
  if (damDiversion) {
    divIds <- c(divIds, damIds)
  }
  if (riverDiversion) {
    divIds <- c(divIds, "Gauged")
  }
  if (length(divIds) > 0) {
    nodes <- rbind(
      nodes,
      data.frame(
        id = divIds,
        down = rep(NA_character_, length(divIds)),
        length = rep(NA_real_, length(divIds)),
        area = rep(NA_real_, length(divIds)),
        model = rep("Diversion", length(divIds)),
        stringsAsFactors = FALSE
      )
    )
  }
  return(nodes)
}
