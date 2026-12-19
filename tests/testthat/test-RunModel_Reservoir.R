test_that("Checks on GRiwrm object with Runmodel_Reservoir", {
  db <- data.frame(
    id = c("Reservoir", "GaugingDown"),
    length = c(1, NA),
    down = c("GaugingDown", NA),
    area = c(NA, 1),
    model = c("RunModel_Reservoir", "RunModel_GR4J"),
    stringsAsFactors = FALSE
  )
  expect_error(CreateGRiwrm(db), regexp = "upstream node")
})

skip_on_cran()

e <- setupRunModel(runInputsModel = FALSE)
for (x in ls(e)) {
  assign(x, get(x, e))
}

test_that("Calibration with Runmodel_Reservoir works!", {
  g <- CreateGRiwrm(n_rsrvr)

  e <- setupRunModel(griwrm = g, runRunModel = FALSE, Qinf = Qinf_rsrvr)
  for (x in ls(e)) {
    assign(x, get(x, e))
  }

  InputsCrit <- CreateInputsCrit(
    InputsModel,
    ErrorCrit_KGE2,
    RunOptions = RunOptions,
    Obs = Qobs[IndPeriod_Run, ]
  )

  expect_warning(CreateCalibOptions(InputsModel), regexp = "FixedParam")

  CalibOptions <- suppressWarnings(CreateCalibOptions(InputsModel))
  expect_error(
    Calibration(
      InputsModel = InputsModel,
      RunOptions = RunOptions,
      InputsCrit = InputsCrit,
      CalibOptions = CalibOptions
    ),
    regexp = "FixedParam"
  )

  CalibOptions <- CreateCalibOptions(
    InputsModel,
    FixedParam = list(Dam = c(650E6, 1))
  )
  OC <- Calibration(
    InputsModel = InputsModel,
    RunOptions = RunOptions,
    InputsCrit = InputsCrit,
    CalibOptions = CalibOptions,
    forceReservoirObs = FALSE
  )

  expect_equal(OC[["Dam"]]$ParamFinalR, CalibOptions[["Dam"]]$FixedParam)
  expect_gt(OC[["54001"]]$CritFinal, 0.96)
})

expect_dam <- function(nodes, Qinf) {
  g <- CreateGRiwrm(nodes)

  expect_equal(g$donor[g$id == "54095" & g$model != "Diversion"], "54001")

  e <- setupRunModel(griwrm = g, runRunModel = FALSE, Qinf = Qinf)
  for (x in ls(e)) {
    assign(x, get(x, e))
  }

  InputsCrit <- CreateInputsCrit(
    InputsModel,
    ErrorCrit_KGE2,
    RunOptions = RunOptions,
    Obs = Qobs[IndPeriod_Run, ]
  )
  CalibOptions <- CreateCalibOptions(
    InputsModel,
    FixedParam = list(Dam = c(650E6, 1))
  )
  OC <- Calibration(
    InputsModel = InputsModel,
    RunOptions = RunOptions,
    InputsCrit = InputsCrit,
    CalibOptions = CalibOptions
  )
  # X1, X2, X3 are identical
  expect_equal(OC$`54001`$ParamFinalR[2:4], OC$`54095`$ParamFinalR[1:3])
  expect_equal(OC$Dam$ParamFinalR, CalibOptions[["Dam"]]$FixedParam)
}

test_that("Calibration with ungauged node and reservoir in the middle works", {
  n_rsrvr$model[n_rsrvr$id == "54095"] <- "Ungauged"
  expect_dam(n_rsrvr, Qinf_rsrvr)
})

test_that("Calibration with ungauged node and reservoir filled by a diversion works", {
  Qinf <- cbind(Qinf_rsrvr, rep(0, nrow(Qinf_rsrvr)))
  colnames(Qinf) <- c("Dam", "54095")
  expect_dam(n_derived_rsrvr, Qinf)
})

test_that("Diversion on a reservoir works #146", {
  Qrelease <- data.frame(Dam = rep(3508465, length(DatesR)))
  OM_resOnly <- get_OM(nodes = n_rsrvr, Qrelease = Qrelease)
  nodes <- rbind(
    n_rsrvr,
    data.frame(
      id = "Dam",
      down = NA,
      length = NA,
      area = NA,
      model = "Diversion"
    )
  )
  Qinf <- Qrelease * 0.1
  OM <- get_OM(nodes = nodes, Qrelease = Qrelease, Qinf = Qinf)
  expect_true(max(OM$Dam$Vsim) - min(OM$Dam$Vsim) > 0)
  expect_false(all(OM$Dam$Vsim == OM_resOnly$Dam$Vsim))
})

test_that("Withdrawal on a reservoir works #147", {
  nodes <- rbind(
    n_rsrvr,
    data.frame(
      id = "Irrigation",
      down = "Dam",
      length = 0,
      area = NA,
      model = NA
    )
  )
  Qrelease <- data.frame(Dam = rep(1E6, length(DatesR)))
  Qinf <- data.frame(Irrigation = rep(-1E6, length(DatesR)))
  e <- setupRunModel(
    nodes = nodes,
    runRunModel = FALSE,
    Qinf = Qinf,
    Qrelease = Qrelease
  )
  for (x in ls(e)) {
    assign(x, get(x, e))
  }
  Param <- c(
    ParamMichel[names(ParamMichel) %in% griwrm$id],
    list(Dam = c(20E6, 1))
  )
  OM <- RunModel(InputsModel, RunOptions = RunOptions, Param = Param)
  expect_equal(which(OM$Dam$Qsim_m3 < 1E6), which(OM$Dam$Vsim == 0))
  expect_true(all(which(OM$Dam$Qover_m3 > 0) %in% which(OM$Dam$Qsim_m3 < 1E6)))
  expect_equal(OM$`54095`$Qsim_m3, OM$Dam$Qinflows_m3)

  nodes$model[nodes$id == "54095"] <- NA
  Qinf <- cbind(Qinf, "54095" = Qobs[, "54095"])
  OM <- get_OM(
    nodes = nodes,
    Qinf = Qinf,
    Qrelease = Qrelease
  )
  expect_equal(which(OM$Dam$Qsim_m3 < 1E6), which(OM$Dam$Vsim == 0))
  expect_true(all(which(OM$Dam$Qover_m3 > 0) %in% which(OM$Dam$Qsim_m3 < 1E6)))
  # the upstream node is not modelled anymore: it feeds the storage as a direct
  # injection, so the routed inflows reported by Qinflows_m3 are zero (#220)
  expect_equal(OM$Dam$Qinflows_m3, rep(0, length(OM$Dam$Qsim_m3)))
})

test_that("Reservoir with downstream ungauged node works", {
  g <- reduceGRiwrm(CreateGRiwrm(loadSevernNodes()), "54032")
  g$donor <- NULL
  g$model[g$id %in% c("54001", "54029")] <- "Ungauged"
  g$down[g$id == "54001"] <- "Dam2"
  g <- rbind(
    g,
    data.frame(
      id = "Dam",
      down = "54001",
      length = 0,
      area = NA,
      model = "RunModel_Reservoir"
    ),
    data.frame(
      id = "54001",
      down = "54029",
      length = 0,
      area = NA,
      model = "Diversion"
    ),
    data.frame(
      id = "Dam2",
      down = "54032",
      length = 0,
      area = NA,
      model = "RunModel_Reservoir"
    )
  )
  g$down[g$id == "54095"] <- "Dam"
  g <- CreateGRiwrm(g)
  Qrelease <- data.frame(
    Dam = rep(0, length(DatesR)),
    Dam2 = rep(0, length(DatesR))
  )
  Qinf <- matrix(0, ncol = 1, nrow = length(DatesR))
  colnames(Qinf) <- "54001"
  e <- setupRunModel(
    griwrm = g,
    runRunModel = FALSE,
    Qrelease = Qrelease,
    Qinf = Qinf
  )
  for (x in ls(e)) {
    assign(x, get(x, e))
  }
  InputsCrit <- CreateInputsCrit(
    InputsModel,
    ErrorCrit_KGE2,
    RunOptions = RunOptions,
    Obs = Qobs[IndPeriod_Run, ]
  )
  CalibOptions <- CreateCalibOptions(
    InputsModel,
    FixedParam = list(Dam = c(1E6, 1), Dam2 = c(1E6, 1))
  )
  OC <- Calibration(
    InputsModel = InputsModel,
    RunOptions = RunOptions,
    InputsCrit = InputsCrit,
    CalibOptions = CalibOptions,
    forceReservoirObs = FALSE
  )
  expect_true(OC$`54032`$CritFinal > 0.96)
})

test_that("Flow release is not impacted by reservoir volume during calibration", {
  Param <- ParamMichel[n_rsrvr$id[-length(n_rsrvr$id)]]
  Param$Dam <- c(1, 1)
  e <- setupRunModel(
    nodes = n_rsrvr,
    runRunModel = TRUE,
    Qinf = Qinf_rsrvr,
    ParamMichel = Param
  )
  for (x in ls(e)) {
    assign(x, get(x, e))
  }

  # On transparent reservoir release should be identical to inflow
  expect_equal(OM_GriwrmInputs$Dam$Qsim_m3, OM_GriwrmInputs$`54095`$Qsim_m3)

  attr(RunOptions$Dam, "forceReservoirObs") <- TRUE
  OM <- RunModel(
    InputsModel,
    RunOptions = RunOptions,
    Param = Param
  )
  # In calibration mode, release should still remain unchanged from imposed release
  expect_equal(OM$Dam$Qsim_m3, rep(0, length(OM$Dam$Qsim_m3)))

  # Simple model with upstream reservoir and direct injection
  nodes <- data.frame(
    id = c("DI", "Dam", "54095"),
    down = c("Dam", "54095", NA),
    length = c(0, 0, NA),
    area = c(NA, NA, 3722.68),
    model = c(NA, "RunModel_Reservoir", "RunModel_GR4J")
  )

  test_X2_calib_reservoir <- function(Qinf) {
    Qinf <- data.frame(
      DI = rep(Qinf, length(DatesR))
    )
    Qrelease <- data.frame(
      Dam = rep(0, length(DatesR))
    )

    e <- setupRunModel(
      nodes = nodes,
      runRunModel = FALSE,
      Qinf = Qinf,
      Qrelease = Qrelease
    )
    for (x in ls(e)) {
      assign(x, get(x, e))
    }

    e <- runCalibration(
      nodes = nodes,
      Qinf = Qinf,
      Qrelease = Qrelease,
      FUN_CRIT = ErrorCrit_NSE,
      CalibOptions = CreateCalibOptions(
        InputsModel,
        FixedParam = list(Dam = c(1, 1))
      )
    )
    return(e$OutputsCalib$`54095`$ParamFinalR[3])
  }
  expect_equal(test_X2_calib_reservoir(1E6), test_X2_calib_reservoir(0))
})

test_that("Qrelease = NA is equivalent to transparent reservoir", {
  Param <- ParamMichel[n_rsrvr$id[-length(n_rsrvr$id)]]
  Param$Dam <- c(1E9, 1)
  Qinf_NA <- Qinf_rsrvr
  Qinf_NA[] <- NA_real_
  e <- setupRunModel(
    nodes = n_rsrvr,
    runRunModel = TRUE,
    Qinf = Qinf_NA,
    ParamMichel = Param
  )
  for (x in ls(e)) {
    assign(x, get(x, e))
  }
  expect_equal(OM_GriwrmInputs$Dam$Qsim_m3, OM_GriwrmInputs$`54095`$Qsim_m3)
  expect_equal(
    OM_GriwrmInputs$Dam$Vsim,
    rep(0, length(OM_GriwrmInputs$Dam$Vsim))
  )
})

test_that("plot.OutputsModelReservoir should handle parameter 'which'", {
  Qrelease <- data.frame(Dam = rep(3508465, length(DatesR)))
  OM <- get_OM(nodes = n_rsrvr, Qrelease = Qrelease)
  expect_no_error(plot(OM, which = "Regime"))
})

## ---------------------------------------------------------------------------
## Reservoir node carrying a Diversion (issues #217 and #222)
## Deterministic networks ported from .scratch/vnf-repro/contracts.R (cases A-F)
## and .scratch/vnf-repro/qover-matrix.R. No rainfall-runoff node is connected to
## the reservoir, except the DUMMY one which is disconnected and only there so
## that the time step of the simulation is known (a DirectInjection node has no
## model of its own). The Diversion row shares the id of the reservoir node and
## has `down = NA` so that the derived water leaves the network.
## ---------------------------------------------------------------------------

VMAX_U1 <- 1e6 # m3; initial storage is Vmax/2 = 5e5 m3 (IniStates left NA)
DATES_U1 <- seq(
  as.POSIXct("2020-01-01", tz = "UTC"),
  by = "day",
  length.out = 6
)
NTS_U1 <- length(DATES_U1)

#' Reservoir network with an optional unmodelled DirectInjection node `INJ`
#' and an optional Diversion on the reservoir node
getNodesDamU1 <- function(withDiversion = TRUE, withINJ = TRUE) {
  nodes <- data.frame(
    id = c("DUMMY", "Dam"),
    down = c(NA_character_, NA_character_),
    length = c(NA_real_, NA_real_),
    area = c(100, NA_real_),
    model = c("RunModel_GR4J", "RunModel_Reservoir"),
    stringsAsFactors = FALSE
  )
  if (withINJ) {
    nodes <- rbind(
      nodes,
      data.frame(
        id = "INJ",
        down = "Dam",
        length = 0,
        area = NA_real_,
        model = NA_character_
      )
    )
  }
  if (withDiversion) {
    nodes <- rbind(
      nodes,
      data.frame(
        id = "Dam",
        down = NA_character_,
        length = NA_real_,
        area = NA_real_,
        model = "Diversion"
      )
    )
  }
  return(nodes)
}

#' Run the deterministic reservoir network
#' @param demand [numeric] diverted volume requested per time step (m3)
#' @param qmin [numeric] `Qmin` value for the diversion (m3 per time step)
getOmdamU1 <- function(
  nodes,
  inj = NULL,
  demand = NULL,
  qmin = NULL,
  qrelease = 0,
  meteoIds = "DUMMY",
  forced = FALSE
) {
  griwrm <- CreateGRiwrm(nodes)
  Qinf <- NULL
  if (!is.null(inj)) {
    Qinf <- data.frame(INJ = rep(inj, NTS_U1))
  }
  if (!is.null(demand)) {
    # a negative Qinf value on a Diversion node is a request for abstraction
    Qinf <- cbind(Qinf, Dam = rep(-demand, NTS_U1))
  }
  Precip <- PotEvap <- matrix(
    0,
    NTS_U1,
    length(meteoIds),
    dimnames = list(NULL, meteoIds)
  )
  InputsModel <- suppressWarnings(CreateInputsModel(
    griwrm,
    DatesR = DATES_U1,
    Precip = Precip,
    PotEvap = PotEvap,
    Qinf = Qinf,
    Qmin = if (is.null(qmin)) NULL else data.frame(Dam = rep(qmin, NTS_U1)),
    Qrelease = data.frame(Dam = rep(qrelease, NTS_U1))
  ))
  # no warm-up period for these short deterministic series
  RunOptions <- suppressWarnings(CreateRunOptions(
    InputsModel,
    IndPeriod_Run = seq_len(NTS_U1)
  ))
  Param <- list(
    Dam = c(VMAX_U1, 1),
    DUMMY = c(100, 2, 500, 0.5)
  )
  OM <- suppressWarnings(suppressMessages(RunModel(
    InputsModel,
    RunOptions = RunOptions,
    Param = Param,
    forceReservoirObs = forced
  )))
  return(OM)
}

test_that("Diversion on a reservoir is capped by the stored volume #217", {
  # demand 1e7 m3/step, Qmin = 5e5 m3/step, injection 1e6 m3/step
  # V0 = 5e5 => 1.5e6 m3 available at step 1, 1e6 m3 at each following step
  OM <- getOmdamU1(
    nodes = getNodesDamU1(),
    inj = 1e6,
    demand = 1e7,
    qmin = 5e5,
    qrelease = 0
  )
  expect_equal(OM$Dam$Qdiv_m3, c(1.5e6, rep(1e6, 5)))
  expect_equal(OM$Dam$Vsim, rep(0, NTS_U1))
  # the abstraction must not draft the release downstream of the reservoir
  expect_equal(OM$Dam$Qsim_m3, rep(0, NTS_U1))
})

test_that("Qmin is not used by the diversion rule of a reservoir #217", {
  # the same network and the same request, with and without a Qmin column: the
  # outputs of the reservoir must be identical (the Qmin threshold is not part
  # of the rule at a reservoir node, unlike at a routed Diversion node)
  nodes <- getNodesDamU1()
  OM_noQmin <- getOmdamU1(
    nodes = nodes,
    inj = 2e5,
    demand = 4e5,
    qrelease = 1e5
  )
  OM_Qmin <- getOmdamU1(
    nodes = nodes,
    inj = 2e5,
    demand = 4e5,
    qmin = 1e5,
    qrelease = 1e5
  )
  expect_equal(OM_Qmin$Dam$Qdiv_m3, OM_noQmin$Dam$Qdiv_m3)
  expect_equal(OM_Qmin$Dam$Vsim, OM_noQmin$Dam$Vsim)
  # analytic values, Qmin = 1e5 present: V0 = 5e5 m3 and 2e5 m3 in at each step
  # step 1: 7e5 available => 4e5 diverted, 1e5 released, 2e5 stored
  # step 2: 4e5 available => 4e5 diverted, nothing released, nothing stored
  # step 3 onwards: 2e5 available => all diverted, nothing released
  expect_equal(OM_Qmin$Dam$Qdiv_m3, c(4e5, 4e5, rep(2e5, 4)))
  expect_equal(OM_Qmin$Dam$Qsim_m3, c(1e5, rep(0, 5)))
  expect_equal(OM_Qmin$Dam$Vsim, c(2e5, rep(0, 5)))
  # the volume balance closes: V_end = V_start + inflow - Qdiv - release
  Vstart <- c(VMAX_U1 / 2, head(OM_Qmin$Dam$Vsim, -1))
  expect_equal(
    OM_Qmin$Dam$Vsim,
    Vstart + 2e5 - OM_Qmin$Dam$Qdiv_m3 - OM_Qmin$Dam$Qsim_m3
  )
})

test_that("A direct withdrawal empties the storage before the diversion #217", {
  # unmodelled direct withdrawal of 2e6 m3/step and diversion demand of 1e6
  # m3/step: the diversion gets only what the direct withdrawal leaves, i.e.
  # nothing, and Qover_m3 reports the unoperable direct withdrawal
  OM <- getOmdamU1(
    nodes = getNodesDamU1(),
    inj = -2e6,
    demand = 1e6,
    qrelease = 0
  )
  expect_equal(OM$Dam$Qdiv_m3, rep(0, NTS_U1))
  # V0 = 5e5 m3 => unoperable volume of 1.5e6 m3 at step 1, then 2e6 m3
  expect_equal(OM$Dam$Qover_m3, c(1.5e6, rep(2e6, 5)))
})

test_that("The diversion cap applies in forceReservoirObs mode too #217", {
  # demand 1e7 m3/step with Qrelease = 3e6 m3/step and no inflow: the released
  # flow is not limited by the storage in forced mode while the diverted volume
  # remains limited by the stored volume in both modes
  nodes <- getNodesDamU1()
  OM_forced <- getOmdamU1(
    nodes = nodes,
    inj = 0,
    demand = 1e7,
    qrelease = 3e6,
    forced = TRUE
  )
  OM_normal <- getOmdamU1(
    nodes = nodes,
    inj = 0,
    demand = 1e7,
    qrelease = 3e6,
    forced = FALSE
  )
  expect_equal(OM_forced$Dam$Qdiv_m3, c(VMAX_U1 / 2, rep(0, 5)))
  expect_equal(OM_normal$Dam$Qdiv_m3, c(VMAX_U1 / 2, rep(0, 5)))
  expect_equal(OM_forced$Dam$Qsim_m3, rep(3e6, NTS_U1))
  expect_equal(OM_normal$Dam$Qsim_m3, rep(0, NTS_U1))
})

test_that("An unmet diversion demand is not reported by Qover_m3 #222", {
  # Qover_m3 at a reservoir node notifies the volumes of the unmodelled direct
  # abstractions that cannot be operated (see the Details section of
  # ?RunModel_Reservoir), not the unmet demand of the Diversion
  OM <- getOmdamU1(
    nodes = getNodesDamU1(),
    inj = 1e6,
    demand = 1e7,
    qrelease = 0
  )
  expect_false(is.null(OM$Dam$Qover_m3))
  expect_equal(sum(OM$Dam$Qover_m3), 0)
})

#' Reservoir fed by a modelled upstream node (GR4J `UP`) and/or by an unmodelled
#' direct withdrawal (`WDR`): the four configurations of
#' .scratch/vnf-repro/qover-matrix.R (10 daily steps, Vmax = 1e6 m3,
#' Qrelease = 0, zero meteor forcing)
getOMqoverU1 <- function(withUP = FALSE, withWDR = FALSE, upDrafted = FALSE) {
  nTS <- 10L
  dates <- seq(
    as.POSIXct("2020-01-01", tz = "UTC"),
    by = "day",
    length.out = nTS
  )
  nodes <- data.frame(
    id = c("DUMMY", "Dam"),
    down = c(NA_character_, NA_character_),
    length = c(NA_real_, NA_real_),
    area = c(100, NA_real_),
    model = c("RunModel_GR4J", "RunModel_Reservoir"),
    stringsAsFactors = FALSE
  )
  meteoIds <- "DUMMY"
  Param <- list(Dam = c(VMAX_U1, 1), DUMMY = c(100, 2, 500, 0.5))
  Qinf <- NULL
  if (withUP) {
    nodes <- rbind(
      nodes,
      data.frame(
        id = "UP",
        down = "Dam",
        length = 1,
        area = 100,
        model = "RunModel_GR4J"
      )
    )
    meteoIds <- c(meteoIds, "UP")
    Param$UP <- c(100, 2, 500, 0.5)
  }
  if (upDrafted) {
    # a direct withdrawal upstream of the modelled node UP makes it over-abstract
    nodes <- rbind(
      nodes,
      data.frame(
        id = "WDRUP",
        down = "UP",
        length = 0,
        area = NA_real_,
        model = NA_character_
      )
    )
    Qinf <- data.frame(WDRUP = rep(-1e8, nTS))
    # a modelled node with an unmodelled upstream node is run with the
    # propagation of upstream basins and takes an additional parameter
    Param$UP <- c(100, 2, 500, 0.5, 1)
  }
  if (withWDR) {
    nodes <- rbind(
      nodes,
      data.frame(
        id = "WDR",
        down = "Dam",
        length = 0,
        area = NA_real_,
        model = NA_character_
      )
    )
    Qinf <- cbind(Qinf, WDR = rep(-4e5, nTS))
  }
  griwrm <- CreateGRiwrm(nodes)
  Precip <- PotEvap <- matrix(
    0,
    nTS,
    length(meteoIds),
    dimnames = list(
      NULL,
      meteoIds
    )
  )
  InputsModel <- suppressWarnings(CreateInputsModel(
    griwrm,
    DatesR = dates,
    Precip = Precip,
    PotEvap = PotEvap,
    Qinf = Qinf,
    Qrelease = data.frame(Dam = rep(0, nTS))
  ))
  # no warm-up period for these short deterministic series
  RunOptions <- suppressWarnings(CreateRunOptions(
    InputsModel,
    IndPeriod_Run = seq_len(nTS)
  ))
  OM <- suppressWarnings(suppressMessages(RunModel(
    InputsModel,
    RunOptions = RunOptions,
    Param = Param
  )))
  return(OM)
}

test_that("Qover_m3 is always returned by a reservoir node #222", {
  # modelled upstream, no direct abstraction at the reservoir: the item is
  # present and there is no unoperable abstraction
  OM_up <- getOMqoverU1(withUP = TRUE)
  expect_false(is.null(OM_up$Dam$Qover_m3))
  expect_equal(sum(OM_up$Dam$Qover_m3), 0)
  # unmodelled direct withdrawal only: V0 = 5e5 m3 and -4e5 m3 per step,
  # Qrelease = 0 => deficit of 3e5 m3 at step 2 then 4e5 m3 at steps 3 to 10
  OM_wdr <- getOMqoverU1(withWDR = TRUE)
  expect_false(is.null(OM_wdr$Dam$Qover_m3))
  expect_equal(
    OM_wdr$Dam$Qover_m3,
    c(0, 3e5, rep(4e5, 8))
  )
  # modelled upstream and direct withdrawal: the routed inflows reduce the
  # deficit, value measured by .scratch/vnf-repro/qover-matrix.R
  OM_both <- getOMqoverU1(withUP = TRUE, withWDR = TRUE)
  expect_false(is.null(OM_both$Dam$Qover_m3))
  expect_equal(sum(OM_both$Dam$Qover_m3), 454379, tolerance = 1e-5)
})

test_that("Qover_m3 of a reservoir node is its own deficit, not the inherited
           one from the routing #222", {
  # the modelled upstream node over-abstracts by its own direct withdrawal: its
  # over-abstraction must not be reported at the reservoir node, which has no
  # unoperable abstraction itself
  OM <- getOMqoverU1(withUP = TRUE, upDrafted = TRUE)
  expect_gt(sum(OM$UP$Qover_m3), 0)
  expect_equal(length(OM$Dam$Qover_m3), length(OM$Dam$Qsim_m3))
  expect_equal(sum(OM$Dam$Qover_m3), 0)
})

test_that("Qinflows_m3 is returned by RunModel_Reservoir without modelled
           upstream #220", {
  # only an unmodelled DirectInjection node feeds the reservoir: the item must
  # still be present (and of the length of the simulation) because it is
  # archived for every reservoir node by RunModel.Supervisor. It holds the
  # inflows coming from a modelled upstream only, so it is zero here (the
  # injection into the storage is not a routed inflow)
  OM <- getOmdamU1(
    nodes = getNodesDamU1(withDiversion = FALSE),
    inj = 5e4,
    qrelease = 0
  )
  expect_false(is.null(OM$Dam$Qinflows_m3))
  expect_equal(length(OM$Dam$Qinflows_m3), NTS_U1)
  expect_equal(OM$Dam$Qinflows_m3, rep(0, NTS_U1))
  # the injection is still added to the storage: V0 = 5e5 + 5e4 per step
  expect_equal(OM$Dam$Vsim, VMAX_U1 / 2 + 5e4 * seq_len(NTS_U1))
})

## ---------------------------------------------------------------------------
## Warm-up tranche of the unoperable direct abstraction at a reservoir node
## (issue #222, extension agreed on 2026-12-19). `OutputsModel$Qover_m3` covers
## the run period only; the warm-up part of the same time series must be reported
## by `OutputsModel$RunOptions$WarmUpQover_m3`, written by the reservoir itself
## and never left as the value inherited from RunModel_Routing.
## ---------------------------------------------------------------------------

NTS_WU <- 6L
NWU_WU <- 3L
DATES_WU <- seq(
  as.POSIXct("2020-01-01", tz = "UTC"),
  by = "day",
  length.out = NTS_WU
)

#' Reservoir `Dam` fed by the unmodelled DirectInjection node `INJ` (a positive
#' value injects water, a negative one is a direct withdrawal) and, optionally,
#' by the modelled upstream node `UP`, itself over-abstracted by the unmodelled
#' `WDRUP` withdrawal. The first `NWU_WU` steps are the warm-up period, the
#' remaining ones are the run period. No Diversion: the notified deficit is the
#' one of the unmodelled direct abstraction only.
getOMwarmUpU6 <- function(
  withUP = FALSE,
  inj = 0,
  warmUp = TRUE,
  nullWarmUp = FALSE
) {
  nodes <- data.frame(
    id = c("DUMMY", "Dam", "INJ"),
    down = c(NA_character_, NA_character_, "Dam"),
    length = c(NA_real_, NA_real_, 0),
    area = c(100, NA_real_, NA_real_),
    model = c("RunModel_GR4J", "RunModel_Reservoir", NA_character_),
    stringsAsFactors = FALSE
  )
  meteoIds <- "DUMMY"
  Param <- list(Dam = c(VMAX_U1, 1), DUMMY = c(100, 2, 500, 0.5))
  Qinf <- data.frame(INJ = rep(inj, NTS_WU))
  if (withUP) {
    nodes <- rbind(
      nodes,
      data.frame(
        id = "UP",
        down = "Dam",
        length = 1,
        area = 100,
        model = "RunModel_GR4J"
      ),
      data.frame(
        id = "WDRUP",
        down = "UP",
        length = 0,
        area = NA_real_,
        model = NA_character_
      )
    )
    meteoIds <- c(meteoIds, "UP")
    # a modelled node with an unmodelled upstream node is run with the
    # propagation of upstream basins and takes an additional parameter
    Param$UP <- c(100, 2, 500, 0.5, 1)
    Qinf$WDRUP <- rep(-1e8, NTS_WU)
  }
  griwrm <- CreateGRiwrm(nodes)
  Precip <- PotEvap <- matrix(
    0,
    NTS_WU,
    length(meteoIds),
    dimnames = list(NULL, meteoIds)
  )
  InputsModel <- suppressWarnings(CreateInputsModel(
    griwrm,
    DatesR = DATES_WU,
    Precip = Precip,
    PotEvap = PotEvap,
    Qinf = Qinf,
    Qrelease = data.frame(Dam = rep(0, NTS_WU))
  ))
  ipWarmUp <- if (warmUp) seq_len(NWU_WU) else 0L
  ipRun <- if (warmUp) (NWU_WU + 1):NTS_WU else seq_len(NTS_WU)
  RunOptions <- suppressWarnings(CreateRunOptions(
    InputsModel,
    IndPeriod_WarmUp = ipWarmUp,
    IndPeriod_Run = ipRun
  ))
  if (nullWarmUp) {
    # a RunOptions object without warm-up period, given as NULL instead of 0L
    RunOptions$Dam$IndPeriod_WarmUp <- NULL
  }
  OM <- suppressWarnings(suppressMessages(RunModel(
    InputsModel,
    RunOptions = RunOptions,
    Param = Param
  )))
  return(OM)
}

test_that("WarmUpQover_m3 reports the warm-up deficit of a reservoir #222", {
  # Vmax = 1e6 m3 => V0 = 5e5 m3 at the beginning of the warm-up period and
  # direct withdrawal of -4e5 m3 per time step (no modelled upstream inflow)
  # warm-up step 1: 5e5 - 4e5 = 1e5 stored, no unoperable volume
  # warm-up step 2: 1e5 - 4e5 = -3e5 => deficit of 3e5, storage emptied
  # warm-up step 3 onwards: the whole 4e5 m3 request is unoperable
  OM <- getOMwarmUpU6(inj = -4e5)
  expect_false(is.null(OM$Dam$RunOptions$WarmUpQover_m3))
  expect_equal(length(OM$Dam$RunOptions$WarmUpQover_m3), NWU_WU)
  expect_equal(OM$Dam$RunOptions$WarmUpQover_m3, c(0, 3e5, 4e5))
  # the run period tranche keeps the same time series on its own indices
  expect_equal(OM$Dam$Qover_m3, rep(4e5, NTS_WU - NWU_WU))
  # the deficit is computed over the whole period (warm-up + run)
  expect_equal(
    sum(OM$Dam$RunOptions$WarmUpQover_m3) + sum(OM$Dam$Qover_m3),
    1.9e6
  )
})

test_that("WarmUpQover_m3 is zero-filled by a reservoir without direct
           withdrawal #222", {
  # no unmodelled direct withdrawal: both tranches are columns of zeros produced
  # by the reservoir model itself (not by the routing of the inflows)
  OM <- getOMwarmUpU6(inj = 5e4)
  expect_false(is.null(OM$Dam$RunOptions$WarmUpQover_m3))
  expect_equal(OM$Dam$RunOptions$WarmUpQover_m3, rep(0, NWU_WU))
  expect_equal(OM$Dam$Qover_m3, rep(0, NTS_WU - NWU_WU))
  # the storage is never emptied, which is what the zeros mean here
  expect_equal(
    OM$Dam$RunOptions$WarmUpVsim,
    VMAX_U1 / 2 + 5e4 * seq_len(NWU_WU)
  )
})

test_that("WarmUpQover_m3 of a reservoir is not the inherited routing value
           #222", {
  # the modelled upstream node `UP` over-abstracts by its own unmodelled direct
  # withdrawal: the routing of the inflows into the reservoir notifies huge
  # over-abstractions during the warm-up period (9.1e7 and 1.1e6 m3 measured
  # before the fix) while the reservoir itself has no unoperable abstraction
  OM <- getOMwarmUpU6(withUP = TRUE)
  expect_equal(length(OM$Dam$RunOptions$WarmUpQover_m3), NWU_WU)
  expect_equal(OM$Dam$RunOptions$WarmUpQover_m3, rep(0, NWU_WU))
  expect_equal(OM$Dam$Qover_m3, rep(0, NTS_WU - NWU_WU))
  # the upstream node really feeds the reservoir: the routed inflows of the run
  # period are positive and the storage grows accordingly
  expect_gt(min(OM$Dam$Qinflows_m3), 0)
  expect_equal(
    OM$Dam$Vsim,
    OM$Dam$RunOptions$WarmUpVsim[NWU_WU] + cumsum(OM$Dam$Qinflows_m3)
  )
})

test_that("WarmUpQover_m3 is not written when there is no warm-up period #222", {
  # IndPeriod_WarmUp = 0L: the run period starts at the first time step and the
  # whole deficit is reported by Qover_m3 (V0 = Vmax/2 = 5e5 m3 at step 1)
  OM <- getOMwarmUpU6(inj = -4e5, warmUp = FALSE)
  expect_equal(OM$Dam$Qover_m3, c(0, 3e5, rep(4e5, NTS_WU - 2)))
  expect_equal(length(OM$Dam$RunOptions$WarmUpQover_m3), 0)
  expect_equal(length(OM$Dam$RunOptions$WarmUpVsim), 0)
})

test_that("RunModel_Reservoir handles a NULL IndPeriod_WarmUp #222", {
  # IndPeriod_WarmUp given as NULL rather than 0L: no warm-up is simulated and
  # nothing breaks in the writing of the warm-up tranches
  OM <- getOMwarmUpU6(inj = -4e5, nullWarmUp = TRUE)
  expect_equal(OM$Dam$Qover_m3, c(0, 3e5, 4e5))
  expect_equal(length(OM$Dam$RunOptions$WarmUpQover_m3), 0)
  expect_equal(length(OM$Dam$RunOptions$WarmUpVsim), 0)
})
