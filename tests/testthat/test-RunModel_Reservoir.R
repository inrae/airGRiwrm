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
  # the upstream node is not modeled anymore: it feeds the storage as a direct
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
## Reservoir node carrying a Diversion (#217), reservoir fed by a modeled
## upstream node (#220, #222) and warm-up tranche of the unoperable direct
## abstraction (#222 extension agreed on 2026-12-19).
## Deterministic networks ported from .scratch/vnf-repro/contracts.R (cases A-F)
## and .scratch/vnf-repro/qover-matrix.R. No rainfall-runoff node is connected to
## the reservoir, except the DUMMY one which is disconnected and only there so
## that the time step of the simulation is known (a DirectInjection node has no
## model of its own). The Diversion row shares the id of the reservoir node and
## has `down = NA` so that the diverted volume leaves the network.
## `OutputsModel$Qover_m3` covers the run period only; the warm-up part of the
## same time series must be reported by `OutputsModel$RunOptions$WarmUpQover_m3`,
## written by the reservoir itself and never left as the value inherited from
## RunModel_Routing.
## ---------------------------------------------------------------------------

VMAX_U1 <- 1e6 # m3; initial storage is Vmax/2 = 5e5 m3 (IniStates left NA)
NTS_U1 <- 6L # time steps of the configurations ported from contracts.R
NTS_QOVR <- 10L # time steps of the configurations ported from qover-matrix.R
NWU_U1 <- 3L # warm-up time steps when a warm-up period is simulated
# Daily series, long enough for every configuration of the lot; the time steps
# of a configuration are taken from its beginning
DATES_U1 <- seq(
  as.POSIXct("2020-01-01", tz = "UTC"),
  by = "day",
  length.out = NTS_QOVR
)

#' Build and run the deterministic reservoir network of the lot: the disconnected
#' GR4J `DUMMY` node (it gives the model a time step), the reservoir `Dam`
#' (Vmax = VMAX_U1, so V0 = Vmax/2 with default initial states), the unmodeled
#' direct injection `Inj`, and, on demand, the modeled upstream GR4J `UP` (itself
#' over-abstracted by the unmodeled `WDRUP` withdrawal), the unmodeled direct
#' withdrawal `WDR` into the reservoir, and a Diversion row on `Dam` (added as
#' soon as a diversion `demand` is given).
#' @param inj [numeric] value of the `Inj` row (m3 per time step), a negative
#'        value is a direct withdrawal
#' @param demand [numeric] volume requested by the Diversion row (m3 per time
#'        step), `NULL` for no Diversion
#' @param qmin [numeric] `Qmin` value of the `Dam` column (m3 per time step)
#' @param qrelease [numeric] imposed release at `Dam` (m3 per time step)
#' @param withUP [logical] add the modeled upstream node `UP`
#' @param upDrafted [logical] over-abstract `UP` with the unmodeled `WDRUP`
#'        withdrawal (requires `withUP`)
#' @param wdr [numeric] value of the direct withdrawal `WDR` (m3 per time step),
#'        `0` for no such node
#' @param forced [logical] value of `forceReservoirObs`
#' @param nTS [integer] number of simulated time steps
#' @param warmUp [integer] time steps of the warm-up period, `0` for none
#' @param nullWarmUp [logical] remove the `IndPeriod_WarmUp` element of the
#'        `RunOptions` of the node instead of setting it to `0L`
getOmdamU1 <- function(
  inj = 0,
  demand = NULL,
  qmin = NULL,
  qrelease = 0,
  withUP = FALSE,
  upDrafted = FALSE,
  wdr = 0,
  forced = FALSE,
  nTS = NTS_U1,
  warmUp = 0L,
  nullWarmUp = FALSE
) {
  nodes <- data.frame(
    id = c("DUMMY", "Dam", "Inj"),
    down = c(NA_character_, NA_character_, "Dam"),
    length = c(NA_real_, NA_real_, 0),
    area = c(100, NA_real_, NA_real_),
    model = c("RunModel_GR4J", "RunModel_Reservoir", NA_character_),
    stringsAsFactors = FALSE
  )
  meteoIds <- "DUMMY"
  Param <- list(Dam = c(VMAX_U1, 1), DUMMY = c(100, 2, 500, 0.5))
  Qinf <- data.frame(Inj = rep(inj, nTS))
  if (withUP) {
    nodes <- rbind(
      nodes,
      data.frame(
        id = "UP",
        down = "Dam",
        length = 1,
        area = 100,
        model = "RunModel_GR4J",
        stringsAsFactors = FALSE
      )
    )
    meteoIds <- c(meteoIds, "UP")
    Param$UP <- c(100, 2, 500, 0.5)
  }
  if (upDrafted) {
    # a direct withdrawal upstream of the modeled node UP makes it over-abstract
    nodes <- rbind(
      nodes,
      data.frame(
        id = "WDRUP",
        down = "UP",
        length = 0,
        area = NA_real_,
        model = NA_character_,
        stringsAsFactors = FALSE
      )
    )
    Qinf$WDRUP <- rep(-1e8, nTS)
    # a modeled node with an unmodeled upstream node is run with the
    # propagation of upstream basins and takes an additional parameter
    Param$UP <- c(100, 2, 500, 0.5, 1)
  }
  if (wdr != 0) {
    nodes <- rbind(
      nodes,
      data.frame(
        id = "WDR",
        down = "Dam",
        length = 0,
        area = NA_real_,
        model = NA_character_,
        stringsAsFactors = FALSE
      )
    )
    Qinf$WDR <- rep(wdr, nTS)
  }
  if (!is.null(demand)) {
    # a negative Qinf value on a Diversion node is a request for abstraction
    nodes <- rbind(
      nodes,
      data.frame(
        id = "Dam",
        down = NA_character_,
        length = NA_real_,
        area = NA_real_,
        model = "Diversion",
        stringsAsFactors = FALSE
      )
    )
    Qinf$Dam <- rep(-demand, nTS)
  }
  Precip <- PotEvap <- matrix(
    0,
    nTS,
    length(meteoIds),
    dimnames = list(NULL, meteoIds)
  )
  InputsModel <- suppressWarnings(CreateInputsModel(
    CreateGRiwrm(nodes),
    DatesR = DATES_U1[seq_len(nTS)],
    Precip = Precip,
    PotEvap = PotEvap,
    Qinf = Qinf,
    Qmin = if (is.null(qmin)) NULL else data.frame(Dam = rep(qmin, nTS)),
    Qrelease = data.frame(Dam = rep(qrelease, nTS))
  ))
  RunOptions <- suppressWarnings(CreateRunOptions(
    InputsModel,
    IndPeriod_WarmUp = if (warmUp > 0) seq_len(warmUp) else 0L,
    IndPeriod_Run = if (warmUp > 0) seq.int(warmUp + 1, nTS) else seq_len(nTS)
  ))
  if (nullWarmUp) {
    # a RunOptions object without warm-up period, given as NULL instead of 0L
    RunOptions$Dam$IndPeriod_WarmUp <- NULL
  }
  return(suppressWarnings(suppressMessages(RunModel(
    InputsModel,
    RunOptions = RunOptions,
    Param = Param,
    forceReservoirObs = forced
  ))))
}

test_that("Diversion on a reservoir is capped by the stored volume #217 #222", {
  # demand 1e7 m3/step, Qmin = 5e5 m3/step, injection 1e6 m3/step
  # V0 = 5e5 => 1.5e6 m3 available at step 1, 1e6 m3 at each following step
  OM <- getOmdamU1(inj = 1e6, demand = 1e7, qmin = 5e5)
  expect_equal(OM$Dam$Qdiv_m3, c(1.5e6, rep(1e6, NTS_U1 - 1)))
  expect_equal(OM$Dam$Vsim, rep(0, NTS_U1))
  # the abstraction must not draft the release downstream of the reservoir
  expect_equal(OM$Dam$Qsim_m3, rep(0, NTS_U1))
  # Qover_m3 notifies the volumes of the unmodeled direct abstractions that
  # cannot be operated (see the Details section of ?RunModel_Reservoir), not the
  # unmet demand of the Diversion: there is no direct abstraction here
  expect_equal(OM$Dam$Qover_m3, rep(0, NTS_U1))
})

test_that("Qmin is not used by the diversion rule of a reservoir #217", {
  # the same network and the same request, with and without a Qmin column: the
  # outputs of the reservoir must be identical (the Qmin threshold is not part
  # of the rule at a reservoir node, unlike at a routed Diversion node)
  OM_noQmin <- getOmdamU1(inj = 2e5, demand = 4e5, qrelease = 1e5)
  OM_Qmin <- getOmdamU1(inj = 2e5, demand = 4e5, qmin = 1e5, qrelease = 1e5)
  expect_equal(OM_Qmin$Dam$Qdiv_m3, OM_noQmin$Dam$Qdiv_m3)
  expect_equal(OM_Qmin$Dam$Vsim, OM_noQmin$Dam$Vsim)
  # analytic values, Qmin = 1e5 present: V0 = 5e5 m3 and 2e5 m3 in at each step
  # step 1: 7e5 available => 4e5 diverted, 1e5 released, 2e5 stored
  # step 2: 4e5 available => 4e5 diverted, nothing released, nothing stored
  # step 3 onwards: 2e5 available => all diverted, nothing released
  expect_equal(OM_Qmin$Dam$Qdiv_m3, c(4e5, 4e5, rep(2e5, NTS_U1 - 2)))
  expect_equal(OM_Qmin$Dam$Qsim_m3, c(1e5, rep(0, NTS_U1 - 1)))
  expect_equal(OM_Qmin$Dam$Vsim, c(2e5, rep(0, NTS_U1 - 1)))
  # the volume balance closes: V_end = V_start + inflow - Qdiv - release
  Vstart <- c(VMAX_U1 / 2, head(OM_Qmin$Dam$Vsim, -1))
  expect_equal(
    OM_Qmin$Dam$Vsim,
    Vstart + 2e5 - OM_Qmin$Dam$Qdiv_m3 - OM_Qmin$Dam$Qsim_m3
  )
})

test_that("A direct withdrawal empties the storage before the diversion #217", {
  # unmodeled direct withdrawal of 2e6 m3/step and diversion demand of 1e6
  # m3/step: the diversion gets only what the direct withdrawal leaves, i.e.
  # nothing, and Qover_m3 reports the unoperable direct withdrawal
  OM <- getOmdamU1(inj = -2e6, demand = 1e6)
  expect_equal(OM$Dam$Qdiv_m3, rep(0, NTS_U1))
  # V0 = 5e5 m3 => unoperable volume of 1.5e6 m3 at step 1, then 2e6 m3
  expect_equal(OM$Dam$Qover_m3, c(1.5e6, rep(2e6, NTS_U1 - 1)))
})

test_that("The diversion cap applies in forceReservoirObs mode too #217", {
  # demand 1e7 m3/step with Qrelease = 3e6 m3/step and no inflow: the released
  # flow is not limited by the storage in forced mode while the diverted volume
  # remains limited by the stored volume in both modes
  OM_forced <- getOmdamU1(demand = 1e7, qrelease = 3e6, forced = TRUE)
  OM_normal <- getOmdamU1(demand = 1e7, qrelease = 3e6)
  expect_equal(OM_forced$Dam$Qdiv_m3, c(VMAX_U1 / 2, rep(0, NTS_U1 - 1)))
  expect_equal(OM_normal$Dam$Qdiv_m3, c(VMAX_U1 / 2, rep(0, NTS_U1 - 1)))
  expect_equal(OM_forced$Dam$Qsim_m3, rep(3e6, NTS_U1))
  expect_equal(OM_normal$Dam$Qsim_m3, rep(0, NTS_U1))
})

test_that("Qover_m3 is always returned by a reservoir node #222", {
  # modeled upstream, no direct abstraction at the reservoir: the item is
  # present and there is no unoperable abstraction
  OM_up <- getOmdamU1(withUP = TRUE, nTS = NTS_QOVR)
  expect_equal(OM_up$Dam$Qover_m3, rep(0, NTS_QOVR))
  # unmodeled direct withdrawal only: V0 = 5e5 m3 and -4e5 m3 per step,
  # Qrelease = 0 => deficit of 3e5 m3 at step 2 then 4e5 m3 at steps 3 to 10
  OM_wdr <- getOmdamU1(wdr = -4e5, nTS = NTS_QOVR)
  expect_equal(OM_wdr$Dam$Qover_m3, c(0, 3e5, rep(4e5, NTS_QOVR - 2)))
  # modeled upstream and direct withdrawal: the routed inflows reduce the
  # deficit. It is derived from the balance of the storage instead of being
  # pinned to a measured value: at each time step the notified deficit is what
  # the volume stored at the end of the previous step plus the routed inflows
  # cannot supply to the 4e5 m3 requested by WDR (the direct withdrawal is added
  # to the inflows of the storage, hence the -4e5)
  OM_both <- getOmdamU1(withUP = TRUE, wdr = -4e5, nTS = NTS_QOVR)
  expect_equal(
    OM_both$Dam$Qover_m3,
    pmax(
      0,
      4e5 - c(VMAX_U1 / 2, head(OM_both$Dam$Vsim, -1)) - OM_both$Dam$Qinflows_m3
    )
  )
})

test_that("Qover_m3 of a reservoir node is its own deficit, not the inherited
           one from the routing #222", {
  # the modeled upstream node over-abstracts by its own direct withdrawal: its
  # over-abstraction must not be reported at the reservoir node, which has no
  # unoperable abstraction itself
  OM <- getOmdamU1(withUP = TRUE, upDrafted = TRUE, nTS = NTS_QOVR)
  expect_gt(sum(OM$UP$Qover_m3), 0)
  expect_equal(length(OM$Dam$Qover_m3), length(OM$Dam$Qsim_m3))
  expect_equal(sum(OM$Dam$Qover_m3), 0)
})

test_that("Qinflows_m3 is returned by RunModel_Reservoir without modeled
           upstream #220", {
  # only an unmodeled DirectInjection node feeds the reservoir: the item must
  # still be present (and of the length of the simulation) because it is
  # archived for every reservoir node by RunModel.Supervisor. It holds the
  # inflows coming from a modeled upstream only, so it is zero here (the
  # injection into the storage is not a routed inflow)
  OM <- getOmdamU1(inj = 5e4)
  expect_equal(OM$Dam$Qinflows_m3, rep(0, NTS_U1))
  # the injection is still added to the storage: V0 = 5e5 + 5e4 per step
  expect_equal(OM$Dam$Vsim, VMAX_U1 / 2 + 5e4 * seq_len(NTS_U1))
})

test_that("WarmUpQover_m3 reports the warm-up deficit of a reservoir #222", {
  # Vmax = 1e6 m3 => V0 = 5e5 m3 at the beginning of the warm-up period and
  # direct withdrawal of -4e5 m3 per time step (no modeled upstream inflow)
  # warm-up step 1: 5e5 - 4e5 = 1e5 stored, no unoperable volume
  # warm-up step 2: 1e5 - 4e5 = -3e5 => deficit of 3e5, storage emptied
  # warm-up step 3 onwards: the whole 4e5 m3 request is unoperable
  OM <- getOmdamU1(inj = -4e5, warmUp = NWU_U1)
  expect_equal(OM$Dam$RunOptions$WarmUpQover_m3, c(0, 3e5, 4e5))
  # the run period tranche keeps the same time series on its own indices: the
  # deficit is computed over the whole period (warm-up + run)
  expect_equal(OM$Dam$Qover_m3, rep(4e5, NTS_U1 - NWU_U1))
})

test_that("WarmUpQover_m3 is zero-filled by a reservoir without direct
           withdrawal #222", {
  # no unmodeled direct withdrawal: both tranches are columns of zeros produced
  # by the reservoir model itself (not by the routing of the inflows)
  OM <- getOmdamU1(inj = 5e4, warmUp = NWU_U1)
  expect_equal(OM$Dam$RunOptions$WarmUpQover_m3, rep(0, NWU_U1))
  expect_equal(OM$Dam$Qover_m3, rep(0, NTS_U1 - NWU_U1))
  # the storage is never emptied, which is what the zeros mean here
  expect_equal(
    OM$Dam$RunOptions$WarmUpVsim,
    VMAX_U1 / 2 + 5e4 * seq_len(NWU_U1)
  )
})

test_that("WarmUpQover_m3 of a reservoir is not the inherited routing value
           #222", {
  # the modeled upstream node `UP` over-abstracts by its own unmodeled direct
  # withdrawal: the routing of the inflows into the reservoir notifies huge
  # over-abstractions during the warm-up period (9.1e7 and 1.1e6 m3 measured
  # before the fix) while the reservoir itself has no unoperable abstraction
  OM <- getOmdamU1(withUP = TRUE, upDrafted = TRUE, warmUp = NWU_U1)
  expect_equal(OM$Dam$RunOptions$WarmUpQover_m3, rep(0, NWU_U1))
  expect_equal(OM$Dam$Qover_m3, rep(0, NTS_U1 - NWU_U1))
  # the upstream node really feeds the reservoir: the routed inflows of the run
  # period are positive and the storage grows accordingly
  expect_gt(min(OM$Dam$Qinflows_m3), 0)
  expect_equal(
    OM$Dam$Vsim,
    OM$Dam$RunOptions$WarmUpVsim[NWU_U1] + cumsum(OM$Dam$Qinflows_m3)
  )
})

test_that("WarmUpQover_m3 is not written when there is no warm-up period #222", {
  # IndPeriod_WarmUp = 0L: the run period starts at the first time step and the
  # whole deficit is reported by Qover_m3 (V0 = Vmax/2 = 5e5 m3 at step 1)
  OM <- getOmdamU1(inj = -4e5)
  expect_equal(OM$Dam$Qover_m3, c(0, 3e5, rep(4e5, NTS_U1 - 2)))
  expect_equal(length(OM$Dam$RunOptions$WarmUpQover_m3), 0)
  expect_equal(length(OM$Dam$RunOptions$WarmUpVsim), 0)
})

test_that("a NULL IndPeriod_WarmUp works only without a modeled upstream,
           pre-existing failure of the routing documented here #222", {
  # IndPeriod_WarmUp given as NULL rather than 0L: no warm-up is simulated and
  # nothing breaks in the writing of the warm-up tranches
  OM <- getOmdamU1(inj = -4e5, warmUp = NWU_U1, nullWarmUp = TRUE)
  expect_equal(OM$Dam$Qover_m3, c(0, 3e5, 4e5))
  expect_equal(length(OM$Dam$RunOptions$WarmUpQover_m3), 0)
  expect_equal(length(OM$Dam$RunOptions$WarmUpVsim), 0)
  # Note 909252 on #222 (forge.inrae.fr): the same RunOptions with a modeled
  # upstream node fails inside RunModel_Routing, which does not tolerate a
  # missing IndPeriod_WarmUp element. This is a pre-existing failure that this
  # lot does not correct; it is asserted here so that the fix of that defect is
  # not missed when it comes
  expect_error(getOmdamU1(
    inj = -4e5,
    withUP = TRUE,
    warmUp = NWU_U1,
    nullWarmUp = TRUE
  ))
})
