#' Run with a reservoir model
#'
#' The reservoir model is a model combining a lag model and the calculation of
#' the water storage time series according to the released flow time series
#' from the `Qrelease` parameter of [CreateInputsModel.GRiwrm].
#'
#' @details
#' During calibration, the simulated flow corresponds exactly to the released
#' flow in order to get downstream flows corresponding to observed flows. This is
#' obtained with the `forceReservoirObs` argument of [Calibration], whose default
#' is `TRUE` there whereas the default of the same argument of
#' [RunModel.GRiwrmInputsModel] is `FALSE`. In this forced mode, the volume
#' conservation of the reservoir is not handled whenever the reservoir is empty
#' or overflowing: the flow targeted by `Qrelease` is released without being
#' limited by the stored volume and the volume exceeding `Vmax` is not added to
#' the released flow. The volume balance of the network is not closed in this
#' mode: a mass balance check on the simulation results has no meaning. The flow
#' diverted by a Diversion model applied in the reservoir is limited by the
#' volume available in the reservoir in both modes.
#' On a regular RunModel process, the simulated flow also corresponds to the
#' released flow except when the reservoir is empty (release flow is limited) or
#' full (release flow is completed by excess inflows).
#'
#' The volume balance of the reservoir is applied on each time step in the
#' following order:
#' 1. the flows routed from the modeled upstream nodes and the flows of the
#' unmodeled direct injection nodes are added to the volume stored at the
#' previous time step,
#' 2. if the resulting volume is negative, the missing volume is reported by
#' `Qover_m3` and the stored volume is set to zero,
#' 3. the volume requested by a Diversion of the node is abstracted, limited by
#' the volume available in the reservoir,
#' 4. the flow targeted by `Qrelease` is released, limited by the volume
#' available in the reservoir except in the forced mode described above,
#' 5. the volume exceeding `Vmax` is added to the released flow, except in the
#' forced mode described above (`forceReservoirObs = TRUE`), where no
#' correction of the overflow is applied.
#'
#' By default, the initial reservoir volume at the beginning of the warm-up period
#' is equal to the half of the maximum reservoir capacity.
#'
#' The parameters of the model can't be calibrated and must be fixed during the
#' calibration process by using this instruction after the call to
#' [CreateCalibOptions]:
#'
#' `CalibOptions[[id_of_the_reservoir]]$FixedParam <- c(Vmax, celerity)`
#'
#' Initial states of the model consists in the initial volume storage in the
#' reservoir and can be defined with the `IniStates` in the call to
#' [CreateRunOptions.GRiwrmInputsModel] (See example below).
#'
#' The final state of the reservoir is stored in `OutputsModel$StateEnd` and
#' can be reused for starting a new simulation with the following instruction:
#'
#' `RunOptions[[id_of_the_reservoir]]$IniStates <- unlist(OutputsModel[[id_of_the_reservoir]]$StateEnd)`
#'
#' Direct injection nodes connected to a reservoir node act as water injections
#' or withdrawals directly in the reservoir volume (whatever the length between
#' the direct injection nodes and the reservoir node). They are not routed: the
#' `length` declared between them and the reservoir has no effect on the
#' simulation ([CreateGRiwrm] warns about a non-zero value in this case) and
#' their flows are not reported by the `Qinflows_m3` item. The abstraction
#' volumes that cannot be operated due to an empty reservoir are notified by the
#' item `Qover_m3` in the returned *OutputsModel* object, and the same deficit
#' calculated on the warm-up period by the `WarmUpQover_m3` item of its
#' `RunOptions` item. This warm-up deficit is restituted as well by a supervised
#' simulation of the network, in the same item (See [RunModel.Supervisor]). The
#' part of a Diversion demand that cannot be operated is
#' not notified: it is obtained as the difference between the demand assigned in
#' `Qinf` and the `Qdiv_m3` item returned for the node.
#'
#' @inheritParams airGR::RunModel
#' @param Param [numeric] vector of length 2 containing (1) the maximum capacity
#' of the reservoir and (2) the celerity in m/s of the upstream inflows.
#'
#' @return An *OutputsModel* object like the one return by [airGR::RunModel] but
#' completed with the items:
#' - `Vsim`: representing the water volume time series in m3
#' - `Qsim_m3`: flow released by the reservoir in cubic meters by time step
#' (see Details)
#' - `Qinflows_m3`: inflows routed to the reservoir from its modeled upstream
#' nodes in cubic meters by time step. The item is present in all cases: it
#' contains only zeros when all the upstream nodes are unmodeled direct injection
#' nodes, as their flows are added directly to the reservoir volume (See Details)
#' - `Qdiv_m3`: only present in case of Diversion in the node, diverted flow in
#' cubic meters per time step. The latter differs from the flows time series provided
#' in argument `Qinf` of [CreateInputsModel.GRiwrm] by the limitation due to the
#' volume available in the reservoir
#' - `Qover_m3`: volumes of the unmodeled direct withdrawals that cannot be
#' operated because the reservoir is empty (See Details). The item is present in
#' all cases: it contains only zeros when the node has no unmodeled direct
#' withdrawal or when they are all satisfied. It does not report the part of a
#' Diversion demand that cannot be operated: this one is obtained as
#' `(-Qinf[, id]) - Qdiv_m3`, `id` being the ID of the reservoir node and the
#' volumes assigned in `Qinf` being negative for a Diversion
#' @export
#'
#' @example man-examples/RunModel_Reservoir.R
#'
RunModel_Reservoir <- function(InputsModel, RunOptions, Param) {
  # Input checks
  stopifnot(InputsModel$isReservoir, is.numeric(Param), length(Param) == 2)
  if (
    !is.null(attr(RunOptions, "forceReservoirObs")) &&
      attr(RunOptions, "forceReservoirObs")
  ) {
    is_full_model <- FALSE
  } else {
    is_full_model <- TRUE
  }

  # Model parameter
  Vmax <- Param[1]
  celerity <- Param[2]

  # Time parameters
  IndPerWarmUp <- RunOptions$IndPeriod_WarmUp[RunOptions$IndPeriod_WarmUp > 0]
  IndPerTot <- c(IndPerWarmUp, RunOptions$IndPeriod_Run)
  iPerTot <- seq(length(IndPerTot))

  # Relocate upstream direct injection into the reservoir
  Qdirect <- InputsModel$Qupstream[
    IndPerTot,
    !InputsModel$UpstreamIsModeled,
    drop = FALSE
  ]
  InputsModel$Qupstream <- InputsModel$Qupstream[,
    InputsModel$UpstreamIsModeled,
    drop = FALSE
  ]
  InputsModel$LengthHydro <- InputsModel$LengthHydro[
    InputsModel$UpstreamIsModeled
  ]
  InputsModel$BasinAreas <- InputsModel$BasinAreas[c(
    InputsModel$UpstreamIsModeled,
    TRUE
  )]
  InputsModel$UpstreamNodes <- InputsModel$UpstreamNodes[
    InputsModel$UpstreamIsModeled
  ]
  InputsModel$UpstreamVarQ <- InputsModel$UpstreamVarQ[
    InputsModel$UpstreamIsModeled
  ]
  InputsModel$UpstreamIsModeled <- InputsModel$UpstreamIsModeled[
    InputsModel$UpstreamIsModeled
  ]

  # Compute inflows with RunModel_Lag
  if (ncol(InputsModel$Qupstream) > 0) {
    OutputsModel <- RunModel_Routing(InputsModel, RunOptions, Param = celerity)
    names(OutputsModel)[names(OutputsModel) == "Qsim_m3"] <- "Qinflows_m3"
    OutputsModel$Qsim <- NULL
    OutputsModel$RunOptions$WarmUpQsim <- NULL
    # inflows over the whole simulated period, warm-up and run periods together:
    # the `Qinflows_m3` item of the returned object covers the run period only
    QinflowsTot_m3 <- c(
      OutputsModel$RunOptions$WarmUpQsim_m3,
      OutputsModel$Qinflows_m3
    )
  } else {
    OutputsModel <- list(
      DatesR = InputsModel$DatesR[RunOptions$IndPeriod_Run]
    )
    class(OutputsModel) <- c("OutputsModel", class(OutputsModel))
    QinflowsTot_m3 <- rep(0, length(IndPerTot))
    # The model always returns the `Qinflows_m3` item: it contains only zeros
    # when the node has no modeled upstream node, the flows of the unmodeled
    # direct injections being added directly to the stored volume (#220)
    OutputsModel$Qinflows_m3 <- rep(0, length(RunOptions$IndPeriod_Run))
  }
  if (ncol(Qdirect) > 0) {
    if (ncol(Qdirect) > 1) {
      Qdirect <- rowSums(Qdirect)
    }
    QinflowsTot_m3 <- QinflowsTot_m3 + Qdirect
  } else {
    Qdirect <- NULL
  }

  # Reservoir initial conditions
  V0 <- RunOptions$IniStates["Reservoir.V"]
  if (is.na(V0)) {
    V0 <- Vmax / 2
  }

  # Initiation of output variables
  Vsim <- rep(0, length(IndPerTot))
  Qover_m3 <- rep(0, length(IndPerTot))
  Qsim_m3 <- Vsim
  if (InputsModel$hasDiversion) {
    Qdiv_m3 <- Vsim
  }

  # Time series volume and release calculation
  for (i in iPerTot) {
    Vsim[i] <- V0 + QinflowsTot_m3[i]

    if (Vsim[i] < 0) {
      Qover_m3[i] <- -Vsim[i]
      Vsim[i] <- 0
    }

    if (InputsModel$hasDiversion) {
      # The volume that can be diverted is limited by the stored volume: the
      # Qmin threshold that keeps a flowing river downstream of a Diversion node
      # is meaningless for a reservoir (#217)
      Qdiv_m3[i] <- min(Vsim[i], InputsModel$Qdiv[IndPerTot[i]])
      Vsim[i] <- Vsim[i] - Qdiv_m3[i]
    }

    if (is.na(InputsModel$Qrelease[IndPerTot[i]])) {
      Qsim_m3[i] <- Vsim[i]
    } else if (is_full_model) {
      Qsim_m3[i] <- min(Vsim[i], InputsModel$Qrelease[IndPerTot[i]])
    } else {
      Qsim_m3[i] <- InputsModel$Qrelease[IndPerTot[i]]
    }
    Vsim[i] <- max(0, Vsim[i] - Qsim_m3[i])

    if (Vsim[i] > Vmax) {
      if (is_full_model) {
        Qsim_m3[i] <- Qsim_m3[i] + Vsim[i] - Vmax
      }
      Vsim[i] <- Vmax
    }
    V0 <- Vsim[i]
  }

  # Format OutputsModel
  if (length(IndPerWarmUp) > 0) {
    iWarmUp <- seq(length(RunOptions$IndPeriod_WarmUp))
    OutputsModel$RunOptions$WarmUpQsim_m3 <- Qsim_m3[iWarmUp]
    OutputsModel$RunOptions$WarmUpVsim <- Vsim[iWarmUp]
    # Same single writing rule as for `Qover_m3` on the run period: the deficit
    # of the unmodeled direct abstractions is computed on the whole simulated
    # period and its warm-up tranche is written here, so that it is never the
    # value inherited from RunModel_Routing (which notifies the over-abstractions
    # of the routed inflows) (#222)
    OutputsModel$RunOptions$WarmUpQover_m3 <- Qover_m3[iWarmUp]
    if (InputsModel$hasDiversion) {
      OutputsModel$RunOptions$WarmUpQdiv_m3 <- Qdiv_m3[iWarmUp]
    }
  }
  OutputsModel$RunOptions$Param <- Param
  iRun <- length(IndPerWarmUp) + seq(length(RunOptions$IndPeriod_Run))
  OutputsModel$Qsim_m3 <- Qsim_m3[iRun]
  OutputsModel$Vsim <- Vsim[iRun]
  # The item is written once, with the deficit computed by the reservoir model
  # itself: the value inherited from RunModel_Routing (which notifies the
  # over-abstractions of the routed inflows) is never the returned one (#222)
  OutputsModel$Qover_m3 <- Qover_m3[iRun]
  if (InputsModel$hasDiversion) {
    OutputsModel$Qdiv_m3 <- Qdiv_m3[iRun]
  }
  OutputsModel$StateEnd$Reservoir <- list(V = Vsim[length(Vsim)])
  class(OutputsModel) <- c("OutputsModelReservoir", class(OutputsModel))
  return(OutputsModel)
}
