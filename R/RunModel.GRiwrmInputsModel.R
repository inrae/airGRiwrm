#' RunModel function for \emph{GRiwrmInputsModel} object
#'
#' @param x \[object of class \emph{GRiwrmInputsModel}\] see [CreateInputsModel.GRiwrm] for details
#' @param RunOptions \[object of class \emph{GRiwrmRunOptions}\] see [CreateRunOptions.GRiwrmInputsModel] for details
#' @param Param [list] parameter values. The list item names are the IDs of the sub-basins. Each item is a [numeric] [vector]
#' @param forceReservoirObs boolean indicating if reservoir observed flows
#' must be forced during the model run. Default is `FALSE` (`TRUE` in
#' [Calibration]). When `TRUE`, the volume conservation of the reservoir nodes is
#' not handled whenever the reservoir is empty or overflowing: the flow targeted
#' by `Qrelease` is released without being limited by the stored volume and the
#' volume exceeding `Vmax` is not added to the released flow, so that the volume
#' balance of the network is not closed (See details of [RunModel_Reservoir])
#' @param ... Further arguments for compatibility with S3 methods
#'
#' @return An object of class \emph{GRiwrmOutputsModel}.
#' This object is a [list] of *OutputsModel* objects produced by [RunModel.InputsModel]
#' for each node of the semi-distributed model.
#'
#' It also contains the following attributes (see [attr]):
#' - "Qm3s": a [data.frame] containing the dates of simulation and one column by node
#' with the simulated flows in cubic meters per seconds (See [plot.Qm3s])
#' - "GRiwrm":  a copy of the *GRiwrm* object produced by [CreateGRiwrm] and used for the simulation
#' - "TimeStep":  time step of the simulation in seconds
#'
#' @export
#' @seealso [CreateGRiwrm()], [CreateInputsModel.GRiwrm()], [CreateRunOptions()]
#' @example man-examples/RunModel.GRiwrmInputsModel.R
RunModel.GRiwrmInputsModel <- function(
  x,
  RunOptions,
  Param,
  forceReservoirObs = FALSE,
  ...
) {
  checkRunModelParameters(x, RunOptions, Param)

  OutputsModel <- list()
  class(OutputsModel) <- c("GRiwrmOutputsModel", class(OutputsModel))

  for (id in names(x)) {
    message(
      "RunModel.GRiwrmInputsModel: Processing sub-basin ",
      x[[id]]$id,
      "..."
    )

    # Set forceReservoirObs attribute if needed
    if (forceReservoirObs) {
      if (
        !is.null(x[[id]]$isReservoir) &&
          x[[id]]$isReservoir
      ) {
        attr(RunOptions[[id]], "forceReservoirObs") <- TRUE
      }
    }

    # Update x[[id]]$Qupstream with simulated upstream flows
    if (any(x[[id]]$UpstreamIsModeled)) {
      x[[id]] <- UpdateQsimUpstream(x[[id]], RunOptions[[id]], OutputsModel)
    }
    # Run node regulation if any
    if (!is.null(x[[id]]$FUN_REGUL)) {
      x[[id]] <- x[[id]]$FUN_REGUL(
        x[[id]],
        RunOptions[[id]],
        OutputsModel,
        e = environment()
      )
    }
    # Run the model for the sub-basin
    OutputsModel[[id]] <- RunModel.InputsModel(
      x[[id]],
      RunOptions = RunOptions[[id]],
      Param = Param[[id]]
    )
  }
  OutputsModel <- add_OutputsModel_attributes(
    x,
    OutputsModel,
    RunOptions[[1]]$IndPeriod_Run
  )
  return(OutputsModel)
}
