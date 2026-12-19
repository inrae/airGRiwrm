#' Get the ids of the nodes of the network that use the reservoir model
#'
#' Single definition of the set of reservoir nodes: it is used by the consistency
#' check of the network description ([CreateGRiwrm]) and by the check of the
#' `Qmin` columns of the model inputs ([CreateInputsModel.GRiwrm]).
#'
#' @param griwrm A [GRiwrm][CreateGRiwrm] object describing the network
#'
#' @return [character] ids of the nodes with `model = "RunModel_Reservoir"`, in
#' the row order of `griwrm`
#' @noRd
getReservoirIds <- function(griwrm) {
  griwrm$id[!is.na(griwrm$model) & griwrm$model == "RunModel_Reservoir"]
}
