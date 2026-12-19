#' Creation of an InputsModel object for an **airGRiwrm** network
#'
#' @param x [GRiwrm][CreateGRiwrm] object containing diagram of the
#' semi-distributed model (See [CreateGRiwrm])
#' @param DatesR [POSIXt] vector of dates
#' @param Precip (optional) [matrix] or [data.frame] of [numeric] containing
#'        precipitation in \[mm per time step\]. Column names correspond to node IDs
#' @param PotEvap (optional) [matrix] or [data.frame] of [numeric] containing
#'        potential evaporation \[mm per time step\]. Column names correspond to node IDs
#' @param Qinf (optional) [matrix] or [data.frame] of [numeric] containing
#'        observed flows. It must be provided only for nodes of type "Direct
#'        injection" and "Diversion". See [CreateGRiwrm] for
#'        details about these node types. Unit is \[mm per time step\] for nodes
#'        with an area, and \[m³ per time step\] for nodes with `area=NA`.
#'        Column names correspond to node IDs. Negative flows are abstracted from
#'        the model and positive flows are injected to the model
#' @param Qobs (deprecated) use `Qinf` instead
#' @param Qmin (optional) [matrix] or [data.frame] of [numeric] containing
#'        minimum flows that must be provided downstream of a node with a Diversion \[m³ per
#'        time step\]. Default is zero. Column names correspond to node IDs.
#'        A Diversion located on a reservoir node does not use this value: the
#'        volume that can be abstracted there is limited by the volume stored in
#'        the reservoir (See [RunModel_Reservoir]), so a non-zero `Qmin` column
#'        for such a node is ignored and the user is warned about it
#' @param Qrelease (optional) [matrix] or [data.frame] of [numeric] containing
#'        targeted release flows by nodes using the [RunModel_Reservoir] model
#'        \[m³ per time step\]. Column names correspond to node IDs
#' @param PrecipScale (optional) [logical] [vector] indicating if the
#'        mean of the precipitation interpolated on the elevation layers must be
#'        kept or not, required to create CemaNeige module inputs, default `TRUE`
#'        (the mean of the precipitation is kept to the original value).
#'        Optional names correspond to node IDs
#' @param TempMean (optional) [matrix] or [data.frame] of time series of mean
#'        air temperature \[°C\], required to create the CemaNeige module inputs. Column names correspond to node IDs
#' @param TempMin (optional) [matrix] or [data.frame] of time series of minimum
#'        air temperature \[°C\], possibly used to create the CemaNeige module inputs. Column names correspond to node IDs
#' @param TempMax (optional) [matrix] or [data.frame] of time series of maximum
#'        air temperature \[°C\], possibly used to create the CemaNeige module inputs. Column names correspond to node IDs
#' @param ZInputs (optional) [numeric] [vector] giving the mean
#'        elevation of the Precip and Temp series (before extrapolation) \[m\],
#'        possibly used to create the CemaNeige module input. Names correspond to node IDs
#' @param HypsoData (optional) [matrix] or [data.frame] containing 101 [numeric]
#'        rows: min, q01 to q99 and max of catchment elevation distribution \[m\],
#'        if not defined a single elevation is used for CemaNeige. Column names correspond to node IDs
#' @param NLayers (optional) [numeric] vector (integer) giving the number
#'        of elevation layers requested \[-\], required to create CemaNeige module
#'        inputs, default=5. Optional names correspond to node IDs
#' @param IsHyst [logical] indicating if the hysteresis version of
#'        CemaNeige is used. See details of [airGR::CreateRunOptions()].
#' @param FUN_REGUL [list] of functions for local regulation (See details)
#' @param ... used for compatibility with S3 methods
#'
#' @details Meteorological data are needed for the nodes of the network that
#' represent a catchment simulated by a rainfall-runoff model. Instead of
#' [airGR::CreateInputsModel()] that has [numeric] [vector] as time series inputs,
#' this function uses [matrix] or [data.frame] with the id of the sub-catchments
#' as column names. For single values (`ZInputs` or `NLayers`), the function
#' requires named [vector] with the id of the sub-catchment as name item. If an
#' argument is optional, only the column or the named item has to be provided.
#'
#' See [airGR::CreateInputsModel()] documentation for details concerning each argument
#'
#' The number of rows of `Precip`, `PotEvap`, `Qinf`, `Qmin`, `Qrelease`, `TempMean`,
#' `TempMin`, `TempMax` must be the same as the length of `DatesR` (each row
#' corresponds to a time step defined in `DatesR`).
#'
#' `NA` values inside `Qrelease` (for specific time steps and nodes) can be used
#' to run the corresponding reservoir in pass-through mode, i.e. without any
#' water storage for those time steps.
#'
#' For various examples of use see topics [RunModel.GRiwrmInputsModel()],
#' [RunModel_Reservoir()], and [RunModel.Supervisor()].
#'
#' For example of use of Direct Injection nodes, see vignettes
#' "V03_Open-loop_influenced_flow" and "V04_Closed-loop_regulated_withdrawal".
#'
#' For example of use of Diversion nodes, see example in
#' [RunModel.GRiwrmInputsModel()] topic and vignette
#' "V06_Modelling_regulated_diversion".
#'
#' ## The `FUN_REGUL` parameter
#'
#' `FUN_REGUL` argument is a named [list] of functions that modify the node
#' `InputsModel` before sending it to the node's model.
#' This feature is useful for modifying data such as `InputsModel$Qdiv` or
#' `InputsModel$Qrelease` giving simulated flows already available from upstream
#' nodes.
#' Each item of the list has a name corresponding to the node on which the
#' function is applied. Each function must follow this interface:
#' `function(InputsModel, RunOptions, OutputsModel, env)` where the arguments are:
#' - `InputsModel`, the *InputsModel* object of the current node
#' - `RunOptions`, the *RunOptions* object of the current node
#' - `OutputsModel`, the *GRiwrmOutputsModel* object of the upstream and sibling
#' nodes that have been already computed when the computation of the current
#' node occurs
#' - `env`, the [environment] of the [RunModel.GRiwrmInputsModel()] function
#'
#' The functions embedded in `FUN_REGUL` should all return the argument
#' `InputsModel` after calculation.
#'
#' @return A \emph{GRiwrmInputsModel} object which is a [list] of \emph{InputsModel}
#' objects created by [airGR::CreateInputsModel()] with one item per modeled sub-catchment.
#' @export
#' @seealso [CreateGRiwrm()], [CreateRunOptions()], [RunModel.GRiwrmInputsModel()]
#'
#' @examples
#' # Loading catchment data
#' data(Severn)
#'
#' # Creating catchment network
#' nodes <- Severn$BasinsInfo[, c("gauge_id", "downstream_id", "distance_downstream", "area")]
#' nodes$model <- "RunModel_GR4J"
#' rename_columns <- list(id = "gauge_id",
#'                        down = "downstream_id",
#'                        length = "distance_downstream")
#' griwrm <- CreateGRiwrm(nodes, rename_columns)
#' griwrm
#'
#' # Preparation of InputsModel object
#' BasinsObs <- Severn$BasinsObs
#' DatesR <- BasinsObs[[1]]$DatesR
#' PrecipTot <- cbind(sapply(BasinsObs, function(x) {x$precipitation}))
#' PotEvapTot <- cbind(sapply(BasinsObs, function(x) {x$peti}))
#' Qobs <- cbind(sapply(BasinsObs, function(x) {x$discharge_spec}))
#' Precip <- ConvertMeteoSD(griwrm, PrecipTot)
#' PotEvap <- ConvertMeteoSD(griwrm, PotEvapTot)
#' InputsModel <- CreateInputsModel(griwrm, DatesR, Precip, PotEvap)
#'
CreateInputsModel.GRiwrm <- function(
  x,
  DatesR,
  Precip = NULL,
  PotEvap = NULL,
  Qinf = NULL,
  Qobs = NULL,
  Qmin = NULL,
  Qrelease = NULL,
  PrecipScale = TRUE,
  TempMean = NULL,
  TempMin = NULL,
  TempMax = NULL,
  ZInputs = NULL,
  HypsoData = NULL,
  NLayers = 5L,
  IsHyst = FALSE,
  FUN_REGUL = NULL,
  ...
) {
  # Check and format inputs
  if (!is.null(Qobs) && !is.null(Qinf)) {
    stop("'Qobs' and 'Qinf' cannot be used together, use only 'Qinf' instead")
  }
  if (!is.null(Qobs)) {
    warning("The usage of 'Qobs' is deprecated, use 'Qinf' instead")
    Qinf <- Qobs
  }
  if (!is.null(ZInputs)) {
    if (is.data.frame(ZInputs) && nrow(ZInputs) == 1) {
      ZInputs <- as.numeric(unlist(ZInputs[1, ], use.names = TRUE))
    } else if (is.list(ZInputs) && !is.data.frame(ZInputs)) {
      ZInputs <- as.numeric(unlist(ZInputs, use.names = TRUE))
    }
    if (!is.numeric(ZInputs)) {
      stop("'ZInputs' must be a numeric vector")
    }
  }
  if (!is.logical(PrecipScale)) {
    stop("'PrecipScale' must be logical")
  }
  if (!is.numeric(NLayers)) {
    stop("'NLayers' must be numeric")
  }

  checkInputsModelArguments(
    x,
    DatesR,
    Precip = Precip,
    PotEvap = PotEvap,
    TempMean = TempMean,
    Qinf = Qinf,
    Qmin = Qmin,
    TempMin = TempMin,
    TempMax = TempMax,
    ZInputs = ZInputs,
    HypsoData = HypsoData,
    NLayers = NLayers,
    PrecipScale = PrecipScale
  )

  if (is.null(Qinf)) {
    Qinf <- matrix(0, ncol = 0, nrow = length(DatesR))
  }
  if (is.null(Qrelease)) {
    Qrelease <- matrix(0, ncol = 0, nrow = length(DatesR))
  }
  l <- updateQinfQrelease(g = x, Qinf = Qinf, Qrelease = Qrelease)
  Qinf <- l$Qinf
  Qrelease <- l$Qrelease
  checkQinfQrelease(x, "Qinf", Qinf)
  checkQinfQrelease(x, "Qrelease", Qrelease)

  diversionRows <- getDiversionRows(x)
  if (length(diversionRows) > 0) {
    warn <- FALSE
    if (is.null(Qmin)) {
      warn <- TRUE
    } else {
      Qmin <- as.matrix(Qmin)
      if (!all(colnames(Qmin) %in% x$id[diversionRows])) {
        stop(paste(
          "'Qmin' contains columns that does not match with IDs of Diversion nodes:\n",
          setdiff(colnames(Qmin), x$id[diversionRows])
        ))
      }
      if (is.null(colnames(Qmin))) {
        warn <- TRUE
      } else if (!all(x$id[diversionRows] %in% colnames(Qmin))) {
        warn <- TRUE
      }
      if (any(is.na(Qmin))) {
        stop("`NA` values are note allowed in 'Qmin'")
      }
    }
    if (warn) {
      warning(
        sprintf(
          "'Qmin' would include the following columns %s.\n Zero values are applied by default.",
          paste(x$id[diversionRows], collapse = ", ")
        )
      )
    }
    # Qmin completion for Diversion nodes with default zero values
    Qmin0 <- matrix(0, nrow = length(DatesR), ncol = length(diversionRows))
    colnames(Qmin0) <- x$id[diversionRows]
    if (is.null(Qmin)) {
      Qmin <- Qmin0
    } else {
      Qmin0[, colnames(Qmin)] <- Qmin
      Qmin <- Qmin0
    }
  }
  checkQminReservoir(x, Qmin)

  InputsModel <- CreateEmptyGRiwrmInputsModel(x)

  for (id in getNodeRanking(x)) {
    message("CreateInputsModel.GRiwrm: Processing sub-basin ", id, "...")

    InputsModel[[id]] <-
      CreateOneGRiwrmInputsModel(
        id = id,
        griwrm = x,
        DatesR = DatesR,
        Precip = getInputBV(Precip, id),
        PrecipScale = getInputBV(PrecipScale, id, TRUE),
        PotEvap = getInputBV(PotEvap, id),
        TempMean = getInputBV(TempMean, id),
        TempMin = getInputBV(TempMin, id),
        TempMax = getInputBV(TempMax, id),
        ZInputs = getInputBV(ZInputs, id),
        HypsoData = getInputBV(HypsoData, id),
        NLayers = getInputBV(NLayers, id, 5),
        Qinf = Qinf,
        Qmin = getInputBV(Qmin, id),
        Qrelease = Qrelease,
        IsHyst = IsHyst,
        FUN_REGUL = FUN_REGUL[[id]]
      )
  }
  attr(InputsModel, "TimeStep") <- getModelTimeStep(InputsModel)
  return(InputsModel)
}


#' Warn about the `Qmin` values that are ignored by reservoir nodes
#'
#' The volume that can be abstracted by a Diversion located on a reservoir node
#' is limited by the volume stored in the reservoir: `Qmin` is not part of this
#' rule since #217 (see [RunModel_Reservoir]), whereas it is still used by the
#' rule applied at the Diversion of a node that is not a reservoir (the internal
#' `calc_Qdiv` function). A non-zero `Qmin` column for a reservoir node is
#' therefore ignored and the user is warned about it (#223).
#'
#' @param griwrm A [GRiwrm][CreateGRiwrm] object describing the network
#' @param Qmin [matrix] or [data.frame] the `Qmin` argument of
#'        [CreateInputsModel.GRiwrm] (one column per node id)
#'
#' @return `NULL`, invisibly. The function is called for its warning side effect.
#' @noRd
checkQminReservoir <- function(griwrm, Qmin) {
  if (is.null(Qmin)) {
    return(invisible(NULL))
  }
  Qmin <- as.matrix(Qmin)
  if (is.null(colnames(Qmin))) {
    return(invisible(NULL))
  }
  reservoirIds <-
    griwrm$id[!is.na(griwrm$model) & griwrm$model == "RunModel_Reservoir"]
  warnedIds <- intersect(colnames(Qmin), reservoirIds)
  for (id in warnedIds) {
    if (any(Qmin[, id] != 0, na.rm = TRUE)) {
      warning(
        "Qmin is not used by node ",
        id,
        ": it is a reservoir node, so the abstractable volume is limited by ",
        "the stored volume (no minimum flow)."
      )
    }
  }
  return(invisible(NULL))
}


#' Creation of an empty InputsModel object for **airGRiwrm** nodes
#'
#' @param griwrm a `GRiwrm` object (See [CreateGRiwrm])
#'
#' @return \emph{GRiwrmInputsModel} empty object
#' @noRd
CreateEmptyGRiwrmInputsModel <- function(griwrm) {
  InputsModel <- list()
  class(InputsModel) <- c("GRiwrmInputsModel", class(InputsModel))
  # Save the GRiwrm in InputsModel for later use
  attr(InputsModel, "GRiwrm") <- griwrm
  return(InputsModel)
}


#' Create one InputsModel for a **airGRiwrm** node
#'
#' @param id string of the node identifier
#' @param griwrm See [CreateGRiwrm])
#' @param ... parameters sent to [airGR::CreateInputsModel]:
#'        - `DatesR` [vector] of dates required to create the GR model and CemaNeige module inputs
#'        - `Precip` [vector] time series of potential evapotranspiration (catchment average) (mm/time step)
#'        - `PotEvap` [vector] time series of potential evapotranspiration (catchment average) (mm/time step)
#' @param Qinf Matrix or data frame of numeric containing observed flow (mm/time step). Column names correspond to node IDs
#'
#' @return \emph{InputsModel} object for one.
#' @noRd
CreateOneGRiwrmInputsModel <- function(
  id,
  griwrm,
  DatesR,
  ...,
  Qinf,
  Qmin,
  Qrelease,
  IsHyst,
  FUN_REGUL
) {
  np <- getNodeProperties(id, griwrm)

  if (np$Diversion) {
    rowDiv <- which(griwrm$id == id & griwrm$model == "Diversion")
    diversionOutlet <- griwrm$down[rowDiv]
  }

  g2 <- griwrm[getDiversionRows(griwrm, TRUE), ]
  node <- g2[g2$id == id, ]
  if (node$model == "Ungauged") {
    FUN_MOD <- g2$model[g2$id == node$donor]
  } else {
    FUN_MOD <- node$model
  }

  # Set hydraulic parameters
  UpstreamNodeRows <- which(griwrm$down == id & !is.na(griwrm$down))
  Qupstream <- NULL
  LengthHydro <- NULL
  BasinAreas <- NULL

  if (length(UpstreamNodeRows) > 0) {
    # Sub-basin with hydraulic routing
    Qupstream <- NULL
    Qupstream <- as.matrix(cbind(
      Qinf[,
        colnames(Qinf)[colnames(Qinf) %in% griwrm$id[UpstreamNodeRows]],
        drop = FALSE
      ],
      Qrelease[,
        colnames(Qrelease)[colnames(Qrelease) %in% griwrm$id[UpstreamNodeRows]],
        drop = FALSE
      ]
    ))
    # Qupstream completion with zeros for all upstream nodes
    Qupstream0 <- matrix(
      0,
      nrow = length(DatesR),
      ncol = length(UpstreamNodeRows)
    )
    colnames(Qupstream0) <- griwrm$id[UpstreamNodeRows]
    if (is.null(Qupstream) || ncol(Qupstream) == 0) {
      Qupstream <- Qupstream0
    } else {
      Qupstream0[, colnames(Qupstream)] <- Qupstream
      Qupstream <- Qupstream0
    }
    upstreamDiversion <- which(
      sapply(griwrm$id[UpstreamNodeRows], function(id) {
        np <- getNodeProperties(id, griwrm)
        np$Diversion
      })
    )
    if (length(upstreamDiversion) > 0) {
      Qupstream[, upstreamDiversion] <- -Qupstream[, upstreamDiversion]
    }
    LengthHydro <- griwrm$length[UpstreamNodeRows]
    names(LengthHydro) <- griwrm$id[UpstreamNodeRows]
    upstreamAreas <- sapply(UpstreamNodeRows, getNodeBasinArea, griwrm = griwrm)
    BasinAreas <- c(
      upstreamAreas,
      node$area - sum(upstreamAreas, na.rm = TRUE)
    )
    if (!is.na(node$area)) {
      if (BasinAreas[length(BasinAreas)] < 0) {
        stop(sprintf(
          "Area of the catchment %s must be greater than the sum of the areas of its upstream catchments",
          id
        ))
      }
    }
    names(BasinAreas) <- c(griwrm$id[UpstreamNodeRows], id)
  }

  FUN_MOD_REAL <- FUN_MOD
  if (np$Reservoir) {
    FUN_MOD <- "RunModel_Lag"
    FUN_MOD_REAL <- "RunModel_Reservoir"
  }
  # Set model inputs with the **airGR** function
  InputsModel <- CreateInputsModel(
    FUN_MOD,
    DatesR = DatesR,
    ...,
    Qupstream = Qupstream,
    LengthHydro = LengthHydro,
    BasinAreas = BasinAreas
  )

  # Add Identifiers of connected nodes in order to be able to update them with simulated flows
  InputsModel$id <- id
  InputsModel$down <- node$down
  if (length(UpstreamNodeRows) > 0) {
    InputsModel$UpstreamNodes <- griwrm$id[UpstreamNodeRows]
    InputsModel$UpstreamIsModeled <- !is.na(griwrm$model[UpstreamNodeRows])
    names(InputsModel$UpstreamIsModeled) <- InputsModel$UpstreamNodes
    InputsModel$UpstreamVarQ <- ifelse(
      !is.na(griwrm$model[UpstreamNodeRows]) &
        griwrm$model[UpstreamNodeRows] == "Diversion",
      "Qdiv_m3",
      "Qsim_m3"
    )
    names(InputsModel$UpstreamVarQ) <- InputsModel$UpstreamNodes
  } else {
    InputsModel$BasinAreas <- node$area
  }

  # Add the model function
  InputsModel$FUN_MOD <- FUN_MOD
  featModel <- .GetFeatModel(InputsModel, IsHyst)
  # inUngaugedCluster: Ungauged node with downstream donor
  # including reservoirs between ungauged nodes and donor
  InputsModel$inUngaugedCluster <- node$donor != id &&
    isNodeDownstream(griwrm, id, node$donor)
  # isReceiver: Ungauged node with not downstream donor
  InputsModel$isReceiver <- node$model == "Ungauged" &&
    !isNodeDownstream(griwrm, id, node$donor)
  InputsModel$gaugedId <- ifelse(node$model == "Ungauged", node$donor, id)
  InputsModel$hasUngaugedNodes <- hasUngaugedNodes(id, griwrm)
  InputsModel$model <-
    list(
      indexParamUngauged = ifelse(inherits(InputsModel, "SD"), 0, 1) +
        seq.int(featModel$NbParam),
      hasX4 = grepl("RunModel_(CemaNeige|)GR[456][HJ]", FUN_MOD),
      iX4 = ifelse(inherits(InputsModel, "SD"), 5, 4),
      IsHyst = featModel$IsHyst
    )
  InputsModel$hasDiversion <- np$Diversion
  InputsModel$isReservoir <- np$Reservoir

  # Add specific properties for Diversion and Reservoir nodes
  if (np$Diversion) {
    InputsModel$diversionOutlet <- diversionOutlet
    InputsModel$Qdiv <- -Qinf[, id, drop = TRUE]
    InputsModel$Qmin <- Qmin
  }
  if (np$Reservoir) {
    if (!is.null(Qrelease) && id %in% colnames(Qrelease)) {
      # Fill reservoir release with Qinf
      InputsModel$Qrelease <- Qrelease[, id, drop = TRUE]
      if (any(is.na(InputsModel$Qrelease))) {
        message(
          "NA values detected in Qrelease: on these time steps, the reservoir will operate in pass-through mode and will not apply release constraints."
        )
      }
    }
  }

  # Add regulation function
  InputsModel$FUN_REGUL <- FUN_REGUL

  # Add class for S3 process (Prequel of HYCAR-Hydro/airgr#60)
  class(InputsModel) <- c(FUN_MOD_REAL, class(InputsModel))

  return(InputsModel)
}


#' Check of time steps of the model for all nodes and return the time step in seconds
#'
#' Function that is called inside [CreateInputsModel.GRiwrm] for defining the time step of the complete model
#'
#' The time step of a node is taken from the `hourly` or `daily` class that
#' **airGR** gives to its `InputsModel`. This is available for the models with
#' a rainfall-runoff model and for the reservoir nodes (whose `InputsModel` is
#' created with `RunModel_Lag`, see [CreateOneGRiwrmInputsModel]). When no node
#' carries such a class, the time step is derived from the dates of the model
#' inputs (see [getDatesTimeStep]) (#216).
#'
#' @param InputsModel \[object of class `GRiwrmInputsModel`\]
#'
#' @return [numeric] time step in seconds
#' @noRd
getModelTimeStep <- function(InputsModel) {
  TS <- sapply(InputsModel, function(x) {
    if (inherits(x, "hourly")) {
      return(60 * 60)
    } else if (inherits(x, "daily")) {
      return(60 * 60 * 24)
    }
    return(NA_real_)
  })
  if (all(is.na(TS))) {
    # No model of the network carries an **airGR** time step class:
    # the time step is derived from the dates of the model inputs (#216)
    TS <- sapply(InputsModel, function(x) getDatesTimeStep(x$DatesR))
  }
  TS <- TS[!is.na(TS)]
  if (length(unique(TS)) != 1) {
    stop("Time steps of the model of all nodes should be identical")
  }
  return(unique(TS))
}


#' Return the time step in seconds derived from the dates of a model input
#'
#' Used by [getModelTimeStep] when the model of a node does not carry an
#' **airGR** `hourly` or `daily` class. Only the time steps supported by
#' **airGR** models are accepted: hourly and daily.
#'
#' @param DatesR \[object of class `POSIXct` or `POSIXlt`\] the `DatesR` element
#'        of an **airGR** `InputsModel` (see [airGR::CreateInputsModel])
#'
#' @return [numeric] time step in seconds
#' @noRd
getDatesTimeStep <- function(DatesR) {
  if (is.null(DatesR) || length(DatesR) < 2) {
    stop(
      "The time step of the model cannot be derived: at least two dates are required in DatesR"
    )
  }
  TS <- unique(diff(as.numeric(as.POSIXct(DatesR))))
  if (length(TS) != 1) {
    stop("The dates of the model inputs should be regularly spaced")
  }
  if (!(TS %in% c(60 * 60, 60 * 60 * 24))) {
    stop(sprintf(
      "The time step of the model (%g seconds) is not supported: only hourly (%d seconds) and daily (%d seconds) time steps are",
      TS,
      60 * 60,
      60 * 60 * 24
    ))
  }
  return(TS)
}

#' Select the node input for input arguments of [airGR::CreateInputsModel]
#'
#' @param x [matrix] [data.frame] or named [vector] the input argument
#' @param id [character] the id of the node
#' @param unset default value if the id is not found in `x`
#'
#' @return the selected column or value in respect to `id`
#' @noRd
getInputBV <- function(x, id, unset = NULL) {
  if (is.null(x)) {
    return(unset)
  }
  if (is.matrix(x) || is.data.frame(x)) {
    if (!id %in% colnames(x)) {
      return(unset)
    }
  } else {
    # vector (for PrecipScale, ZInputs and NLayers)
    if (length(x) == 1 && is.null(names(x))) {
      return(x)
    } else if (!id %in% names(x)) {
      return(unset)
    } else {
      return(x[id])
    }
  }
  return(x[, id])
}


#' Check if current node contains ungauged nodes that shares its parameters
#'
#' @param id id [character] Id of the current node
#' @param griwrm See [CreateGRiwrm])
#'
#' @return A [logical], `TRUE` if the node `id` contains ungauged nodes.
#'
#' @noRd
hasUngaugedNodes <- function(id, griwrm) {
  g <- griwrm[!is.na(griwrm$model), ]
  idsWithCurrentAsDonor <- g$id[g$id != id & !is.na(g$donor) & g$donor == id]
  if (length(idsWithCurrentAsDonor) == 0) {
    return(FALSE)
  }
  areNodesUpstream <- sapply(idsWithCurrentAsDonor, function(x) {
    isNodeUpstream(g, id, x)
  })
  if (!any(areNodesUpstream)) {
    return(FALSE)
  }
  g_red <- g[g$id %in% idsWithCurrentAsDonor[areNodesUpstream], ]
  if (any(g_red$model == "Ungauged")) {
    return(TRUE)
  }
  return(FALSE)
}


#' function to extract model features partially copied from airGR:::.GetFeatModel
#' @importFrom utils tail
#' @noRd
.GetFeatModel <- function(InputsModel, IsHyst) {
  path <- system.file("modelsFeatures/FeatModelsGR.csv", package = "airGR")
  FeatMod <- read.table(
    path,
    header = TRUE,
    sep = ";",
    stringsAsFactors = FALSE
  )
  NameFunMod <- ifelse(
    test = FeatMod$Pkg %in% "airGR",
    yes = paste("RunModel", FeatMod$NameMod, sep = "_"),
    no = FeatMod$NameMod
  )
  IdMod <- which(sapply(NameFunMod, FUN = function(x) {
    identical(InputsModel$FUN_MOD, x)
  }))
  if (length(IdMod) < 1) {
    stop("'FUN_MOD' must be one of ", paste(NameFunMod, collapse = ", "))
  }
  FeatMod <- as.list(FeatMod[IdMod, ])
  FeatMod$IsSD <- inherits(InputsModel, "SD")
  if (FeatMod$IsSD) {
    FeatMod$NbParam <- FeatMod$NbParam + 1
  }
  FeatMod$IsHyst <- FALSE
  if (grepl("CemaNeige", FeatMod$NameMod)) {
    FeatMod$IsHyst <- IsHyst
    if (IsHyst) {
      FeatMod$NbParam <- FeatMod$NbParam + 2
    }
  }
  return(FeatMod)
}


#' Return the row indices of the direct upstream non-Diversion nodes of a node
#'
#' @param griwrm A GRiwrm
#' @param id [character] the ID of the node
#'
#' @return [integer] the row indices in the GRiwrm network of the direct
#'   upstream nodes of the node (Diversion nodes excluded)
#' @noRd
#'
directUpstreamNodes <- function(griwrm, id) {
  Diversions <- !is.na(griwrm$model) & griwrm$model == "Diversion"
  which(griwrm$down == id & !is.na(griwrm$down) & !Diversions)
}


#' Return the basin area of a node
#'
#' If the current node doesn't have an area (for example, for a Reservoir,
#' a Direct Injection, or a [airGR::RunModel_Lag]), this function return the sum
#' of the basin areas of the upstream nodes.
#'
#' @param i [integer] row number in the GRiwrm network
#' @param griwrm A GRiwrm
#'
#' @return The basin area of the node
#' @noRd
#'
getNodeBasinArea <- function(i, griwrm) {
  area <- griwrm$area[i]
  if (!is.na(area)) {
    return(area)
  }
  Diversions <- !is.na(griwrm$model) & griwrm$model == "Diversion"
  if (i %in% which(Diversions)) {
    return(NA)
  }
  UpstreamNodeRows <- directUpstreamNodes(griwrm, griwrm$id[i])
  if (length(UpstreamNodeRows) > 0) {
    upstreamAreas <- sapply(UpstreamNodeRows, getNodeBasinArea, griwrm = griwrm)
    return(sum(upstreamAreas, na.rm = TRUE))
  } else {
    return(NA)
  }
}


#' Return the local sub-basin area of a node
#'
#' The local sub-basin area is the part of the catchment of the node for which
#' the meteorological data of the node itself are the "real" data: it is the
#' total area of the catchment at the node (see `getNodeBasinArea`) minus the
#' total areas of the catchments of the direct upstream nodes.
#'
#' @param id [character] the ID of the node
#' @param griwrm A GRiwrm
#'
#' @return The local sub-basin area of the node in km2 (NA when unknown)
#' @noRd
#'
getNodeLocalArea <- function(id, griwrm) {
  i <- which(griwrm$id == id)
  if (length(i) != 1) {
    return(NA_real_)
  }
  total <- getNodeBasinArea(i, griwrm)
  UpstreamNodeRows <- directUpstreamNodes(griwrm, id)
  if (length(UpstreamNodeRows) == 0) {
    return(total)
  }
  total -
    sum(
      sapply(UpstreamNodeRows, getNodeBasinArea, griwrm = griwrm),
      na.rm = TRUE
    )
}
