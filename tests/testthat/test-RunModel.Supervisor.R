skip_on_cran()

# data set up
e <- setupRunModel()
# variables are copied from environment 'e' to the current environment
# https://stackoverflow.com/questions/9965577/r-copy-move-one-environment-to-another
for (x in ls(e)) {
  assign(x, get(x, e))
}

test_that("RunModel.Supervisor with no regulation should returns same results as RunModel.GRiwrmInputsModel", {
  sv <- CreateSupervisor(InputsModel)
  OM_Supervisor <- RunModel(
    sv,
    RunOptions = RunOptions,
    Param = ParamMichel
  )
  invisible(lapply(griwrm$id, function(id) {
    expect_equal(
      sort(names(OM_GriwrmInputs[[!!id]])),
      sort(names(OM_Supervisor[[!!id]]))
    )
    lapply(names(OM_Supervisor[[id]]), function(x) {
      expect_equal(OM_Supervisor[[!!id]][[!!x]], OM_GriwrmInputs[[!!id]][[!!x]])
    })
  }))
})

# Add 2 nodes to the network
nodes2 <- rbind(
  nodes,
  data.frame(
    id = c("R1", "R2"),
    down = "54057",
    length = 100,
    area = NA,
    model = NA
  )
)
griwrm2 <- CreateGRiwrm(nodes2)

# Add Qinf for the 2 new nodes and create InputsModel
Qinf <- matrix(data = rep(0, 2 * length(DatesR)), ncol = 2)
colnames(Qinf) <- c("R1", "R2")
InputsModel <-
  CreateInputsModel(griwrm2, DatesR, Precip, PotEvap, Qinf)

test_that("RunModel.Supervisor with two regulations that cancel each other out should returns same results as RunModel.GRiwrmInputsModel", {
  # Create Supervisor
  sv <- CreateSupervisor(InputsModel)
  # Function to withdraw half of the measured flow
  fWithdrawal <- function(y) {
    -y / 2
  }
  # Function to release half of the the measured flow
  fRelease <- function(y) {
    y / 2
  }
  # Controller that withdraw half of the flow measured at node "54002" at location "R1"
  CreateController(
    sv,
    "Withdrawal",
    Y = c("54002"),
    U = c("R1"),
    FUN = fWithdrawal
  )
  # Controller that release half of the flow measured at node "54002" at location "R2"
  CreateController(sv, "Release", Y = c("54002"), U = c("R2"), FUN = fRelease)

  OM_Supervisor <- RunModel(
    sv,
    RunOptions = RunOptions,
    Param = ParamMichel
  )
  expect_equal(OM_Supervisor[["54057"]]$Qsim, OM_GriwrmInputs[["54057"]]$Qsim)
})

test_that("RunModel.Supervisor with multi time steps controller, two regulations
          in 1 centralised controller that cancel each other out should returns
          same results as RunModel.GRiwrmInputsModel", {
  sv <- CreateSupervisor(InputsModel, TimeStep = 10L)
  fEverything <- function(y) {
    m <- matrix(c(y[, 1] / 2, -y[, 1] / 2), ncol = 2)
  }
  CreateController(
    sv,
    "Everything",
    Y = c("54002", "54032"),
    U = c("R1", "R2"),
    FUN = fEverything
  )
  OM_Supervisor <- RunModel(
    sv,
    RunOptions = RunOptions,
    Param = ParamMichel
  )
  expect_equal(OM_Supervisor[["54057"]]$Qsim, OM_GriwrmInputs[["54057"]]$Qsim)
})

test_that("RunModel.Supervisor with NA values in Qupstream", {
  # Create Supervisor
  InputsModel$`54057`$Qupstream[, c("R1", "R2")] <- NA
  sv <- CreateSupervisor(InputsModel)
  # Function to withdraw half of the measured flow
  fWithdrawal <- function(y) {
    -y / 2
  }
  # Function to release half of the the measured flow
  fRelease <- function(y) {
    y / 2
  }
  # Controller that withdraw half of the flow measured at node "54002" at location "R1"
  CreateController(
    sv,
    "Withdrawal",
    Y = c("54002"),
    U = c("R1"),
    FUN = fWithdrawal
  )
  # Controller that release half of the flow measured at node "54002" at location "R2"
  CreateController(sv, "Release", Y = c("54002"), U = c("R2"), FUN = fRelease)

  OM_Supervisor <- RunModel(
    sv,
    RunOptions = RunOptions,
    Param = ParamMichel
  )
  expect_equal(OM_Supervisor[["54057"]]$Qsim[1:3], rep(as.double(NA), 3))
  expect_equal(
    OM_Supervisor[["54057"]]$Qsim[4:length(IndPeriod_Run)],
    OM_GriwrmInputs[["54057"]]$Qsim[4:length(IndPeriod_Run)]
  )
})

test_that("RunModel.Supervisor with diversion node should not produce NAs", {
  nodes_div <- nodes
  nodes_div <- rbind(
    nodes_div,
    data.frame(
      id = "54001",
      down = "54029",
      length = 25,
      model = "Diversion",
      area = NA
    )
  )
  nodes_div <- nodes_div[order(nodes_div$model), ]
  g_div <- CreateGRiwrm(nodes_div)
  Qinf <- matrix(data = rep(0, length(DatesR)), ncol = 1)
  colnames(Qinf) <- "54001"
  e <- setupRunModel(griwrm = g_div, runRunModel = FALSE, Qinf = Qinf)
  for (x in ls(e)) {
    assign(x, get(x, e))
  }
  sv <- CreateSupervisor(InputsModel, TimeStep = 1L)
  logicFunFactory <- function(sv) {
    #' @param Y Flow measured at "54002" the previous time step
    function(Y) {
      Qnat <- Y
      #  We need to remove the diverted flow to compute the natural flow at "54002"
      lastU <- sv$controllers[[sv$controller.id]]$U
      if (length(lastU) > 0) {
        Qnat <- max(0, Y + lastU)
      }
      return(-max(5.3 * 86400 - Qnat, 0))
    }
  }
  CreateController(
    sv,
    ctrl.id = "Low flow support",
    Y = "54029",
    U = "54001",
    FUN = logicFunFactory(sv)
  )
  ParamMichel$`54029` <- c(1, ParamMichel$`54029`)
  OM_Supervisor <- RunModel(
    sv,
    RunOptions = RunOptions,
    Param = ParamMichel
  )
  expect_true(all(OM_Supervisor$`54001`$Qdiv_m3 >= 0))
  lapply(OM_Supervisor, function(OM) {
    expect_false(any(is.na(OM$Qsim)))
    expect_false(any(is.na(OM$Qsim_m3)))
  })
})

test_that("RunModel.Supervisor should be able to run without warm-up period", {
  sv <- CreateSupervisor(InputsModel)
  RO <- CreateRunOptions(
    InputsModel,
    IndPeriod_WarmUp = 0L,
    IndPeriod_Run = 1:165
  )
  Param <- ParamMichel
  Param$`54057`[1] <- 0.01 # Low velocity to having several time steps in the lag
  OM_Supervisor <- RunModel(
    sv,
    RunOptions = RO,
    Param = Param
  )
  lapply(OM_Supervisor, function(OM) {
    expect_false(any(is.na(OM$Qsim)))
    expect_false(any(is.na(OM$Qsim_m3)))
  })
})

# #220: the network of the ticket MRE: a reservoir node (BPV) fed by unmodelled
# direct injections and carrying a Diversion row, plus one GR4J node so that the
# supervisor has a node with a Qsim to store.
# Analytic expectations (daily step, no warm-up, V0 = Vmax/2):
#   Vsim    = 1118643/2 + 400000 - 110000 - 290000 = 559321.5 at every step
#   Qdiv_m3 = 290000 (the demand) and Qsim_m3 = 0 (Qrelease = 0)
setupReservoirDiversion <- function(divOutlet = NA, warmUp = 0L) {
  nTS <- 10L
  datesR <- seq(
    as.POSIXct("2020-01-01", tz = "UTC"),
    by = "day",
    length.out = nTS
  )
  nodesR <- data.frame(
    id = c("INJ", "CONS", "BPV", "BPV", "DUMMY"),
    down = c("BPV", "BPV", NA, divOutlet, NA),
    # a Diversion row with a defined downstream node requires a length, zero so
    # that the diverted volume reaches the receiving node at the same time step,
    # and NA when the diverted volume leaves the network
    length = c(0, 0, NA, if (is.na(divOutlet)) NA else 0, NA),
    area = c(NA_real_, NA_real_, NA_real_, NA_real_, 100),
    model = c(NA, NA, "RunModel_Reservoir", "Diversion", "RunModel_GR4J"),
    stringsAsFactors = FALSE
  )
  if (!is.na(divOutlet)) {
    nodesR <- rbind(
      nodesR,
      data.frame(
        id = divOutlet,
        down = NA,
        length = NA,
        area = NA,
        model = "RunModel_Reservoir",
        stringsAsFactors = FALSE
      )
    )
  }
  griwrmR <- CreateGRiwrm(nodesR)
  Precip <- PotEvap <- matrix(0, nTS, 1, dimnames = list(NULL, "DUMMY"))
  Qrelease <- data.frame(BPV = rep(0, nTS))
  if (!is.na(divOutlet)) {
    # NA release: the receiving reservoir works in pass-through mode
    Qrelease[[divOutlet]] <- rep(NA_real_, nTS)
  }
  inputsR <- suppressWarnings(
    CreateInputsModel(
      griwrmR,
      DatesR = datesR,
      Precip = Precip,
      PotEvap = PotEvap,
      Qinf = data.frame(
        INJ = rep(400000, nTS),
        CONS = rep(-110000, nTS),
        BPV = rep(-290000, nTS)
      ),
      Qrelease = Qrelease
    )
  )
  # no warm-up period by default, as in the MRE of the ticket: the warnings of
  # airGR about the default states initialisation are not what is under test
  # there; `warmUp` adds a warm-up tranche before the run period
  runOptionsR <- suppressWarnings(
    CreateRunOptions(
      inputsR,
      IndPeriod_WarmUp = if (warmUp > 0) seq_len(warmUp) else 0L,
      IndPeriod_Run = if (warmUp > 0) seq.int(warmUp + 1, nTS) else seq_len(nTS)
    )
  )
  paramR <- list(
    BPV = c(1118643, 1),
    DUMMY = c(100, 2, 500, 0.5)
  )
  if (!is.na(divOutlet)) {
    paramR[[divOutlet]] <- c(1e7, 1)
  }
  return(list(
    griwrm = griwrmR,
    InputsModel = inputsR,
    RunOptions = runOptionsR,
    Param = paramR,
    nTS = nTS
  ))
}

# #220: a network with no node producing a Qsim item: two reservoirs in series
# fed by an unmodelled direct injection, the upstream one carrying a Diversion
# row. No GR4J node is left as a fallback: the time step of the model is derived
# from the dates of the inputs (#216).
# Analytic expectations (daily time step, Vmax = 1e6 and V0 = Vmax/2 for RES1,
# inflow +400000, demand 100000 abstracted by the Diversion row of RES1, targeted
# release 200000):
#   RES1 Qdiv_m3   = 100000 at every time step
#   RES1 Vsim      = 600000, 700000, 800000, 900000, 1000000, 1000000
#   RES1 Qsim_m3   = 200000 at the first five time steps, 300000 at the sixth
#                    (the release is increased by the overflow above Vmax)
#   RES2 Qinflows_m3 = Qsim_m3 of RES1 (length 0 routing), Vmax = 1e7 with
#                    Qrelease = 0 gives Vsim = 5000000 + cumsum(Qinflows_m3)
setupReservoirOnly <- function() {
  nTS <- 6L
  datesR <- seq(
    as.POSIXct("2020-01-01", tz = "UTC"),
    by = "day",
    length.out = nTS
  )
  nodesR <- data.frame(
    id = c("INJ", "RES1", "RES1", "RES2"),
    down = c("RES1", NA, "RES2", NA),
    length = c(0, NA, 0, NA),
    area = NA_real_,
    model = c(NA, "Diversion", "RunModel_Reservoir", "RunModel_Reservoir"),
    stringsAsFactors = FALSE
  )
  griwrmR <- CreateGRiwrm(nodesR)
  inputsR <- suppressWarnings(
    CreateInputsModel(
      griwrmR,
      DatesR = datesR,
      Qinf = data.frame(
        INJ = rep(400000, nTS),
        RES1 = rep(-100000, nTS)
      ),
      Qrelease = data.frame(
        RES1 = rep(200000, nTS),
        RES2 = rep(0, nTS)
      )
    )
  )
  runOptionsR <- suppressWarnings(
    CreateRunOptions(
      inputsR,
      IndPeriod_Run = seq_len(nTS)
    )
  )
  return(list(
    griwrm = griwrmR,
    InputsModel = inputsR,
    RunOptions = runOptionsR,
    Param = list(RES1 = c(1e6, 1), RES2 = c(1e7, 1)),
    nTS = nTS
  ))
}

runQuiet <- function(expr) {
  suppressWarnings(suppressMessages(expr))
}

# names of the numeric items of an OutputsModel for which predicate is TRUE
itemNamesWhere <- function(OM, pred) {
  names(OM)[vapply(OM, pred, logical(1))]
}

# names of the warm-up items restituted in the RunOptions of an OutputsModel
warmUpItemNames <- function(OM) {
  grep("^WarmUp", names(OM$RunOptions), value = TRUE)
}

test_that("RunModel.Supervisor does not apply the Diversion post-process to a reservoir node", {
  e <- setupReservoirDiversion()
  OM_Plain <- runQuiet(
    RunModel(
      e$InputsModel,
      RunOptions = e$RunOptions,
      Param = e$Param
    )
  )
  sv <- CreateSupervisor(e$InputsModel)
  OM_Supervisor <- runQuiet(
    RunModel(
      sv,
      RunOptions = e$RunOptions,
      Param = e$Param
    )
  )
  # the abstraction realised by RunModel_Reservoir is kept, not recomputed from
  # the released flow by the river rule of RunModel_Diversion
  expect_equal(OM_Supervisor[["BPV"]]$Qdiv_m3, rep(290000, e$nTS))
  expect_equal(OM_Supervisor[["BPV"]]$Vsim, rep(559321.5, e$nTS))
  expect_equal(OM_Supervisor[["BPV"]]$Qsim_m3, rep(0, e$nTS))
  # the supervised outputs of the reservoir node are the ones of the plain path
  expect_equal(
    sort(names(OM_Supervisor[["BPV"]])),
    sort(names(OM_Plain[["BPV"]]))
  )
  lapply(
    setdiff(names(OM_Supervisor[["BPV"]]), c("RunOptions", "StateEnd")),
    function(nm) {
      expect_equal(
        OM_Supervisor[["BPV"]][[nm]],
        OM_Plain[["BPV"]][[nm]],
        info = nm
      )
    }
  )
  # the Diversion post-process used to write Qsim_m3 / sum(BasinAreas) = NaN
  nanItems <- itemNamesWhere(
    OM_Supervisor[["BPV"]],
    function(v) is.numeric(v) && any(is.nan(v))
  )
  expect_equal(nanItems, character(0))
})

test_that("RunModel.Supervisor with a controller on the Qdiv of a reservoir node
           realises the demanded abstraction", {
  e <- setupReservoirDiversion()
  OM_Plain <- runQuiet(
    RunModel(
      e$InputsModel,
      RunOptions = e$RunOptions,
      Param = e$Param
    )
  )
  sv <- CreateSupervisor(e$InputsModel)
  # the sign convention of a Qdiv controller is the one of a DirectInjection:
  # a negative U abstracts water (see setDataToLocation)
  invisible(
    CreateController(
      sv,
      ctrl.id = "alimStock",
      Y = "BPV$Vsim",
      U = "BPV$Qdiv",
      FUN = function(y) {
        rep(-290000, length(y))
      }
    )
  )
  OM_Supervisor <- runQuiet(
    RunModel(
      sv,
      RunOptions = e$RunOptions,
      Param = e$Param
    )
  )
  expect_equal(OM_Supervisor[["BPV"]]$Qdiv_m3, rep(290000, e$nTS))
  expect_equal(OM_Supervisor[["BPV"]]$Vsim, rep(559321.5, e$nTS))
  expect_equal(
    OM_Supervisor[["BPV"]]$Qdiv_m3,
    OM_Plain[["BPV"]]$Qdiv_m3
  )
  expect_equal(OM_Supervisor[["BPV"]]$Vsim, OM_Plain[["BPV"]]$Vsim)
})

test_that("RunModel.Supervisor propagates the volume diverted by a reservoir node
           to the outlet of its diversion", {
  e <- setupReservoirDiversion(divOutlet = "LAKE")
  OM_Plain <- runQuiet(
    RunModel(
      e$InputsModel,
      RunOptions = e$RunOptions,
      Param = e$Param
    )
  )
  sv <- CreateSupervisor(e$InputsModel)
  OM_Supervisor <- runQuiet(
    RunModel(
      sv,
      RunOptions = e$RunOptions,
      Param = e$Param
    )
  )
  # the receiving node gets the abstraction realised by RunModel_Reservoir, not
  # the one recomputed from the released flow
  expect_equal(OM_Supervisor[["LAKE"]]$Qinflows_m3, rep(290000, e$nTS))
  expect_equal(
    OM_Supervisor[["LAKE"]]$Qinflows_m3,
    OM_Plain[["LAKE"]]$Qinflows_m3
  )
  expect_equal(
    sum(OM_Supervisor[["LAKE"]]$Qinflows_m3),
    sum(OM_Supervisor[["BPV"]]$Qdiv_m3)
  )
})

test_that("RunModel.Supervisor archives the outputs of a reservoir that has no modelled upstream", {
  # the configuration that used to fail with
  # "number of items to replace is not a multiple of replacement length": the
  # reservoir is fed only by unmodelled direct injections, so the model of the
  # node has no routed inflow to return for the archived Qinflows_m3 item
  e <- setupReservoirDiversion()
  sv <- CreateSupervisor(e$InputsModel)
  errorMessage <- tryCatch(
    {
      OM_Supervisor <- runQuiet(
        RunModel(
          sv,
          RunOptions = e$RunOptions,
          Param = e$Param
        )
      )
      NULL
    },
    error = function(e) {
      conditionMessage(e)
    }
  )
  expect_null(
    errorMessage,
    info = paste("supervised run failed:", errorMessage)
  )
  # an item that is not produced by the model is not archived, and is not
  # restituted as an all-NA series either
  archivedNA <- itemNamesWhere(
    OM_Supervisor[["BPV"]],
    function(v) is.numeric(v) && all(is.na(v))
  )
  expect_equal(archivedNA, character(0))
})

test_that("RunModel.Supervisor restitutes the warm-up items of the model of a node", {
  # same network as the MRE of the ticket, with a warm-up tranche before the run
  # period: the supervised path runs the warm-up in a separate pass and used to
  # drop every warm-up item produced by the model of a node except Qsim_m3 (#220)
  e <- setupReservoirDiversion(warmUp = 5L)
  OM_Plain <- runQuiet(
    RunModel(
      e$InputsModel,
      RunOptions = e$RunOptions,
      Param = e$Param
    )
  )
  sv <- CreateSupervisor(e$InputsModel)
  OM_Supervisor <- runQuiet(
    RunModel(
      sv,
      RunOptions = e$RunOptions,
      Param = e$Param
    )
  )
  # analytic expectations of the warm-up tranche, daily time step and V0 = Vmax/2:
  # the storage is kept at Vmax/2 because the net inflow (400000 - 110000) equals
  # the abstracted demand, and Qrelease = 0 keeps the whole remaining volume
  expect_equal(OM_Supervisor[["BPV"]]$RunOptions$WarmUpVsim, rep(559321.5, 5))
  expect_equal(OM_Supervisor[["BPV"]]$RunOptions$WarmUpQdiv_m3, rep(290000, 5))
  expect_equal(OM_Supervisor[["BPV"]]$RunOptions$WarmUpQover_m3, rep(0, 5))
  expect_equal(OM_Supervisor[["BPV"]]$RunOptions$WarmUpQsim_m3, rep(0, 5))
  # item by item, the warm-up items of the supervised path are the ones of the
  # plain path: same names, same values, for every node of the network
  expect_equal(names(OM_Supervisor), names(OM_Plain))
  for (id in names(OM_Plain)) {
    expect_equal(
      sort(names(OM_Supervisor[[id]])),
      sort(names(OM_Plain[[id]])),
      info = id
    )
    expect_equal(
      warmUpItemNames(OM_Supervisor[[id]]),
      warmUpItemNames(OM_Plain[[id]]),
      info = id
    )
    for (warmUpItem in warmUpItemNames(OM_Plain[[id]])) {
      expect_equal(
        OM_Supervisor[[id]]$RunOptions[[warmUpItem]],
        OM_Plain[[id]]$RunOptions[[warmUpItem]],
        info = paste(id, warmUpItem)
      )
    }
  }
})

test_that("RunModel.Supervisor runs a network in which no node produces Qsim", {
  # the configuration that used to fail with "non-numeric matrix extent": the
  # number of rows of the matrices used to archive the step by step outputs was
  # taken from the Qsim item of the nodes, an item that no node of this network
  # produces (#220)
  e <- setupReservoirOnly()
  OM_Plain <- runQuiet(
    RunModel(
      e$InputsModel,
      RunOptions = e$RunOptions,
      Param = e$Param
    )
  )
  sv <- CreateSupervisor(e$InputsModel)
  OM_Supervisor <- runQuiet(
    RunModel(
      sv,
      RunOptions = e$RunOptions,
      Param = e$Param
    )
  )
  expect_equal(OM_Supervisor[["RES1"]]$Qdiv_m3, rep(1e5, e$nTS))
  expect_equal(
    OM_Supervisor[["RES1"]]$Vsim,
    c(6e5, 7e5, 8e5, 9e5, 1e6, 1e6)
  )
  expect_equal(
    OM_Supervisor[["RES1"]]$Qsim_m3,
    c(2e5, 2e5, 2e5, 2e5, 2e5, 3e5)
  )
  expect_equal(OM_Supervisor[["RES1"]]$Qover_m3, rep(0, e$nTS))
  # the downstream reservoir has a modelled upstream, so it returns its inflows
  expect_equal(
    OM_Supervisor[["RES2"]]$Qinflows_m3,
    c(2e5, 2e5, 2e5, 2e5, 2e5, 3e5)
  )
  expect_equal(
    OM_Supervisor[["RES2"]]$Vsim,
    c(5.2e6, 5.4e6, 5.6e6, 5.8e6, 6e6, 6.3e6)
  )
  # no item archived for a reservoir of such a network is restituted as an
  # all-NA series
  archivedNA <- itemNamesWhere(
    OM_Supervisor[["RES1"]],
    function(v) is.numeric(v) && all(is.na(v))
  )
  expect_equal(archivedNA, character(0))
  # item by item, the supervised outputs are the ones of the plain path
  expect_equal(names(OM_Supervisor), names(OM_Plain))
  for (id in names(OM_Plain)) {
    expect_equal(
      sort(names(OM_Supervisor[[id]])),
      sort(names(OM_Plain[[id]])),
      info = id
    )
    for (outputItem in setdiff(names(OM_Plain[[id]]), c("RunOptions"))) {
      expect_equal(
        OM_Supervisor[[id]][[outputItem]],
        OM_Plain[[id]][[outputItem]],
        info = paste(id, outputItem)
      )
    }
  }
})

test_that("RunModel.Supervisor should be able to run with Yinit", {
  sv <- CreateSupervisor(InputsModel)
  CreateController(
    sv,
    "Controller1",
    Y = c("54002"),
    U = c("R1"),
    FUN = function(Y) -Y
  )
  RO <- CreateRunOptions(
    InputsModel,
    IndPeriod_WarmUp = 0L,
    IndPeriod_Run = 1:165
  )
  Param <- ParamMichel
  Param$`54057`[1] <- 0.01 # Low velocity to having several time steps in the lag
  Yinit <- lapply(sv$controllers, function(ctrl) {
    matrix(123, nrow = sv$.TimeStep, ncol = length(ctrl$Ynodes))
  })
  OM_Supervisor <- RunModel(
    sv,
    RunOptions = RO,
    Param = Param,
    Yinit = Yinit
  )
  expect_equal(attr(OM_Supervisor, "Qm3s")[1, "R1"], -123 / 86400)
})

#' #220: a network where every node but the headwater one has a modelled
#' upstream, with a warm-up tranche before the run period: GR4J `GRUP` feeds
#' GR4J `GROUT` (a GR node with a modelled upstream, whose run period carries the
#' routing items `QsimDown` and `Qover_m3`), which feeds the routing-only node
#' `LAG` (`RunModel_Lag`, a routed node without a runoff model), which feeds the
#' reservoir `DAM`. Daily time step, 15 time steps, 5 of them in the warm-up.
setupModeledUpstream <- function(nTS = 15L, warmUp = 5L) {
  datesR <- seq(
    as.POSIXct("2020-01-01", tz = "UTC"),
    by = "day",
    length.out = nTS
  )
  nodesU <- data.frame(
    id = c("GRUP", "GROUT", "LAG", "DAM"),
    down = c("GROUT", "LAG", "DAM", NA),
    length = c(50, 30, 20, NA),
    area = c(100, 250, NA_real_, NA_real_),
    model = c(
      "RunModel_GR4J",
      "RunModel_GR4J",
      "RunModel_Lag",
      "RunModel_Reservoir"
    ),
    stringsAsFactors = FALSE
  )
  griwrmU <- CreateGRiwrm(nodesU)
  Precip <- matrix(0, nTS, 2, dimnames = list(NULL, c("GRUP", "GROUT")))
  Precip[, "GRUP"] <- 8
  Precip[, "GROUT"] <- 4
  PotEvap <- matrix(2, nTS, 2, dimnames = list(NULL, c("GRUP", "GROUT")))
  inputsU <- suppressWarnings(
    CreateInputsModel(
      griwrmU,
      DatesR = datesR,
      Precip = Precip,
      PotEvap = PotEvap,
      Qrelease = data.frame(DAM = rep(1e5, nTS))
    )
  )
  runOptionsU <- suppressWarnings(
    CreateRunOptions(
      inputsU,
      IndPeriod_WarmUp = seq_len(warmUp),
      IndPeriod_Run = seq.int(warmUp + 1, nTS),
      warnings = FALSE
    )
  )
  return(list(
    griwrm = griwrmU,
    InputsModel = inputsU,
    RunOptions = runOptionsU,
    # the routing celerity is the first parameter of a node with upstream nodes
    Param = list(
      GRUP = c(120, 2, 100, 0.6),
      GROUT = c(3, 120, 2, 100, 0.6),
      LAG = 2,
      DAM = c(2e6, 1)
    ),
    nTS = nTS,
    warmUp = warmUp,
    nRun = nTS - warmUp
  ))
}

test_that("RunModel.Supervisor restitutes the warm-up items of a network with modelled upstream nodes", {
  # the warm-up items restituted under supervision are not only the ones of the
  # reservoirs and direct injections networks: the items written during the
  # warm-up by the model of every node, including the routed nodes that have a
  # modelled upstream, must be restituted with the same name and value as in the
  # plain path (#220)
  e <- setupModeledUpstream()
  OM_Plain <- runQuiet(
    RunModel(
      e$InputsModel,
      RunOptions = e$RunOptions,
      Param = e$Param
    )
  )
  sv <- CreateSupervisor(e$InputsModel)
  OM_Supervisor <- runQuiet(
    RunModel(
      sv,
      RunOptions = e$RunOptions,
      Param = e$Param
    )
  )
  expect_equal(names(OM_Supervisor), names(OM_Plain))
  # the GR node with a modelled upstream does carry the routing items
  expect_true(all(c("QsimDown", "Qover_m3") %in% names(OM_Plain[["GROUT"]])))
  for (id in names(OM_Plain)) {
    plainItems <- warmUpItemNames(OM_Plain[[id]])
    supItems <- warmUpItemNames(OM_Supervisor[[id]])
    expect_gt(length(plainItems), 0)
    if (inherits(e$InputsModel[[id]], "GR")) {
      # for a node with a runoff model, the sets of warm-up items are identical
      expect_equal(sort(supItems), sort(plainItems), info = id)
    } else {
      # for the routed nodes without a runoff model, the supervised path
      # additionally derives `WarmUpQsim` from the archived series (the item is
      # dropped by RunModel_Reservoir and written with the areas of the routing
      # step in the plain path): a pre-existing difference out of the scope of
      # #220, hence the inclusion check. The items written by the model of the
      # node are the ones restituted by #220 and must be there
      expect_true(all(plainItems %in% supItems))
      modelItems <- if (id == "DAM") {
        c("WarmUpVsim", "WarmUpQover_m3", "WarmUpQsim_m3")
      } else {
        c("WarmUpQover_m3", "WarmUpQsim_m3")
      }
      expect_true(all(modelItems %in% supItems))
    }
    for (warmUpItem in plainItems) {
      expect_equal(
        length(OM_Supervisor[[id]]$RunOptions[[warmUpItem]]),
        e$warmUp,
        info = paste(id, warmUpItem)
      )
      expect_equal(
        OM_Supervisor[[id]]$RunOptions[[warmUpItem]],
        OM_Plain[[id]]$RunOptions[[warmUpItem]],
        info = paste(id, warmUpItem)
      )
    }
  }
})

test_that("RunModel.Supervisor restitutes QsimDown of a routed node that has no runoff model", {
  # `QsimDown` is archived for every node with a modelled upstream, not only for
  # the nodes with a runoff model: without it, the supervised run left on this
  # item the value of the last supervised time step, instead of the whole series
  # returned by the plain path (#220)
  e <- setupModeledUpstream()
  OM_Plain <- runQuiet(
    RunModel(
      e$InputsModel,
      RunOptions = e$RunOptions,
      Param = e$Param
    )
  )
  sv <- CreateSupervisor(e$InputsModel)
  OM_Supervisor <- runQuiet(
    RunModel(
      sv,
      RunOptions = e$RunOptions,
      Param = e$Param
    )
  )
  for (id in c("LAG", "DAM")) {
    # the item exists in both paths and has the length of the run period, not
    # the single time step left by the step by step loop
    expect_true("QsimDown" %in% names(OM_Plain[[id]]))
    expect_true("QsimDown" %in% names(OM_Supervisor[[id]]))
    expect_equal(length(OM_Supervisor[[id]]$QsimDown), e$nRun)
    expect_equal(
      OM_Supervisor[[id]]$QsimDown,
      OM_Plain[[id]]$QsimDown,
      info = id
    )
    expect_false(any(is.na(OM_Supervisor[[id]]$QsimDown)))
  }
  # such a node has no runoff contribution of its own: the item is the series of
  # zeros returned by the plain path, restituted for the whole run period
  expect_equal(OM_Supervisor[["LAG"]]$QsimDown, rep(0, e$nRun))
})
