# Warning about the ignored `length` of a direct injection node whose downstream
# node is a reservoir (#223). The networks used here are built by the shared
# helper `nodesInjToReservoir` (tests/testthat/helper_RunModel_Reservoir.R).

# Expected message, anchored so that the test checks the whole message text
msgLengthIgnored <- function(id, down) {
  paste0(
    "^The length of node ",
    id,
    " is not used: its downstream node ",
    down,
    " is a reservoir, so its inflows are added directly to the storage ",
    "\\(no routing\\)\\.$"
  )
}

test_that("warning when a direct injection into a reservoir has a length #223", {
  expect_warning(
    CreateGRiwrm(nodesInjToReservoir(injLength = 300)),
    regexp = msgLengthIgnored("Inj", "Dam")
  )
})

test_that("no warning when the length of a direct injection is 0 #223", {
  expect_warning(CreateGRiwrm(nodesInjToReservoir()), regexp = NA)
})

test_that("no warning when the downstream node is not a reservoir #223", {
  # Direct injection routed to a catchment: the length is used by RunModel_Lag
  expect_warning(
    CreateGRiwrm(
      nodesInjToReservoir(
        injLength = 150,
        toReservoir = FALSE,
        gaugedArea = 360
      )
    ),
    regexp = NA
  )
})

test_that("no warning for a modeled node upstream of a reservoir #223", {
  # The length of a modeled node is used: routing with the reservoir celerity
  nodes <- data.frame(
    id = c("Src", "Dam", "Gauged"),
    down = c("Dam", "Gauged", NA),
    length = c(30, 0, NA),
    area = c(100, NA_real_, 150),
    model = c("RunModel_GR4J", "RunModel_Reservoir", "RunModel_GR4J"),
    stringsAsFactors = FALSE
  )
  expect_warning(CreateGRiwrm(nodes), regexp = NA)
})

test_that("no warning for a Diversion into a reservoir #223", {
  nodes <- data.frame(
    id = c("Src", "Src", "Dam", "Gauged"),
    down = c("Gauged", "Dam", "Gauged", NA),
    length = c(5, 10, 0, NA),
    area = c(100, NA_real_, NA_real_, 150),
    model = c(
      "RunModel_GR4J",
      "Diversion",
      "RunModel_Reservoir",
      "RunModel_GR4J"
    ),
    stringsAsFactors = FALSE
  )
  expect_warning(CreateGRiwrm(nodes), regexp = NA)
})

test_that("the warning is a warning only: the network is still built #223", {
  g <- suppressWarnings(CreateGRiwrm(nodesInjToReservoir(injLength = 300)))
  expect_s3_class(g, "GRiwrm")
  # The declared length is kept in the description, it is only ignored at RunModel
  expect_equal(g$length[g$id == "Inj"], 300)
})

test_that("an undefined length into a reservoir is still an error #223", {
  # The length of a direct injection into a reservoir is ignored by the
  # simulation, but a node with a defined downstream node must still declare one
  expect_error(
    CreateGRiwrm(nodesInjToReservoir(injLength = NA_real_)),
    regexp = "must have a numeric `length`"
  )
})

#' Time series of the response to `pulse` in m3: the deviation of the volume
#' stored in the reservoir, or the contribution of the injection to the flow
#' simulated at the GR4J node (the response of the same network with a null
#' injection is subtracted, the GR4J model having a non-zero base flow). The
#' injection is declared at a hydraulic distance of `len` km (unit of the
#' `length` column); the reservoir has Vmax = 1e9 and Qrelease = 0, so that the
#' stored volume starts at Vmax/2 = 5e8 and keeps everything it receives.
responseToInjection <- function(which, len, pulse) {
  nTS <- length(pulse)
  datesR <- seq(
    as.POSIXct("2020-01-01", tz = "UTC"),
    by = "day",
    length.out = nTS
  )
  g <- suppressWarnings(CreateGRiwrm(
    nodesInjToReservoir(
      injLength = len,
      damDown = NA_character_,
      toReservoir = which == "reservoir",
      gaugedArea = 100
    )
  ))
  Precip <- PotEvap <- matrix(0, nTS, 1, dimnames = list(NULL, "Gauged"))
  inputs <- suppressWarnings(
    CreateInputsModel(
      g,
      DatesR = datesR,
      Precip = Precip,
      PotEvap = PotEvap,
      Qinf = data.frame(Inj = pulse),
      Qrelease = if (which == "reservoir") {
        data.frame(Dam = rep(0, nTS))
      } else {
        NULL
      }
    )
  )
  options <- suppressWarnings(
    CreateRunOptions(inputs, IndPeriod_Run = seq_len(nTS))
  )
  # the celerity of the routing at the GR4J node is the first of its parameters
  # (100 m/s here); a GR4J node fed by an unmodeled node is run with the
  # propagation of upstream basins and takes an additional parameter
  param <- if (which == "reservoir") {
    list(Gauged = c(100, 2, 500, 0.5), Dam = c(1e9, 1))
  } else {
    list(Gauged = c(100, 2, 500, 0.5, 1))
  }
  OM <- suppressWarnings(
    suppressMessages(
      RunModel(inputs, RunOptions = options, Param = param)
    )
  )
  if (which == "reservoir") {
    return(OM$Dam$Vsim - 5e8)
  }
  return(OM$Gauged$Qsim_m3)
}

test_that("the length of a direct injection into a reservoir is not used by the simulation #223", {
  nTS <- 30L
  pulse <- c(rep(0, 2), 1e6, rep(0, nTS - 3))
  null <- rep(0, nTS)
  # the warning of #223 is emitted for the non-zero length, it is not what is
  # under test here where the length is measured on the simulation itself
  vZero <- responseToInjection("reservoir", 0, pulse)
  vFar <- suppressWarnings(responseToInjection("reservoir", 300, pulse))
  # the whole injection is added to the storage at the injected time step
  expect_equal(vZero[3], 1e6)
  # and the declared distance has no effect at all: the very same volume series
  expect_equal(vFar, vZero)
  # at a node with a model, the same pulse of the same network is routed: the
  # declared distance splits it between the time steps. The propagation time is
  # derived from the declared distance (`length` is in km, see ?CreateGRiwrm),
  # the celerity of the routing (100 m/s, the first parameter of the GR4J node)
  # and the time step of the simulation (one day, 86400 s)
  propStep <- 300 * 1e3 / 100 / 86400
  qZero <- responseToInjection("model", 0, pulse) -
    responseToInjection("model", 0, null)
  qFar <- responseToInjection("model", 300, pulse) -
    responseToInjection("model", 300, null)
  expect_equal(qZero[3], 1e6)
  expect_equal(qFar[3], 1e6 * (1 - propStep))
  expect_equal(qFar[4], 1e6 * propStep)
})

test_that("an invalid network gives an error before the length warning #223", {
  # a direct injection into a reservoir with a length (the warning condition) in
  # a network that is not consistent: the node error must be reported first
  nodes <- nodesInjToReservoir(injLength = 300)
  nodes$length[nodes$id == "Gauged"] <- 5
  expect_warning(
    expect_error(
      CreateGRiwrm(nodes),
      regexp = "A downstream end node defined by `down=NA` must have `length=NA`"
    ),
    regexp = NA
  )
})
