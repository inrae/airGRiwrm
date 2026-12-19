# Warning about the ignored `length` of a direct injection node whose downstream
# node is a reservoir (#223)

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

# Direct injection (model = NA) into a reservoir, hydraulic distance `len`
nodesInjectionToReservoir <- function(len) {
  data.frame(
    id = c("DI", "Dam", "Gauged"),
    down = c("Dam", "Gauged", NA),
    length = c(len, 0, NA),
    area = c(NA_real_, NA_real_, 150),
    model = c(NA, "RunModel_Reservoir", "RunModel_GR4J"),
    stringsAsFactors = FALSE
  )
}

test_that("warning when a direct injection into a reservoir has a length #223", {
  expect_warning(
    CreateGRiwrm(nodesInjectionToReservoir(300)),
    regexp = msgLengthIgnored("DI", "Dam")
  )
})

test_that("warning is also emitted for a withdrawal into a reservoir #223", {
  nodes <- nodesInjectionToReservoir(12.5)
  expect_warning(
    CreateGRiwrm(nodes),
    regexp = msgLengthIgnored("DI", "Dam")
  )
})

test_that("no warning when the length of a direct injection is 0 #223", {
  expect_warning(
    CreateGRiwrm(nodesInjectionToReservoir(0)),
    regexp = NA
  )
})

test_that("no warning when the downstream node is not a reservoir #223", {
  # Direct injection routed to a catchment: the length is used by RunModel_Lag
  nodes <- data.frame(
    id = c("Reservoir", "GaugingDown"),
    down = c("GaugingDown", NA),
    length = c(150, NA),
    area = c(NA_real_, 360),
    model = c(NA, "RunModel_GR4J"),
    stringsAsFactors = FALSE
  )
  expect_warning(CreateGRiwrm(nodes), regexp = NA)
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
  g <- suppressWarnings(CreateGRiwrm(nodesInjectionToReservoir(300)))
  expect_s3_class(g, "GRiwrm")
  # The declared length is kept in the description, it is only ignored at RunModel
  expect_equal(g$length[g$id == "DI"], 300)
})

#' Networks used for measuring the effect of the declared `length` of a direct
#' injection node: the same pulse of 1e6 m3 injected at the third time step, with
#' a declared hydraulic distance of `len` km (unit of the `length` column).
#' The injection feeds either a reservoir (`model = "RunModel_Reservoir"`,
#' Vmax = 1e9 and Qrelease = 0, so that the stored volume starts at Vmax/2 = 5e8
#' and keeps everything it receives) or a GR4J node. The celerity of the routing
#' at the GR4J node is the first parameter (100 m/s here), which gives a
#' propagation time of 300 km / 100 m/s = 0.0347 time step at `length` = 300.
networkInjectionTo <- function(which, len) {
  if (which == "reservoir") {
    nodes <- data.frame(
      id = c("DI", "Dam", "OUT"),
      down = c("Dam", NA, NA),
      length = c(len, NA, NA),
      area = c(NA_real_, NA_real_, 100),
      model = c(NA, "RunModel_Reservoir", "RunModel_GR4J"),
      stringsAsFactors = FALSE
    )
  } else {
    nodes <- data.frame(
      id = c("DI", "OUT"),
      down = c("OUT", NA),
      length = c(len, NA),
      area = c(NA_real_, 100),
      model = c(NA, "RunModel_GR4J"),
      stringsAsFactors = FALSE
    )
  }
  return(nodes)
}

# Time series of the response to `pulse` in m3: the deviation of the volume
# stored in the reservoir, or the contribution of the injection to the flow
# simulated at the GR4J node (the response of the same network with a null
# injection is subtracted, the GR4J model having a non-zero base flow)
responseToInjection <- function(which, len, pulse) {
  nTS <- length(pulse)
  datesR <- seq(
    as.POSIXct("2020-01-01", tz = "UTC"),
    by = "day",
    length.out = nTS
  )
  g <- suppressWarnings(CreateGRiwrm(networkInjectionTo(which, len)))
  Precip <- PotEvap <- matrix(0, nTS, 1, dimnames = list(NULL, "OUT"))
  Qrelease <- NULL
  if (which == "reservoir") {
    Qrelease <- data.frame(Dam = rep(0, nTS))
  }
  inputs <- suppressWarnings(
    CreateInputsModel(
      g,
      DatesR = datesR,
      Precip = Precip,
      PotEvap = PotEvap,
      Qinf = data.frame(DI = pulse),
      Qrelease = Qrelease
    )
  )
  options <- suppressWarnings(
    CreateRunOptions(inputs, IndPeriod_Run = seq_len(nTS))
  )
  param <- list(OUT = c(100, 2, 500, 0.5, 1))
  if (which == "reservoir") {
    # the GR4J node has no upstream node here: four parameters
    param$OUT <- c(100, 2, 500, 0.5)
    param$Dam <- c(1e9, 1)
  }
  OM <- suppressWarnings(
    suppressMessages(
      RunModel(inputs, RunOptions = options, Param = param)
    )
  )
  if (which == "reservoir") {
    return(OM$Dam$Vsim - 5e8)
  }
  return(OM$OUT$Qsim_m3)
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
  # declared distance splits it between the time steps (measured values,
  # propagation time 300 km / 100 m/s / 1 day = 0.0347 time step)
  qZero <- responseToInjection("model", 0, pulse) -
    responseToInjection("model", 0, null)
  qFar <- responseToInjection("model", 300, pulse) -
    responseToInjection("model", 300, null)
  expect_equal(qZero[3], 1e6)
  expect_equal(qFar[3], 965277.777778)
  expect_equal(qFar[4], 34722.222222)
})

test_that("an invalid network gives an error before the length warning #223", {
  # a direct injection into a reservoir with a length (the warning condition) in
  # a network that is not consistent: the node error must be reported first
  nodes <- nodesInjectionToReservoir(300)
  nodes$length[nodes$id == "Gauged"] <- 5
  expect_warning(
    expect_error(
      CreateGRiwrm(nodes),
      regexp = "A downstream end node defined by `down=NA` must have `length=NA`"
    ),
    regexp = NA
  )
})
