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
