# Warning about the unused `Qmin` of a reservoir node (#223)
# Since #217 the volume abstracted by a diversion located on a reservoir node is
# limited by the stored volume: `Qmin` is not part of the rule anymore. The rule
# of a routed Diversion node (calc_Qdiv) is unchanged, so `Qmin` keeps its
# meaning for the Diversion of a node that is not a reservoir.

# Expected message, anchored so that the test checks the whole message text
msgQminIgnored <- function(id) {
  paste0(
    "^Qmin is not used by node ",
    id,
    ": it is a reservoir node, so the abstractable volume is limited by the ",
    "stored volume \\(no minimum flow\\)\\.$"
  )
}

# Short daily time series for the deterministic networks built here
NTS_QMIN <- 4L
DATES_QMIN <-
  seq(
    from = as.POSIXct("2000-01-01", tz = "UTC"),
    by = "day",
    length.out = NTS_QMIN
  )

#' Network with a reservoir `Dam` fed by a direct injection and drained to a
#' gauged catchment `Gauged`
#' @param damDiversion [logical] add an abstraction Diversion row on the `Dam`
#' @param riverDiversion [logical] add a Diversion row on the `Gauged` node
nodesQmin <- function(damDiversion = TRUE, riverDiversion = FALSE) {
  nodes <- data.frame(
    id = c("Inj", "Dam", "Gauged"),
    down = c("Dam", "Gauged", NA),
    length = c(0, 0, NA),
    area = c(NA_real_, NA_real_, 150),
    model = c(NA, "RunModel_Reservoir", "RunModel_GR4J"),
    stringsAsFactors = FALSE
  )
  if (damDiversion) {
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
  }
  if (riverDiversion) {
    nodes <- rbind(
      nodes,
      data.frame(
        id = "Gauged",
        down = NA_character_,
        length = NA_real_,
        area = NA_real_,
        model = "Diversion",
        stringsAsFactors = FALSE
      )
    )
  }
  return(nodes)
}

#' InputsModel arguments for the networks of `nodesQmin`
#' @param qmin [numeric] `Qmin` value for the `Dam` column (m3 per time step),
#'        `NULL` for no `Qmin` argument at all
#' @param qminRiver [numeric] `Qmin` value for the `Gauged` column
getIMQmin <- function(nodes, qmin = 5e5, qminRiver = NULL) {
  Qinf <-
    data.frame(
      Inj = rep(1e6, NTS_QMIN),
      Dam = rep(-4e5, NTS_QMIN)
    )
  if (!is.null(qminRiver)) {
    Qinf[["Gauged"]] <- rep(-2e5, NTS_QMIN)
  }
  Qrelease <- data.frame(Dam = rep(1e5, NTS_QMIN))
  Qmin <- NULL
  if (!is.null(qmin)) {
    Qmin <- data.frame(Dam = rep(qmin, NTS_QMIN))
  }
  if (!is.null(qminRiver)) {
    if (is.null(Qmin)) {
      Qmin <- data.frame(Gauged = rep(qminRiver, NTS_QMIN))
    } else {
      Qmin[["Gauged"]] <- rep(qminRiver, NTS_QMIN)
    }
  }
  Precip <-
    PotEvap <- matrix(0, NTS_QMIN, 1, dimnames = list(NULL, "Gauged"))
  return(CreateInputsModel(
    CreateGRiwrm(nodes),
    DatesR = DATES_QMIN,
    Precip = Precip,
    PotEvap = PotEvap,
    Qinf = Qinf,
    Qmin = Qmin,
    Qrelease = Qrelease
  ))
}

test_that("warning when a Qmin is given for a reservoir node #223", {
  expect_warning(
    getIMQmin(nodesQmin(), qmin = 5e5),
    regexp = msgQminIgnored("Dam")
  )
})

test_that("no warning when the Qmin of a reservoir node is zero #223", {
  expect_warning(
    getIMQmin(nodesQmin(), qmin = 0),
    regexp = NA
  )
})

test_that("no warning when the Qmin column of a reservoir is absent #223", {
  # the pre-existing warning about the missing columns of `Qmin` is emitted,
  # but not the one about an unused `Qmin`
  w <- capture_warnings(getIMQmin(nodesQmin(), qmin = NULL))
  expect_match(
    w,
    "Zero values are applied by default",
    fixed = TRUE,
    all = FALSE
  )
  expect_false(any(grepl(msgQminIgnored("Dam"), w)))
})

test_that("no warning for the Qmin of a Diversion on a river node #223", {
  # the Qmin of the reservoir node is zero, the one of the river Diversion is
  # non-zero: the rule of calc_Qdiv still uses it, so nothing is ignored
  expect_warning(
    getIMQmin(nodesQmin(riverDiversion = TRUE), qmin = 0, qminRiver = 3e5),
    regexp = NA
  )
})

test_that("only the Qmin of the reservoir node is reported when both have one #223", {
  w <- capture_warnings(
    getIMQmin(
      nodesQmin(riverDiversion = TRUE),
      qmin = 5e5,
      qminRiver = 3e5
    )
  )
  expect_length(grep(msgQminIgnored("Dam"), w), 1)
  expect_length(grep(msgQminIgnored("Gauged"), w), 0)
})

test_that("warning when a Qmin is given without any Diversion row #223", {
  # the network has no Diversion row at all: the Qmin column of the reservoir is
  # still provided and still ignored
  nodes <- data.frame(
    id = c("Inj", "Dam", "Gauged"),
    down = c("Dam", "Gauged", NA),
    length = c(0, 0, NA),
    area = c(NA_real_, NA_real_, 150),
    model = c(NA, "RunModel_Reservoir", "RunModel_GR4J"),
    stringsAsFactors = FALSE
  )
  Precip <-
    PotEvap <- matrix(0, NTS_QMIN, 1, dimnames = list(NULL, "Gauged"))
  expect_warning(
    CreateInputsModel(
      CreateGRiwrm(nodes),
      DatesR = DATES_QMIN,
      Precip = Precip,
      PotEvap = PotEvap,
      Qinf = data.frame(Inj = rep(1e6, NTS_QMIN)),
      Qmin = data.frame(Dam = rep(5e5, NTS_QMIN)),
      Qrelease = data.frame(Dam = rep(1e5, NTS_QMIN))
    ),
    regexp = msgQminIgnored("Dam")
  )
})

test_that("one warning per reservoir node with an unused Qmin #223", {
  nodes <- data.frame(
    id = c("Inj", "Dam1", "Dam2", "Gauged"),
    down = c("Dam1", "Dam2", "Gauged", NA),
    length = c(0, 0, 0, NA),
    area = c(NA_real_, NA_real_, NA_real_, 150),
    model = c(
      NA,
      "RunModel_Reservoir",
      "RunModel_Reservoir",
      "RunModel_GR4J"
    ),
    stringsAsFactors = FALSE
  )
  nodes <- rbind(
    nodes,
    data.frame(
      id = c("Dam1", "Dam2"),
      down = c(NA_character_, NA_character_),
      length = c(NA_real_, NA_real_),
      area = c(NA_real_, NA_real_),
      model = c("Diversion", "Diversion"),
      stringsAsFactors = FALSE
    )
  )
  griwrm <- CreateGRiwrm(nodes)
  DatesR <- DATES_QMIN
  Precip <-
    PotEvap <- matrix(0, NTS_QMIN, 1, dimnames = list(NULL, "Gauged"))
  Qinf <-
    data.frame(
      Inj = rep(1e6, NTS_QMIN),
      Dam1 = rep(-1e5, NTS_QMIN),
      Dam2 = rep(-1e5, NTS_QMIN)
    )
  Qrelease <-
    data.frame(Dam1 = rep(1e5, NTS_QMIN), Dam2 = rep(1e5, NTS_QMIN))
  Qmin <-
    data.frame(Dam1 = rep(5e5, NTS_QMIN), Dam2 = rep(2e5, NTS_QMIN))
  w <- capture_warnings(
    CreateInputsModel(
      griwrm,
      DatesR = DatesR,
      Precip = Precip,
      PotEvap = PotEvap,
      Qinf = Qinf,
      Qmin = Qmin,
      Qrelease = Qrelease
    )
  )
  expect_length(grep(msgQminIgnored("Dam1"), w), 1)
  expect_length(grep(msgQminIgnored("Dam2"), w), 1)
})

test_that("the warning is a warning only: the inputs are unchanged #223", {
  IM <- suppressWarnings(getIMQmin(nodesQmin(), qmin = 5e5))
  expect_s3_class(IM, "GRiwrmInputsModel")
  # the provided Qmin column is kept in the node InputsModel, it is only ignored
  # by the model of the reservoir
  expect_equal(IM$Dam$Qmin, rep(5e5, NTS_QMIN))
})
