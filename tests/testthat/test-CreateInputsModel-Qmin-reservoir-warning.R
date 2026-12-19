# Warning about the unused `Qmin` of a reservoir node (#223)
# Since #217 the volume abstracted by a diversion located on a reservoir node is
# limited by the stored volume: `Qmin` is not part of the rule anymore. The rule
# of a routed Diversion node (calc_Qdiv) is unchanged, so `Qmin` keeps its
# meaning for the Diversion of a node that is not a reservoir.
# The networks used here are built by the shared helper `nodesInjToReservoir`
# (tests/testthat/helper_RunModel_Reservoir.R).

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

#' InputsModel arguments for a network built by [nodesInjToReservoir]: a constant
#' injection at `Inj`, a constant abstraction at each reservoir and at the
#' `Gauged` node when it carries a Diversion, and a constant release at each
#' reservoir
#' @param nodes [GRiwrm] network description
#' @param qmin [numeric] `Qmin` values, named by the id of the reservoir column
#'        (a single unnamed value is applied to the first reservoir), `NULL` for
#'        no `Qmin` argument at all
#' @param qminRiver [numeric] `Qmin` value for the `Gauged` column
#' @param damDemand [numeric] abstraction requested at each reservoir (m3 per
#'        time step), `NULL` for no `Qinf` column for the reservoirs
getIMQmin <- function(nodes, qmin = 5e5, qminRiver = NULL, damDemand = 4e5) {
  damIds <- nodes$id[nodes$model %in% "RunModel_Reservoir"]
  # a data.frame with one column per named value, each column being the constant
  # time series of that value (`NULL` when there is no such argument)
  getTimeSeries <- function(values) {
    if (is.null(values)) {
      return(NULL)
    }
    as.data.frame(lapply(values, function(v) rep(v, NTS_QMIN)))
  }
  if (!is.null(qmin) && is.null(names(qmin))) {
    names(qmin) <- damIds[seq_along(qmin)]
  }
  if (!is.null(qminRiver)) {
    qmin[["Gauged"]] <- qminRiver
  }
  Qinf <- c(
    list(Inj = 1e6),
    if (!is.null(damDemand)) {
      stats::setNames(rep(-damDemand, length(damIds)), damIds)
    },
    if (!is.null(qminRiver)) list(Gauged = -2e5)
  )
  Precip <- PotEvap <- matrix(0, NTS_QMIN, 1, dimnames = list(NULL, "Gauged"))
  return(CreateInputsModel(
    CreateGRiwrm(nodes),
    DatesR = DATES_QMIN,
    Precip = Precip,
    PotEvap = PotEvap,
    Qinf = getTimeSeries(Qinf),
    Qmin = getTimeSeries(qmin),
    Qrelease = getTimeSeries(stats::setNames(rep(1e5, length(damIds)), damIds))
  ))
}

test_that("warning when a Qmin is given for a reservoir node #223", {
  expect_warning(
    getIMQmin(nodesInjToReservoir(damDiversion = TRUE), qmin = 5e5),
    regexp = msgQminIgnored("Dam")
  )
})

test_that("no warning when the Qmin of a reservoir node is zero #223", {
  expect_warning(
    getIMQmin(nodesInjToReservoir(damDiversion = TRUE), qmin = 0),
    regexp = NA
  )
})

test_that("no warning when the Qmin column of a reservoir is absent #223", {
  # the pre-existing warning about the missing columns of `Qmin` is emitted,
  # but not the one about an unused `Qmin`
  w <- capture_warnings(
    getIMQmin(nodesInjToReservoir(damDiversion = TRUE), qmin = NULL)
  )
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
    getIMQmin(
      nodesInjToReservoir(damDiversion = TRUE, riverDiversion = TRUE),
      qmin = 0,
      qminRiver = 3e5
    ),
    regexp = NA
  )
})

test_that("warning when a Qmin is given without any Diversion row #223", {
  # the network has no Diversion row at all: the Qmin column of the reservoir is
  # still provided and still ignored
  expect_warning(
    getIMQmin(
      nodesInjToReservoir(),
      qmin = 5e5,
      damDemand = NULL
    ),
    regexp = msgQminIgnored("Dam")
  )
})

test_that("one warning per reservoir node with an unused Qmin #223", {
  w <- capture_warnings(getIMQmin(
    nodesInjToReservoir(damIds = c("Dam1", "Dam2"), damDiversion = TRUE),
    qmin = c(Dam1 = 5e5, Dam2 = 2e5),
    damDemand = 1e5
  ))
  expect_length(grep(msgQminIgnored("Dam1"), w), 1)
  expect_length(grep(msgQminIgnored("Dam2"), w), 1)
})

test_that("the warning is a warning only: the inputs are unchanged #223", {
  IM <- suppressWarnings(getIMQmin(nodesInjToReservoir(damDiversion = TRUE)))
  expect_s3_class(IM, "GRiwrmInputsModel")
  # the provided Qmin column is kept in the node InputsModel, it is only ignored
  # by the model of the reservoir
  expect_equal(IM$Dam$Qmin, rep(5e5, NTS_QMIN))
})
