## This computer only (E-1 of the 18-10-2026 audit; R/local_requests.R): the
## page asked for with a Host or an Origin from elsewhere is a 403, and its
## WebSocket is closed before the server gives it anything.

#' The definitions of R/app.R (`x <- ...`: the theme, ui_page, ui and
#' server), without starting the application.
app_defs <- function() {
  exprs <- parse(file.path(numora_root(), "R", "app.R"), encoding = "UTF-8")
  env <- new.env(parent = globalenv())
  for (e in exprs) if (is.call(e) && identical(e[[1]], as.name("<-"))) eval(e, env)
  env
}

#' The headers the browser sends, as Shiny passes them (the Rook environment).
rq <- function(host = NULL, origin = NULL) {
  e <- new.env()
  if (!is.null(host)) e$HTTP_HOST <- host
  if (!is.null(origin)) e$HTTP_ORIGIN <- origin
  e
}

FROM_HERE <- list(rq("127.0.0.1:4321", "http://127.0.0.1:4321"), rq("localhost:80", "http://LOCALHOST:80"),
                  rq("[::1]:5000", "http://[::1]:5000"), rq("127.0.0.1"), rq(), NULL)
FROM_ELSEWHERE <- list(rq("evil.example:4321"), rq("127.0.0.1:4321", "https://evil.example"),
                       rq("127.0.0.1:4321", "null"), rq("localhost.evil.example:4321"),
                       rq("127.0.0.1:4321", "http://127.0.0.1.evil.example"), rq("192.168.1.20:4321"),
                       rq(origin = "http://evil.example"))

test_that("only 127.0.0.1, localhost and [::1] count as this computer", {
  for (r in FROM_HERE) expect_true(is_local_request(r))
  for (r in FROM_ELSEWHERE) expect_false(is_local_request(r))
})

test_that("the page asked for from elsewhere is a 403 with nothing of the application", {
  app <- app_defs()
  r <- app$ui(rq("evil.example:4321"))
  expect_true(inherits(r, "httpResponse"))
  expect_identical(r$status, 403L)
  expect_match(r$content, "solo se abre en este ordenador", fixed = TRUE)
  expect_match(r$content, "only opens on this computer", fixed = TRUE)
  expect_no_match(r$content, "navset|stepper")
  # from here, the page as always
  expect_identical(app$ui(rq("127.0.0.1:4321", "http://127.0.0.1:4321")), app$ui_page)
  expect_identical(app$ui(NULL), app$ui_page)
})

test_that("a WebSocket opened from another web page is closed before the server gives it anything", {
  server <- app_defs()$server
  fake_session <- function(req) {
    s <- new.env(); s$request <- req; s$closed <- FALSE
    s$close <- function() s$closed <- TRUE
    s
  }
  for (r in FROM_ELSEWHERE) {
    s <- fake_session(r)
    # without the check, the server would go on with this fake session and fail
    expect_null(suppressMessages(server(NULL, NULL, s)))
    expect_true(s$closed)
  }
  s <- fake_session(rq("127.0.0.1:4321", "http://127.0.0.1:4321"))
  expect_false(close_if_foreign(s))
  expect_false(s$closed)
})

## FA-6 of the evaluation of 13-11-2026: always the same port, so that the
## browser keeps the language and the dark mode.
test_that("Numora starts on a port of its own, the next free one if taken", {
  expect_identical(numora_port("", free = function(p) TRUE), NUMORA_PORT_BASE)
  expect_identical(numora_port("", free = function(p) p > NUMORA_PORT_BASE + 1L), NUMORA_PORT_BASE + 2L)
  expect_null(numora_port("", free = function(p) FALSE))
  expect_identical(numora_port("8123", free = function(p) FALSE), 8123L)
  expect_identical(numora_port("x", free = function(p) TRUE), NUMORA_PORT_BASE)
  # never BioTracker's (7820) nor its phone's (up to 7839)
  expect_false(any((NUMORA_PORT_BASE + 0:9) %in% 7820:7839))
  # and the page remembers what it has to
  h <- paste(as.character(i18n_head()), collapse = "")
  expect_match(h, "localStorage.setItem(KL, lang)", fixed = TRUE)
  expect_match(h, "'numora-theme'", fixed = TRUE)
  expect_match(paste(readLines(file.path(numora_root(), "R", "run.R"), encoding = "UTF-8"), collapse = "
"),
               "port = numora_port()", fixed = TRUE)
})
