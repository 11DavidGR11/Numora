## ---------------------------------------------------------------------------
## local_requests.R -- the application answers this computer only (E-1 of the
## 18-10-2026 audit). (UTF-8)
##
## Numora listens on 127.0.0.1, but that is not enough: the browser lets any
## page open in it open a WebSocket to 127.0.0.1 and the port, and Shiny does
## not check where it comes from. A web page that found the port could drive
## the session and read what is loaded in it (with its own Origin), or do it
## with a name of its own pointed at 127.0.0.1 (with its own Host: DNS
## rebinding). So the page (ui) and the WebSocket (server) are only served when
## Host and Origin, if sent, are 127.0.0.1, localhost or [::1], on any port.
## BioTracker does the same in red_local.R, with Spanish names: when changing
## one, change the other; BioTracker's test_deps checks they match (FA-10).
## ---------------------------------------------------------------------------

#' Does the request come from this computer? req is Shiny's request (the Rook
#' environment of ui(req) or session$request). With neither Host nor Origin
#' (the tests, or a program on this computer that is not a browser), yes: a
#' browser always sends Host and, when it opens a WebSocket, Origin too.
is_local_request <- function(req) {
  if (is.null(req)) return(TRUE)
  header <- function(k) {
    v <- tryCatch(req[[k]], error = function(e) NULL)
    if (is.null(v) || !length(v) || is.na(v[1])) "" else as.character(v[1])
  }
  local <- function(x) grepl("^(127\\.0\\.0\\.1|localhost|\\[::1\\])(:[0-9]+)?$", x, ignore.case = TRUE)
  host <- header("HTTP_HOST")
  origin <- header("HTTP_ORIGIN")
  # An Origin of "null" (a file opened in the browser, a sandboxed iframe) is
  # not from here.
  (!nzchar(host) || local(host)) &&
    (!nzchar(origin) || (grepl("^https?://", origin, ignore.case = TRUE) &&
                           local(sub("^https?://", "", origin, ignore.case = TRUE))))
}

#' The port Numora listens on (FA-6 of the evaluation of 13-11-2026): always
#' the same, NUMORA_PORT_BASE, as BioTracker (app_puerto(), red_local.R).
#' What the browser keeps of a page, the language and the dark mode, goes by
#' address and port, and with a random port at every start it was lost. If it
#' is taken (another Numora, another program), the next free one up to
#' NUMORA_PORT_BASE + 9: never 7820 to 7839, BioTracker's and its phone's.
#' With none free, NULL: a random one, as before. NUMORA_PORT, when set (> 0),
#' wins.
NUMORA_PORT_BASE <- 7850L
numora_port <- function(env = Sys.getenv("NUMORA_PORT", ""), free = port_free) {
  p <- suppressWarnings(as.integer(env))
  if (length(p) == 1 && !is.na(p) && p > 0) return(p)
  for (q in NUMORA_PORT_BASE + 0:9) if (isTRUE(free(q))) return(q)
  NULL
}

#' Can Numora listen on `p` on this computer? Tried by opening and closing a
#' server of httpuv, as Shiny will.
port_free <- function(p, host = "127.0.0.1") {
  s <- tryCatch(httpuv::startServer(host, p, list(call = function(req) list(status = 204L, headers = list(), body = ""))),
                error = function(e) NULL)
  if (is.null(s)) return(FALSE)
  httpuv::stopServer(s)
  TRUE
}

#' What ui(req) answers to a request from elsewhere: 403, with nothing of the
#' application. In both languages: the page has not chosen one yet.
foreign_response <- function() {
  shiny::httpResponse(403L, "text/plain; charset=UTF-8",
                      paste(tr("local_only", "es"), tr("local_only", "en"), sep = "\n\n"))
}

#' Closes the session (the WebSocket) if it does not come from this computer,
#' before the server gives anything; TRUE if it closed it. Under
#' shiny::testServer the request is not a real one (empty, with a warning):
#' it counts as local.
close_if_foreign <- function(session) {
  req <- tryCatch(suppressWarnings(session$request), error = function(e) NULL)
  if (is_local_request(req)) return(FALSE)
  message(sprintf("Numora: connection refused (Host '%s', Origin '%s').",
                  as.character(req[["HTTP_HOST"]] %||% ""), as.character(req[["HTTP_ORIGIN"]] %||% "")))
  try(session$close(), silent = TRUE)
  TRUE
}
