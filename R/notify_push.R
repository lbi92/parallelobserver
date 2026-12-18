# =============================================================================
# notify_push.R - notifications as push messages to a phone (ntfy)
# =============================================================================
# Created: 2026-12-17
# Author:  Lukas Bierhoff
#
# A notification function for runs on a server or while away from the
# computer: each event is sent to an ntfy topic (https://ntfy.sh, or your
# own ntfy server); the ntfy app on a phone shows it as a push message. It
# is sent with the curl program (part of Windows 10+, Mac and Linux), so no
# extra R package is needed.
#
# What is inside:
#   notify_push()     the notification function (exported)
#   ntfy_payload()    the message as JSON (title, text, priority, tags)
#   ntfy_config()     curl's settings for sending it (a curl config file)
# =============================================================================

#' Notification as a push message to your phone (ntfy)
#'
#' For long runs on a server, or when you are away from the computer: every
#' event (an error, a stopped run, a stalled chain, the end of the run) is
#' sent as a push message through [ntfy](https://ntfy.sh). Install the ntfy
#' app on your phone and subscribe to a topic name of your choice; then
#' pass the same name here:
#'
#' ```r
#' cl <- monitored_cluster(3, notify = notify_push("my-runs-x7f3k9q2"))
#' ```
#'
#' Anyone who knows the topic name can read the messages on the public
#' server ntfy.sh, and the messages contain the run name and error texts.
#' So choose a name that is hard to guess, or use your own ntfy server
#' (`server`, with an access `token` if it needs one). The token is saved
#' with the run (`notify.rds` in the log folder, readable only by you on
#' Mac and Linux), so do not share the log folder. Use an `https://`
#' server with a token: over `http://` the token is sent unencrypted.
#'
#' The message is sent by the monitor's own R process with the `curl`
#' program (part of Windows 10 and later, Mac and Linux). If sending fails
#' (e.g. no internet), the monitor shows a line saying so and goes on.
#'
#' @param topic The ntfy topic: letters, digits, `-` and `_` (at most 64).
#' @param server The ntfy server (default the public `"https://ntfy.sh"`).
#' @param token Optional access token for a server that needs one.
#' @return A function(event) to pass as `notify`.
#' @examples
#' \dontrun{
#' # only errors, stalled chains and the end of the run:
#' samples <- nimbleMCMC_parallel(code, constants, data, inits, nchains = 4,
#'                                notify = notify_push("my-runs-x7f3k9q2"),
#'                                notify_on = c("error", "stalled", "done"))
#' }
#' @export
notify_push <- function(topic, server = "https://ntfy.sh", token = NULL) {
  if (!is.character(topic) || length(topic) != 1 || !grepl("^[A-Za-z0-9_-]{1,64}$", topic)) {
    stop("topic must be one name of letters, digits, - and _ (at most 64)", call. = FALSE)
  }
  if (!is.character(server) || length(server) != 1 || !grepl("^https?://[^[:space:]\"]+$", server)) {
    stop("server must be a web address starting with https:// (or http://)", call. = FALSE)
  }
  if (!is.null(token) && (!is.character(token) || length(token) != 1 ||
                          !grepl("^[[:graph:]]+$", token) || grepl("\"", token, fixed = TRUE))) {
    stop("token must be one text without spaces or quotes", call. = FALSE)
  }
  # curl: the curl program (the monitor runs on this computer too)
  curl <- unname(Sys.which("curl"))
  if (!nzchar(curl)) {
    stop("notify_push() needs the curl program, which was not found on this computer", call. = FALSE)
  }

  # f: the notification function; event: list(type, message, run_name,
  # time, log_dir) from the monitor. json, cfg: temporary files with the
  # message and with curl's settings (so neither the text nor the token
  # goes on the command line); reply: the server's answer (curl must write
  # it somewhere: without a file it failed with exit code 23 although the
  # message was sent); status: curl's exit code (0 = sent)
  f <- function(event) {
    json <- tempfile("parallelobserver_push_", fileext = ".json")
    cfg <- tempfile("parallelobserver_push_", fileext = ".txt")
    reply <- tempfile("parallelobserver_push_", fileext = ".txt")
    on.exit(unlink(c(json, cfg, reply)), add = TRUE)
    writeBin(charToRaw(enc2utf8(ntfy_payload(event, topic))), json)
    writeLines(ntfy_config(server, token, json, reply), cfg, useBytes = TRUE)
    status <- system2(curl, c("--silent", "--show-error", "--fail", "--max-time", "20",
                              "--config", shQuote(cfg)), stdout = FALSE, stderr = FALSE)
    if (!identical(as.integer(status), 0L)) {
      stop("push message not sent (curl exit code ", status, ")", call. = FALSE)
    }
    invisible(TRUE)
  }
  # self-contained: saved with the run and used in the monitor's process,
  # also when this package is not installed there (its environment holds
  # the settings and copies of the two helpers; parent: the global one)
  environment(f) <- list2env(list(topic = topic, server = sub("/+$", "", server), token = token,
                                  curl = curl, ntfy_payload = portable_fun(ntfy_payload),
                                  ntfy_config = portable_fun(ntfy_config)),
                             parent = globalenv())
  f
}

# The push message as ntfy's JSON: topic, title ("parallelobserver: <run
# name>"), text (the event's message, then when and on which computer),
# priority (high for an error or a stopped run) and a tag (shown as an
# emoji). event: from the monitor; topic: the ntfy topic. Returns one
# string. Uses only base R (it runs in the monitor's process).
ntfy_payload <- function(event, topic) {
  # js(): text as a JSON string (backslash, quote and line breaks escaped,
  # other control characters dropped); type: the event's type
  js <- function(x) {
    x <- gsub("\\", "\\\\", enc2utf8(as.character(x)), fixed = TRUE)
    x <- gsub("\"", "\\\"", x, fixed = TRUE)
    x <- gsub("\r?\n", "\\\\n", x)
    x <- gsub("[[:cntrl:]]", " ", x)
    paste0("\"", x, "\"")
  }
  type <- as.character(event$type)
  priority <- if (type %in% c("error", "stopped")) 4L else 3L
  tag <- switch(type, error = "rotating_light", stopped = "stop_sign",
                stalled = "hourglass", done = "white_check_mark", "bell")
  text <- paste0(event$message, "\n", format(event$time, "%d %b %H:%M"), " on ",
                 Sys.info()[["nodename"]])
  paste0("{", "\"topic\":", js(topic), ",\"title\":", js(paste("parallelobserver:", event$run_name)),
         ",\"message\":", js(text), ",\"priority\":", priority, ",\"tags\":[", js(tag), "]}")
}

# curl's settings for sending the message (lines of a curl config file):
# POST the JSON file to the server, with the access token if there is one,
# and save the server's answer to a file.
# server: the ntfy server; token: NULL or the token; json: the JSON file;
# reply: the file for the answer. Returns a character vector. Uses only
# base R (see ntfy_payload()).
ntfy_config <- function(server, token, json, reply) {
  # q(): a value in a curl config file ("..." with \ and " escaped)
  q <- function(x) paste0("\"", gsub("\"", "\\\"", gsub("\\", "\\\\", x, fixed = TRUE), fixed = TRUE), "\"")
  c(paste("url =", q(server)),
    paste("header =", q("Content-Type: application/json")),
    if (!is.null(token)) paste("header =", q(paste("Authorization: Bearer", token))),
    paste("output =", q(normalizePath(reply, winslash = "/", mustWork = FALSE))),
    paste("data-binary =", q(paste0("@", normalizePath(json, winslash = "/")))))
}
