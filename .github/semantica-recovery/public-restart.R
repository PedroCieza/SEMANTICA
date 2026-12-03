args <- commandArgs(TRUE)
stopifnot(length(args) == 2L, args[1L] %in% c("interrupt", "restart", "reimport", "grade"))
mode <- args[1L]
out <- normalizePath(args[2L], mustWork = TRUE)
rc <- "semantica_runs/content-first-v1-continuation/task-04"
lib <- normalizePath(file.path(rc, "isolated-library"), winslash = "/", mustWork = TRUE)
.libPaths(c(lib, .libPaths()))
library(SEMANTICA)
sha <- function(path) digest::digest(file = path, algo = "sha256")
rc_sha <- "6c6dda26dfe0b61f38722e28b86e1b0b959e297d38442006bfc98042328b1762"
stopifnot(identical(sha(file.path(rc, "SEMANTICA_0.2.1.tar.gz")), rc_sha),
  identical(normalizePath(dirname(find.package("SEMANTICA")), winslash = "/"), lib))
path <- function(name) file.path(out, name)
commit <- function(value, name) {
  stopifnot(!file.exists(path(name)))
  saveRDS(value, path(name))
}
inputs <- list(factors = list(
  Planning = list(description = "Plan ahead.", facets = list(Schedule = list(description = "Schedule tasks."))),
  Checking = list(description = "Verify plans.", facets = list(Review = list(description = "Review the calendar.")))),
  slots = data.frame(slot_id = c("schedule", "review"), factor = c("Planning", "Checking"),
    Facet = c("Schedule", "Review"), indicator_id = c("schedule", "review"), context_id = "fixture",
    instruction = c("Cover planning in advance.", "Cover checking a calendar."), scoring_key = 1L,
    n_generate = 1L, min_supported = 1L),
  population = "Planted engineering fixture", language = "English", response_format = "Ordered responses",
  protocol_id = "P4-OFFLINE-RESTART", generation_id = "public-restart-fixture", seed = 411L,
  scale_name = "Planning and review fixture", scale_description = "Planted engineering controls.")
if (mode == "interrupt") commit(inputs, "frozen-inputs.rds")
stopifnot(identical(readRDS(path("frozen-inputs.rds")), inputs))

run <- function() {
  calls <- 0L
  forbid <- function(...) stop("Real provider reached by offline restart fixture.")
  mock_chat <- function(session, messages, ...) {
    calls <<- calls + 1L
    stopifnot(calls <= 2L, mode %in% c("interrupt", "restart"))
    fingerprint <- digest::digest(messages, algo = "sha256")
    commit(fingerprint, sprintf("%s-request-%d.rds", mode, calls))
    if (mode == "interrupt" && calls == 2L) quit(save = "no", status = 86L)
    c("1. I reserve time in advance for tasks I expect next week.",
      "1. I check the calendar before starting my daily tasks.")[[calls]]
  }
  testthat::local_mocked_bindings(.semantica_perform_request = forbid,
    .call_embed = forbid, .call_chat = mock_chat, .package = "SEMANTICA")
  if (mode == "reimport") {
    saved <- readRDS(path("public-result.rds"))
    items <- saved$review_packet[c("item_id", "slot_id", "item_text")]
    result <- do.call(semantica_indicator_pool, c(inputs, list(items = items)))
    stopifnot(identical(result$review_packet, saved$review_packet), calls == 0L)
    commit(list(calls = calls, packet_sha256 = digest::digest(result$review_packet, algo = "sha256")),
      "reimport.rds")
    return(invisible(NULL))
  }
  session <- structure(list(backend = "ollama", protocol = "ollama", chat_model = "mock"),
    class = "semantica_session")
  result <- do.call(semantica_indicator_pool, c(inputs, list(session = session)))
  stopifnot(mode == "restart", calls == 2L, nrow(result$review_packet) == 2L)
  commit(result, "public-result.rds")
}

if (mode == "grade") {
  before <- vapply(1:2, function(i) readRDS(path(sprintf("interrupt-request-%d.rds", i))), "")
  after <- vapply(1:2, function(i) readRDS(path(sprintf("restart-request-%d.rds", i))), "")
  stopifnot(identical(before, after), length(unique(before)) == 2L)
  reimport <- readRDS(path("reimport.rds"))
  stopifnot(reimport$calls == 0L)
  jsonlite::write_json(list(scope = "public indicator pool with mocked provider in separate R processes",
    status = "FAIL_AUTOMATIC_RESUME", rc_sha256 = rc_sha,
    frozen_inputs_sha256 = sha(path("frozen-inputs.rds")),
    requests_before_interruption = length(before), requests_on_restart = length(after),
    repeated_request_identities = length(intersect(before, after)),
    explicit_saved_item_reimport = "PASS", reimport_mock_calls = reimport$calls,
    provider_calls = 0L, original_study = "HOLD"), path("public-restart-result.json"),
    auto_unbox = TRUE, pretty = TRUE)
} else run()
