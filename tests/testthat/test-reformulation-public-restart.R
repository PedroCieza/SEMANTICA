restart_worker <- function(path) {
  x <- readRDS(path)
  if (x$source) {
    pkgload::load_all(x$package, quiet = TRUE)
  } else {
    .libPaths(c(dirname(x$package), .libPaths()))
    library(SEMANTICA, lib.loc = dirname(x$package))
    stopifnot(identical(normalizePath(find.package("SEMANTICA"), winslash = "/"), x$package))
  }
  options(semantica.indicator_checkpoint_dir = x$journal, semantica.indicator_max_requests = x$cap)
  ns <- asNamespace("SEMANTICA")
  save <- get(".semantica_checkpoint_save", ns)
  packet <- get(".redesign_review_packet", ns)
  forbid <- function(...) {
    cat("forbidden\n", file = x$forbidden, append = TRUE)
    stop("Real transport reached.")
  }
  testthat::local_mocked_bindings(
    .semantica_perform_request = forbid, .call_embed = forbid,
    .semantica_checkpoint_save = function(value, path) {
      saved <- save(value, path)
      if ((x$mode == "reserved" && basename(path) == "intent.rds") ||
          (x$mode == "committed" && basename(path) == "committed.rds"))
        quit(save = "no", status = 86L)
      invisible(saved)
    },
    .redesign_review_packet = function(...) {
      if (x$mode == "before_return") quit(save = "no", status = 86L)
      packet(...)
    },
    .call_chat = function(session, messages, ...) {
      stopifnot(identical(session$retry_max_tries, 1L), identical(session$retry_on_failure, FALSE))
      slot <- if (grepl("Check the calendar", messages[[1L]]$content, fixed = TRUE)) "review" else "schedule"
      cat(slot, "\n", file = x$calls, append = TRUE, sep = "")
      if (x$mode == "in_flight" && slot == "review") quit(save = "no", status = 86L)
      if (slot == "review") "1. I check my calendar each morning." else "1. I reserve time for upcoming tasks."
    }, .package = "SEMANTICA")
  factors <- list(
    Planning = list(description = "Plan ahead.", facets = list(Schedule = "Schedule tasks.")),
    Checking = list(description = "Verify plans.", facets = list(Review = "Review the calendar.")))
  slots <- data.frame(slot_id = c("schedule", "review"), factor = c("Planning", "Checking"),
    Facet = c("Schedule", "Review"), indicator_id = c("schedule", "review"),
    context_id = "mock", instruction = c("Plan future work.", "Check the calendar."),
    scoring_key = 1L, n_generate = 1L, min_supported = 1L)
  if (x$mode == "wording") slots$instruction[1L] <- "Plan tomorrow's tasks."
  session <- structure(list(backend = "ollama", protocol = "ollama",
    chat_model = if (x$mode == "model") "changed" else "mock"), class = "semantica_session")
  if (x$mode == "unstarted") quit(save = "no", status = 86L)
  result <- tryCatch(semantica_indicator_pool(factors, slots, "Engineering fixture",
    "English", "Frequency", protocol_id = "engineering", generation_id = "fixed",
    session = session, scale_name = "Planning", scale_description = "Synthetic",
    seed = 411L), semantica_error_integrity = conditionMessage)
  saveRDS(result, x$result)
}

test_that("REC-01 through REC-10 exercise public restart in independent processes", {
  fixture <- tempfile("recovery-")
  dir.create(fixture)
  withr::defer(unlink(fixture, recursive = TRUE))
  worker <- file.path(fixture, "worker.R")
  writeLines(c("worker <-", deparse(restart_worker, width.cutoff = 120L),
    "worker(commandArgs(TRUE)[[1L]])"), worker)
  package <- normalizePath(getNamespaceInfo(asNamespace("SEMANTICA"), "path"), winslash = "/")
  source <- file.exists(file.path(package, "R", "candidate_pool.R"))
  run <- function(path, mode = "normal", cap = 2L, expected = 0L) {
    input <- file.path(path, "input.rds")
    result <- tempfile("result-", tmpdir = path)
    saveRDS(list(package = package, source = source, mode = mode, cap = cap,
      result = result, journal = file.path(path, "journal"), calls = file.path(path, "calls"),
      forbidden = file.path(path, "forbidden")), input)
    rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
    log <- suppressWarnings(system2(rscript, shQuote(c("--vanilla", worker, input)),
      stdout = TRUE, stderr = TRUE, timeout = 60))
    expect_identical(as.integer(attr(log, "status") %||% 0L), expected,
                     info = paste(log, collapse = "\n"))
    if (expected == 0L && file.exists(result)) readRDS(result)
  }
  transmitted <- function(path) {
    marker <- file.path(path, "calls")
    if (file.exists(marker)) readLines(marker) else character()
  }
  sealed <- function(path, name) list.files(file.path(path, "journal"),
    pattern = paste0("^", name, "[.]rds$"), recursive = TRUE, full.names = TRUE)
  slots <- c("schedule", "review")
  rows <- vector("list", 10L)
  for (id in seq_along(rows)) {
    path <- file.path(fixture, sprintf("REC-%02d", id))
    dir.create(path)
    if (id <= 5L) {
      mode <- c("unstarted", "reserved", "in_flight", "committed", "before_return")[[id]]
      run(path, mode, expected = 86L)
      expect_length(transmitted(path), c(0L, 0L, 2L, 1L, 2L)[[id]])
      expect_length(sealed(path, "intent"), c(0L, 1L, 2L, 1L, 2L)[[id]])
      expect_length(sealed(path, "committed"), c(0L, 0L, 1L, 1L, 2L)[[id]])
      resumed <- run(path)
      if (id == 3L) expect_match(resumed, "Automatic retry withheld")
      else expect_identical(resumed$review_packet$slot_id, slots)
    } else if (id == 9L) {
      expect_match(run(path, cap = 1L), "limit exhausted")
      expect_match(run(path, cap = 1L), "limit exhausted")
      expect_length(sealed(path, "intent"), 1L)
    } else {
      first <- run(path)
      expect_identical(first$review_packet$slot_id, slots)
      if (id == 6L) {
        expect_match(run(path, "model"), "identity differs")
        expect_match(run(path, "wording"), "identity differs")
      } else if (id == 7L) {
        file <- sealed(path, "committed")[[1L]]
        envelope <- readRDS(file)
        envelope$checksum <- "modified"
        saveRDS(envelope, file)
        expect_match(run(path), "Invalid indicator request checkpoint")
      } else if (id == 8L) {
        intents <- sealed(path, "intent")
        stopifnot(length(intents) == 2L, file.copy(intents[[1L]], intents[[2L]], overwrite = TRUE))
        expect_match(run(path), "reservation or payload identity differs")
      } else {
        expect_identical(run(path)$review_packet, first$review_packet)
      }
    }
    observed <- transmitted(path)
    reserved <- length(sealed(path, "intent"))
    duplicates <- sum(duplicated(observed))
    provider <- as.integer(file.exists(file.path(path, "forbidden")))
    lost <- max(0L, length(observed) - reserved)
    expected <- if (id == 9L) "schedule" else slots
    expect_identical(observed, expected)
    expect_equal(duplicates + provider + lost, 0L)
    rows[[id]] <- data.frame(case = basename(path),
      passed = identical(observed, expected) && duplicates + provider + lost == 0L,
      duplicate_committed_requests = duplicates, unexpected_provider_calls = provider,
      unresolved_reservation_cost_loss = lost)
  }
  destination <- Sys.getenv("SEMANTICA_REFORMULATION_RECOVERY_OBSERVATIONS")
  if (nzchar(destination)) write.csv(do.call(rbind, rows), destination, row.names = FALSE)
})
