restart_slot <- function(slot, prompt) {
  headings <- c(schedule = "FACET NAME           : Schedule", review = "FACET NAME           : Review")
  lines <- strsplit(prompt, "\n", fixed = TRUE)[[1L]]
  matched <- names(headings)[headings %in% lines]
  stopifnot(length(matched) == 1L, identical(slot, matched))
  slot
}

restart_case <- function(path) {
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
  recover <- get(".semantica_recover_indicator_request", ns)
  object_id <- get(".semantica_object_md5", ns)
  saveRDS(Sys.getpid(), x$pid)
  interrupt <- function(stage, slot = NA_character_) {
    saveRDS(list(stage = stage, slot = slot, pid = Sys.getpid()), x$interruption)
    quit(save = "no", status = 86L)
  }
  forbid <- function(...) {
    cat("forbidden\n", file = x$forbidden, append = TRUE)
    stop("Real transport reached.")
  }
  testthat::local_mocked_bindings(
    .semantica_perform_request = forbid, .call_embed = forbid,
    .semantica_recover_indicator_request = function(session, request) {
      if (x$mode == "unstarted")
        interrupt("unstarted", session$.indicator_recovery$slot)
      recover(session, request)
    },
    .semantica_checkpoint_save = function(value, path) {
      saved <- save(value, path)
      if (x$mode == "reserved" && basename(path) == "intent.rds" &&
          identical(value$slot, "schedule")) interrupt("reserved", value$slot)
      if (x$mode == "committed" && basename(path) == "committed.rds" &&
          identical(basename(dirname(path)), object_id("schedule")))
        interrupt("committed", "schedule")
      invisible(saved)
    },
    .redesign_review_packet = function(...) {
      if (x$mode == "before_return") interrupt("before_return")
      packet(...)
    },
    .call_chat = function(session, messages, ...) {
      stopifnot(identical(session$retry_max_tries, 1L), identical(session$retry_on_failure, FALSE))
      context <- session$.indicator_recovery
      slot <- restart_slot(context$slot, messages[[1L]]$content)
      run <- file.path(x$journal, object_id(context[c("protocol_id", "run_id")]))
      directory <- file.path(run, object_id(slot))
      manifest <- file.path(run, "protocol.rds")
      intent <- semantica_read_checkpoint(file.path(directory, "intent.rds"))
      request <- c(list(messages = messages), list(...))
      request_hash <- digest::digest(request, algo = "sha256")
      stopifnot(identical(intent$slot, slot), identical(intent$request_sha256, request_hash),
        identical(intent$protocol_sha256, digest::digest(file = manifest, algo = "sha256")),
        identical(intent$max_transmissions, 1L), dir.exists(file.path(directory, "in-flight")))
      cat(slot, request_hash, Sys.getpid(), sep = "\t", file = x$calls, append = TRUE)
      cat("\n", file = x$calls, append = TRUE)
      if (x$mode == "in_flight" && slot == "review") interrupt("in_flight", slot)
      if (slot == "review") "1. I check my calendar each morning." else "1. I reserve time for upcoming tasks."
    }, .package = "SEMANTICA")
  factors <- list(
    Planning = list(description = "Plan ahead.", facets = list(Schedule = "Schedule tasks.")),
    Checking = list(description = "Verify plans.", facets = list(Review = "Review the calendar.")))
  slots <- data.frame(slot_id = c("schedule", "review"), factor = c("Planning", "Checking"),
    Facet = c("Schedule", "Review"), indicator_id = c("schedule", "review"),
    context_id = "mock", instruction = c("Plan future work.", "Check the calendar."),
    scoring_key = 1L, n_generate = 1L, min_supported = 1L)
  session <- structure(list(backend = "ollama", protocol = "ollama",
    chat_model = if (x$mode == "model") "changed" else "mock"), class = "semantica_session")
  result <- tryCatch(semantica_indicator_pool(factors, slots, "Engineering fixture",
    "English", "Frequency", protocol_id = "engineering", generation_id = "fixed",
    session = session, scale_name = "Planning",
    scale_description = if (x$mode == "wording") "Changed synthetic wording" else "Synthetic",
    seed = 411L), semantica_error_integrity = conditionMessage)
  saveRDS(result, x$result)
}

test_that("REC-01 through REC-10 exercise public restart in independent processes", {
  fixture <- tempfile("recovery-")
  dir.create(fixture)
  withr::defer(unlink(fixture, recursive = TRUE))
  worker <- file.path(fixture, "worker.R")
  writeLines(c("restart_slot <-", deparse(restart_slot, width.cutoff = 120L),
    "restart_case <-", deparse(restart_case, width.cutoff = 120L),
    "restart_case(commandArgs(TRUE)[[1L]])"), worker)
  package <- normalizePath(getNamespaceInfo(asNamespace("SEMANTICA"), "path"), winslash = "/")
  source <- file.exists(file.path(package, "R", "candidate_pool.R"))
  process_ids <- new.env(parent = emptyenv())
  run <- function(path, mode = "normal", cap = 2L, expected = 0L) {
    input <- file.path(path, "input.rds")
    result <- tempfile("result-", tmpdir = path)
    pid_file <- tempfile("pid-", tmpdir = path)
    interruption <- file.path(path, "interruption.rds")
    saveRDS(list(package = package, source = source, mode = mode, cap = cap,
      result = result, journal = file.path(path, "journal"), calls = file.path(path, "calls"),
      pid = pid_file, interruption = interruption, forbidden = file.path(path, "forbidden")), input)
    rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
    log <- suppressWarnings(system2(rscript, shQuote(c("--vanilla", worker, input)),
      stdout = TRUE, stderr = TRUE, timeout = 60))
    status <- as.integer(attr(log, "status") %||% 0L)
    expect_identical(status, expected, info = paste(log, collapse = "\n"))
    stopifnot(identical(status, expected), file.exists(pid_file))
    pid <- readRDS(pid_file)
    previous <- get0(basename(path), envir = process_ids, inherits = FALSE)
    stopifnot(length(pid) == 1L, pid != Sys.getpid(),
              !length(previous) || pid != tail(previous, 1L))
    assign(basename(path), c(previous, pid), envir = process_ids)
    if (expected == 86L) {
      record <- readRDS(interruption)
      target <- switch(mode, in_flight = "review", before_return = NA_character_, "schedule")
      stopifnot(identical(record, list(stage = mode, slot = target, pid = pid)),
                !file.exists(result))
    }
    if (expected == 0L) stopifnot(file.exists(result))
    if (expected == 0L && file.exists(result)) readRDS(result)
  }
  transmitted <- function(path) {
    marker <- file.path(path, "calls")
    if (!file.exists(marker)) return(character())
    rows <- read.delim(marker, header = FALSE, col.names = c("slot", "hash", "pid"),
                      colClasses = c("character", "character", "integer"))
    stopifnot(all(grepl("^[0-9a-f]{64}$", rows$hash)),
      all(rows$pid %in% get(basename(path), envir = process_ids, inherits = FALSE)))
    rows$slot
  }
  sealed <- function(path, name) list.files(file.path(path, "journal"),
    pattern = paste0("^", name, "[.]rds$"), recursive = TRUE, full.names = TRUE)
  slots <- c("schedule", "review")
  slot_id <- getFromNamespace(".semantica_object_md5", "SEMANTICA")
  snapshot <- function(path, name) {
    files <- sealed(path, name)
    stats::setNames(vapply(files, function(file) digest::digest(file = file, algo = "sha256"),
                           character(1L)), basename(dirname(files)))
  }
  active_slots <- function(path) {
    files <- sealed(path, "intent")
    basename(dirname(files[dir.exists(file.path(dirname(files), "in-flight"))]))
  }
  # The in-flight probe qualifies the harness against the real public path
  # before the full REC loop. Reuse that probe as REC-03.
  destination <- Sys.getenv("SEMANTICA_REFORMULATION_RECOVERY_OBSERVATIONS")
  qualification <- if (nzchar(destination)) sub("-cases.csv$", "-harness-observation.json", destination)
  if (!is.null(qualification)) {
    stopifnot(!identical(qualification, destination), !file.exists(qualification))
    withr::defer(if (!file.exists(qualification))
      jsonlite::write_json(list(passed = FALSE, qualification_case = "REC-03"),
        qualification, auto_unbox = TRUE, pretty = TRUE))
  }
  probe <- file.path(fixture, "REC-03")
  dir.create(probe)
  run(probe, "in_flight", expected = 86L)
  probe_commits <- snapshot(probe, "committed")
  stopifnot(identical(transmitted(probe), slots),
    length(sealed(probe, "intent")) == 2L,
    setequal(active_slots(probe), vapply(slots, slot_id, character(1L))),
    identical(names(probe_commits), slot_id("schedule")))
  resumed_probe <- run(probe)
  stopifnot(is.character(resumed_probe), grepl("Automatic retry withheld", resumed_probe, fixed = TRUE),
    identical(transmitted(probe), slots), identical(snapshot(probe, "committed"), probe_commits),
    !file.exists(file.path(probe, "forbidden")))
  if (!is.null(qualification)) {
    history <- read.delim(file.path(probe, "calls"), header = FALSE,
      col.names = c("slot", "hash", "pid"), colClasses = c("character", "character", "integer"))
    jsonlite::write_json(list(passed = TRUE, qualification_case = "REC-03", mode =
      if (source) "source" else "installed", subprocess_exit = 86L,
      pids = get("REC-03", envir = process_ids, inherits = FALSE),
      recorded_slots = transmitted(probe), request_sha256 = stats::setNames(as.list(history$hash), history$slot),
      committed_slots = "schedule",
      uncertain_slots = "review", retransmissions = 0L), qualification,
      auto_unbox = TRUE, pretty = TRUE)
  }
  rows <- vector("list", 10L)
  for (id in seq_along(rows)) {
    path <- file.path(fixture, sprintf("REC-%02d", id))
    if (id != 3L) dir.create(path)
    if (id == 3L) {
      expect_length(transmitted(path), 2L)
      expect_length(sealed(path, "intent"), 2L)
      expect_length(sealed(path, "committed"), 1L)
      expect_match(resumed_probe, "Automatic retry withheld")
    } else if (id <= 5L) {
      mode <- c("unstarted", "reserved", "in_flight", "committed", "before_return")[[id]]
      run(path, mode, expected = 86L)
      expect_length(transmitted(path), c(0L, 0L, 2L, 1L, 2L)[[id]])
      expect_length(sealed(path, "intent"), c(0L, 1L, 2L, 1L, 2L)[[id]])
      expect_length(sealed(path, "committed"), c(0L, 0L, 1L, 1L, 2L)[[id]])
      stopped_slots <- if (id <= 2L) character() else slots[seq_len(c(0L, 0L, 2L, 1L, 2L)[[id]])]
      stopifnot(setequal(active_slots(path), vapply(stopped_slots, slot_id, character(1L))))
      before <- snapshot(path, "committed")
      reserved_before <- snapshot(path, "intent")
      resumed <- run(path)
      after <- snapshot(path, "committed")
      stopifnot(identical(after[names(before)], before) || !length(before))
      if (length(reserved_before))
        stopifnot(identical(snapshot(path, "intent")[names(reserved_before)], reserved_before))
      expect_identical(resumed$review_packet$slot_id, slots)
    } else if (id == 9L) {
      expect_match(run(path, cap = 1L), "limit exhausted")
      before <- snapshot(path, "intent")
      expect_match(run(path, cap = 1L), "limit exhausted")
      expect_length(sealed(path, "intent"), 1L)
      stopifnot(identical(snapshot(path, "intent"), before))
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
        stopifnot(length(intents) == 2L)
        valid <- readBin(intents[[2L]], "raw", n = file.info(intents[[2L]])$size)
        stopifnot(file.copy(intents[[1L]], intents[[2L]], overwrite = TRUE))
        expect_match(run(path), "reservation or payload identity differs")
        writeBin(valid, intents[[2L]])
        foreign <- semantica_read_checkpoint(intents[[1L]])
        foreign$protocol_sha256 <- strrep("0", 64L)
        replacement <- tempfile("foreign-", tmpdir = dirname(intents[[1L]]))
        getFromNamespace(".semantica_checkpoint_save", "SEMANTICA")(foreign, replacement)
        stopifnot(file.copy(replacement, intents[[1L]], overwrite = TRUE))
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
    expect_identical(observed, expected, info = basename(path))
    expect_equal(duplicates + provider + lost, 0L, info = basename(path))
    stopifnot(identical(observed, expected), duplicates + provider + lost == 0L)
    rows[[id]] <- data.frame(case = basename(path),
      passed = identical(observed, expected) && duplicates + provider + lost == 0L,
      duplicate_committed_requests = duplicates, unexpected_provider_calls = provider,
      unresolved_reservation_cost_loss = lost)
  }
  if (nzchar(destination)) write.csv(do.call(rbind, rows), destination, row.names = FALSE)
})
