test_that("registered critical mutations are detected at the exercised layer", {
  variants <- fixture_theory_mutations()
  expect_identical(names(variants), sprintf("M%02d", 1:14))
  observed <- do.call(rbind, lapply(names(variants), function(id) {
    do.call(run_theory_mutation_check, c(list(id), variants[[id]]))
  }))
  for (i in seq_len(nrow(observed))) {
    row <- observed[i, ]
    expect_true(row$baseline_passed, info = row$mutation_id)
    expect_true(row$mutant_executed, info = row$mutation_id)
    expect_true(row$mutant_detected, info = row$mutation_id)
    expect_true(row$failure_matches_expected, info = row$mutation_id)
  }
  receipt <- Sys.getenv("SEMANTICA_THEORY_MUTATION_RECEIPT")
  if (nzchar(receipt)) utils::write.csv(observed, receipt, row.names = FALSE)
})
