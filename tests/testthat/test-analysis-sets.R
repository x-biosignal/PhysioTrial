make_analysis_participants <- function() {
  data.frame(
    id = as.character(seq_len(12L)),
    arm = c(rep(c("A", "B"), 5L), NA, NA),
    randomized = c(rep(TRUE, 10L), FALSE, FALSE),
    adherent = c(TRUE, TRUE, TRUE, FALSE, FALSE, rep(TRUE, 5L), NA, NA),
    completed = c(rep(TRUE, 5L), FALSE, rep(TRUE, 4L), NA, NA),
    outcome = c(seq_len(9L), NA, NA, NA),
    stringsAsFactors = FALSE
  )
}

make_analysis_deviations <- function() {
  data.frame(
    participant_id = c("2", "3", "4", "4", "4"),
    major = c(FALSE, TRUE, TRUE, TRUE, TRUE),
    code = c("minor", "eligibility", "visit", "dose", "dose"),
    stringsAsFactors = FALSE
  )
}

test_that("ITT and PP partition the complete source population", {
  trial <- Trial("sets", c("A", "B"))
  participants <- make_analysis_participants()
  itt <- intentionToTreat(trial, participants)
  pp <- perProtocol(
    trial,
    participants,
    deviations = make_analysis_deviations(),
    adherent_col = "adherent",
    completed_col = "completed"
  )

  expect_s3_class(itt, "analysis_set")
  expect_identical(itt$members$participant_id, as.character(1:10))
  expect_identical(itt$excluded$participant_id, c("11", "12"))
  expect_identical(itt$excluded$reason, rep("not_randomized", 2L))
  expect_true(is.na(participants$outcome[[10L]]))
  expect_true("10" %in% itt$members$participant_id)

  expect_identical(
    pp$members$participant_id,
    c("1", "2", "7", "8", "9", "10")
  )
  reasons <- stats::setNames(pp$excluded$reason, pp$excluded$participant_id)
  expect_identical(reasons[["3"]], "major_deviation:eligibility")
  expect_identical(
    reasons[["4"]],
    "major_deviation:dose;major_deviation:visit;nonadherent"
  )
  expect_identical(reasons[["5"]], "nonadherent")
  expect_identical(reasons[["6"]], "incomplete")
  expect_identical(reasons[["11"]], "not_randomized")

  for (set in list(itt, pp)) {
    included <- set$members$participant_id
    excluded <- set$excluded$participant_id
    expect_length(intersect(included, excluded), 0L)
    expect_setequal(c(included, excluded), set$source_ids)
  }
  expect_identical(analysisParticipants(pp), pp$participants)
  expect_identical(analysisExclusions(pp), pp$excluded)
})

test_that("PP reasons are deterministic while included rows follow source order", {
  trial <- Trial("sets-order", c("A", "B"))
  participants <- make_analysis_participants()
  deviations <- make_analysis_deviations()
  reference <- perProtocol(
    trial,
    participants,
    deviations,
    adherent_col = "adherent",
    completed_col = "completed"
  )
  set.seed(19)
  participants <- participants[sample(nrow(participants)), , drop = FALSE]
  deviations <- deviations[sample(nrow(deviations)), , drop = FALSE]
  shuffled <- perProtocol(
    trial,
    participants,
    deviations,
    adherent_col = "adherent",
    completed_col = "completed"
  )
  reason <- function(x) {
    x <- x$excluded[order(x$excluded$participant_id), , drop = FALSE]
    rownames(x) <- NULL
    x
  }
  expect_identical(reason(reference), reason(shuffled))
  expect_identical(
    shuffled$participants$id,
    participants$id[participants$id %in% shuffled$members$participant_id]
  )
})

test_that("PP joins deviations by exact ID and preserves all exclusion reasons", {
  trial <- Trial("sets-join", c("A", "B"))
  p <- data.frame(id = c("01", "1", "11", "0"), arm = c("A", "B", "A", NA),
                  randomized = c(TRUE, TRUE, TRUE, FALSE),
                  adherent = c(TRUE, FALSE, TRUE, NA),
                  completed = c(TRUE, FALSE, FALSE, NA))
  d <- data.frame(participant_id = c("1", "0", "1", "1", "01"),
                  major = c(TRUE, TRUE, TRUE, TRUE, FALSE),
                  code = c("visit", "screen", "dose", "visit", "minor"))
  x <- perProtocol(trial, p, d, adherent_col = "adherent", completed_col = "completed")
  expect_identical(analysisParticipants(x)$id, "01")
  expect_identical(analysisExclusions(x)$participant_id, c("1", "11", "0"))
  expect_identical(analysisExclusions(x)$reason, c(
    "major_deviation:dose;major_deviation:visit;nonadherent;incomplete",
    "incomplete", "not_randomized;major_deviation:screen"
  ))
})

test_that("accessors reject incomplete, overlapping and foreign memberships", {
  x <- intentionToTreat(Trial("sets-partition", c("A", "B")), make_analysis_participants())
  bad <- x
  bad$excluded <- bad$excluded[-1L, ]
  expect_error(analysisParticipants(bad), "partition")
  for (id in c("1", "12", "foreign", NA_character_)) {
    bad <- x
    bad$excluded$participant_id[1] <- id
    expect_error(analysisParticipants(bad), "partition")
  }
})

test_that("analysis-set validation rejects ambiguous source state", {
  trial <- Trial("sets-errors", c("A", "B"))
  participants <- make_analysis_participants()

  duplicated <- participants
  duplicated$id[[2L]] <- duplicated$id[[1L]]
  expect_error(intentionToTreat(trial, duplicated), "unique")

  missing_randomization <- participants
  missing_randomization$randomized[[1L]] <- NA
  expect_error(
    intentionToTreat(trial, missing_randomization),
    "non-missing logical"
  )

  bad_arm <- participants
  bad_arm$arm[[1L]] <- "unknown"
  expect_error(intentionToTreat(trial, bad_arm), "known trial arm")

  screen_arm <- participants
  screen_arm$arm[[11L]] <- "A"
  expect_error(intentionToTreat(trial, screen_arm), "arm = NA")

  deviations <- make_analysis_deviations()
  deviations$participant_id[[1L]] <- "unknown"
  expect_error(
    perProtocol(trial, participants, deviations),
    "absent from participants"
  )

  invalid_flag <- participants
  invalid_flag$adherent[[1L]] <- NA
  expect_error(
    perProtocol(trial, invalid_flag, adherent_col = "adherent"),
    "non-missing"
  )
  expect_error(analysisParticipants(list()), "analysis_set")
})

test_that("factor inputs and an empty PP set remain typed", {
  trial <- Trial("sets-factor", c("A", "B"))
  participants <- data.frame(
    id = factor(c("p1", "p2"), levels = c("p1", "p2", "unused")),
    arm = factor(c("A", "B"), levels = c("A", "B", "unused")),
    randomized = TRUE,
    adherent = FALSE
  )
  itt <- intentionToTreat(trial, participants)
  pp <- perProtocol(trial, participants, adherent_col = "adherent")
  expect_identical(itt$members$participant_id, c("p1", "p2"))
  expect_identical(itt$members$arm, c("A", "B"))
  expect_equal(nrow(pp$members), 0L)
  expect_equal(nrow(pp$participants), 0L)
  expect_identical(pp$excluded$reason, rep("nonadherent", 2L))
})

test_that("LOCF never fills backward or crosses participants", {
  trial <- Trial("locf", c("A", "B"))
  participants <- data.frame(
    id = c("p1", "p2", "screen"),
    arm = c("A", "B", NA),
    randomized = c(TRUE, TRUE, FALSE)
  )
  set <- intentionToTreat(trial, participants)
  outcomes <- data.frame(
    id = c("p1", "p1", "p1", "p2", "p2", "screen"),
    time = c(0, 1, 2, 0, 1, 0),
    value = c(NA, 2, NA, 9, NA, 100)
  )
  result <- analysisData(
    set,
    outcomes,
    time_col = "time",
    value_cols = "value",
    missing = "locf"
  )
  expect_equal(result$value, c(NA, 2, 2, 9, 9))
  expect_identical(attr(result, "analysis_set"), "ITT")
  expect_identical(attr(result, "excluded_ids"), "screen")

  shuffled <- outcomes[c(3, 1, 5, 2, 4, 6), , drop = FALSE]
  shuffled_result <- analysisData(
    set,
    shuffled,
    time_col = "time",
    value_cols = "value",
    missing = "locf"
  )
  expected <- c(2, NA, 9, 2, 9)
  expect_equal(shuffled_result$value, expected)
})

test_that("LOCF uses factor level order and preserves all-missing values", {
  trial <- Trial("locf-factor", c("A", "B"))
  participants <- data.frame(
    id = c("p1", "p2"),
    arm = c("A", "B"),
    randomized = TRUE
  )
  set <- intentionToTreat(trial, participants)
  outcomes <- data.frame(
    id = c("p1", "p1", "p2", "p2"),
    time = factor(
      c("a_followup", "z_baseline", "a_followup", "z_baseline"),
      levels = c("z_baseline", "a_followup")
    ),
    value = c(NA, 7, NA, NA)
  )
  result <- analysisData(
    set,
    outcomes,
    time_col = "time",
    missing = "locf"
  )
  expect_equal(result$value, c(7, 7, NA, NA))

  duplicate <- rbind(outcomes, outcomes[1L, ])
  expect_error(
    analysisData(set, duplicate, time_col = "time", missing = "locf"),
    "unique participant/time"
  )
  unknown <- outcomes
  unknown$id[[1L]] <- "unknown"
  expect_error(analysisData(set, unknown), "absent from the analysis source")
})

test_that("multiple-imputation callbacks must preserve row keys", {
  trial <- Trial("mi", c("A", "B"))
  participants <- data.frame(
    id = c("p1", "p2"),
    arm = c("A", "B"),
    randomized = TRUE
  )
  set <- intentionToTreat(trial, participants)
  outcomes <- data.frame(
    id = c("p1", "p1", "p2"),
    time = c(0L, 1L, 0L),
    value = c(NA, 2, 9)
  )
  imputer <- function(data, offset) {
    first <- data
    second <- data
    first$value[is.na(first$value)] <- offset
    second$value[is.na(second$value)] <- offset + 1
    list(first, second)
  }
  completed <- analysisData(
    set,
    outcomes,
    time_col = "time",
    missing = "multiple",
    imputer = imputer,
    offset = 4
  )
  expect_length(completed, 2L)
  expect_equal(completed[[1L]]$value, c(4, 2, 9))
  expect_equal(completed[[2L]]$value, c(5, 2, 9))
  expect_identical(attr(completed[[1L]], "included_ids"), c("p1", "p2"))

  expect_error(
    analysisData(
      set,
      outcomes,
      time_col = "time",
      missing = "multiple",
      imputer = function(x) x[c(3, 1, 2), ]
    ),
    "preserve participant IDs"
  )
  expect_error(
    analysisData(
      set,
      outcomes,
      time_col = "time",
      missing = "multiple",
      imputer = function(x) {
        x$time[[1L]] <- 99L
        x
      }
    ),
    "preserve time keys"
  )
  expect_error(
    analysisData(set, outcomes, missing = "multiple"),
    "imputer function"
  )
})

test_that("every imputation preserves observed values within the analysis set", {
  trial <- Trial("mi-values", c("A", "B"))
  participants <- data.frame(id = c("p1", "p2"), arm = c("A", "B"),
                             randomized = TRUE)
  set <- intentionToTreat(trial, participants)
  outcomes <- data.frame(id = c("p1", "p2", "p1"), visit = c(1, 1, 2),
                         score = c(7L, NA_integer_, 8L),
                         group = factor(c("a", "b", NA)))
  run <- function(f) {
    analysisData(set, outcomes, time_col = "visit", missing = "multiple",
                 imputer = f)
  }
  fill <- function(x) {
    x$score[2] <- 5.5
    x$group <- factor(c("a", "b", "a"), levels = c("b", "a"))
    x
  }
  result <- run(fill)
  expect_equal(result$score, c(7, 5.5, 8))
  expect_equal(as.character(result$group), c("a", "b", "a"))
  expect_error(run(function(x) {
    x <- fill(x)
    x$score[1] <- 99
    x
  }), "preserve observed values in 'score'")
  expect_error(run(function(x) {
    valid <- fill(x)
    changed <- valid
    changed$score[3] <- NA
    list(valid, changed)
  }), "preserve observed values in 'score'")
  expect_error(run(function(x) {
    x <- fill(x)
    x$group <- factor(c("b", "a", "a"), levels = c("b", "a"))
    x
  }), "preserve observed values in 'group'")
  expect_error(run(function(x) {
    x <- fill(x)
    x$shadow <- 0
    names(x)[ncol(x)] <- "score"
    x
  }), "preserve ID/time/value columns")
})

test_that("imputation cannot reassign treatment or silently lose a participant", {
  participants <- data.frame(id = letters[1:4], arm = rep(c("A", "B"), each = 2),
                             randomized = TRUE)
  set <- intentionToTreat(Trial("mi-arms", c("A", "B")), participants)
  outcomes <- transform(participants, score = c(1, NA, 7, 7),
                        baseline = c(NA, 2, 3, 4))
  run <- function(f, data = outcomes) {
    analysisData(set, data, value_cols = "score", missing = "multiple", imputer = f)
  }
  fill <- function(x) {
    x$score[is.na(x$score)] <- 1
    x
  }
  valid <- run(fill)
  expect_identical(valid$baseline, outcomes$baseline)
  expect_equal(with(valid, mean(score[arm == "B"]) - mean(score[arm == "A"])), 6)
  # An arm swap would make the same completed scores give a difference of -6.
  expect_error(run(function(x) {
    list(fill(x), transform(fill(x), arm = rev(arm)))
  }), "preserve non-target column 'arm'")
  expect_error(run(function(x) transform(fill(x), baseline = 1:4)),
               "preserve non-target column 'baseline'")
  expect_error(run(function(x) transform(fill(x), arm = NULL)),
               "all other input columns")
  duplicate <- outcomes
  names(duplicate)[3] <- "arm"
  expect_error(run(fill, duplicate), "unique, non-empty")
  expect_error(run(identity), "fill every missing value in 'score'")
  expect_error(run(function(x) list(fill(x), x)), "fill every missing value")
  expect_error(run(function(x) transform(x, score = c(1, Inf, 7, 7))),
               "finite for numeric")
  expect_warning(run(fill, outcomes[-2, ]), "1 analysis-set member.*no outcome rows")
})
