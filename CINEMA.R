CFG <- list(
  dir      = "E:/PROJECT/LEV VS PHT/SUBMISSION (CHILD NEUROSURGERY)",
  nets_rds = "cinema_output/networks_by_stratum.rds",
  out      = "cinema_output",
  seed     = 20260726
)
setwd(CFG$dir)

TYPE  <- "long_binary"
SM    <- "OR"
MODEL <- "random"
RUN_BAYES <- FALSE

suppressPackageStartupMessages({
  library(cinemar)
  library(netmeta)
  library(dplyr)
  library(readr)
})
if (isTRUE(RUN_BAYES)) suppressPackageStartupMessages(library(gemtc))

set.seed(CFG$seed)

nets   <- readRDS(CFG$nets_rds)
struct <- read_csv(file.path(CFG$out, "network_structure.csv"), show_col_types = FALSE)

LABEL <- c(
  early_P1_randomised    = "Early seizure, randomised",
  early_P2_nonrandomised = "Early seizure, non-randomised",
  late_P1_randomised     = "Late seizure, randomised",
  late_P2_nonrandomised  = "Late seizure, non-randomised",
  mort_P1_randomised     = "Mortality, randomised",
  mort_P2_nonrandomised  = "Mortality, non-randomised"
)

conv <- list()
built <- character(0)

for (tag in names(nets)) {
  p <- as.data.frame(nets[[tag]]$pairwise)
  closed <- isTRUE(struct$incoherence_assessable[struct$network == tag])

  arms <- bind_rows(
    p %>% transmute(id = studlab, t = treat1, r = event1, n = n1),
    p %>% transmute(id = studlab, t = treat2, r = event2, n = n2)
  ) %>%
    distinct(id, t, .keep_all = TRUE) %>%
    arrange(id, t)

  k <- n_distinct(arms$id)
  message(
    "\n[", tag, "] ", k, " studies, ", nrow(arms), " arms, ",
    if (closed) "closed loop" else "STAR, no node-split"
  )

  bay <- NULL
  if (isTRUE(RUN_BAYES)) {
    if (k < 3) {
      message("   fewer than 3 studies, Bayesian model skipped, frequentist only")
    } else {
      ab <- arms %>% transmute(study = id, treatment = t, responders = r, sampleSize = n)
      net <- mtc.network(data.ab = ab)

      mod <- mtc.model(
        net,
        type = "consistency",
        likelihood = "binom",
        link = "logit",
        linearModel = "random",
        hy.prior = mtc.hy.prior("std.dev", "dhnorm", 0, 1)
      )
      fit <- mtc.run(mod, n.adapt = 20000, n.iter = 100000, thin = 10)

      psrf <- max(gelman.diag(fit, multivariate = FALSE)$psrf[, 1], na.rm = TRUE)
      conv[[tag]] <- data.frame(
        network = tag,
        studies = k,
        max_psrf = psrf,
        converged = psrf < 1.05
      )
      message(
        "   max PSRF ", round(psrf, 4),
        if (psrf >= 1.05) "   NOT CONVERGED, do not report this stratum" else ""
      )

      ns <- NULL
      if (closed) {
        ns <- try(
          mtc.nodesplit(
            net,
            likelihood = "binom",
            link = "logit",
            linearModel = "random",
            n.adapt = 20000,
            n.iter = 100000,
            thin = 10
          ),
          silent = TRUE
        )
        if (inherits(ns, "try-error")) {
          message("   node-split failed, NULL")
          ns <- NULL
        }
      }

      rk <- try(rank.probability(fit), silent = TRUE)
      if (inherits(rk, "try-error")) rk <- NULL

      bay <- cnm_bayesian_gemtc(result = fit, nodesplit = ns, ranks = rk)
      saveRDS(fit, file.path(CFG$out, paste0("gemtc_fit_", tag, ".rds")))
    }
  }

  f <- file.path(CFG$out, paste0("cinema_", tag, ".cnm"))
  ok <- try(
    write_cinema_cnm(
      data = arms,
      type = TYPE,
      sm = SM,
      model = MODEL,
      bayesian = bay,
      title = unname(LABEL[tag]),
      outcome = unname(LABEL[tag]),
      file = f
    ),
    silent = TRUE
  )

  if (inherits(ok, "try-error")) {
    message("   FAILED: ", as.character(ok))
  } else {
    built <- c(built, f)
    message("   written ", f)
  }
}

if (length(conv) > 0) {
  write_csv(bind_rows(conv), file.path(CFG$out, "bayesian_convergence.csv"))
}

message("\n", length(built), " of 6 project files written.")
message(
  "Upload each to cinema.ispm.unibe.ch, enter risk of bias and indirectness ",
  "from the matching cinema_input_<tag>.csv, and read off the six domains."
)
