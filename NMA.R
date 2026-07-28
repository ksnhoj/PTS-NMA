
suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(tidyr); library(stringr)
  library(purrr); library(netmeta); library(writexl); library(tibble)
  library(tools)
})

CFG <- list(
  in_dir  = "data/raw",
  out_dir = "output",
  log_dir = "output/logs",
  fig_dir = "output/figures"
)

  reference  = "NoTx",
  core_nodes = c("LEV", "PHT", "NoTx"),

  sm     = "OR",
  method = "MH",
  seed   = 20260725,

  min_studies_network = 3,

  primary_presentation = "design_stratified",
  primary_model        = "common_MH",
  companion_model      = "random_IV",

  apply_C13 = TRUE,

  apply_C19_window = FALSE,

  apply_C20_scope = TRUE,

  use_rob_master  = TRUE,
  rob_master_file = "rob_master.xlsx",

  gate_duplicate_keys   = "warn",
  gate_rob              = "warn",
  gate_identifiers      = "warn",
  gate_ascertainment    = "warn",
  gate_cross_domain     = "warn",
  gate_window           = "warn",
  gate_eligibility      = "warn",
  gate_rob_coverage     = "warn",

  describe_pediatric = TRUE,

  run_evidence_map = TRUE,

  run_extended  = FALSE,
  extended_nodes = c("LEV", "PHT", "NoTx", "VPA"),

  autorun = TRUE
)
CFG$input_dir <- CFG$in_dir

for (p in c(CFG$out_dir, CFG$log_dir, CFG$fig_dir)) {
  dir.create(p, showWarnings = FALSE, recursive = TRUE)
}
set.seed(CFG$seed)

FILES <- c(
  early = "01_Early_Seizure.xlsx",
  late  = "02_Late_Seizure.xlsx",
  mort  = "03_Mortality.xlsx",
  ae    = "04_Adverse_Event.xlsx",
  func  = "05_Function.xlsx",
  los   = "06_LOS.xlsx",
  neuro = "07_Neurobehavior.xlsx"
)

MANIFEST_PATH <- file.path(CFG$out_dir, "source_manifest.csv")

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

.logfile <- function(dom) file.path(CFG$log_dir, paste0("corrections_", dom, ".txt"))

.LOGBUF <- new.env(parent = emptyenv())
.LOGBUF$rows <- list()

log_line <- function(dom, id, study, variable, old, new, rationale) {
  line <- sprintf("%s | %s | %s | %s | old=%s | new=%s | %s",
                  format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                  id, study, variable, old, new, rationale)
  cat(line, "\n", file = .logfile(dom), append = TRUE, sep = "")
  .LOGBUF$rows[[length(.LOGBUF$rows) + 1L]] <- tibble(
    domain = dom, correction = id, study = study, variable = variable,
    old_value = as.character(old), new_value = as.character(new),
    rationale = rationale, applied_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  )
  invisible(line)
}

log_table <- function() {
  if (length(.LOGBUF$rows) == 0) {
    return(tibble(domain = character(), correction = character(), study = character(),
                  variable = character(), old_value = character(), new_value = character(),
                  rationale = character(), applied_at = character()))
  }
  bind_rows(.LOGBUF$rows)
}

init_log <- function(dom) {
  cat(sprintf("# correction log for domain: %s\n# run: %s\n# pipeline: run_nma_v1.4.R\n",
              dom, format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
      file = .logfile(dom), append = FALSE)
}

close_log <- function(dom) {
  n <- sum(vapply(.LOGBUF$rows, function(r) identical(r$domain[1], dom), logical(1)))
  if (n == 0) {
    cat("NO CORRECTIONS APPLIED TO THIS DOMAIN IN THIS RUN\n",
        file = .logfile(dom), append = TRUE)
  } else {
    cat(sprintf("# %d correction line(s) written for this domain\n", n),
        file = .logfile(dom), append = TRUE)
  }
  invisible(n)
}

fail <- function(...) stop(paste0("[GATE FAILURE] ", sprintf(...)), call. = FALSE)
note <- function(...) message(sprintf(...))

.GATE <- new.env(parent = emptyenv())
.GATE$rows <- list()

gate_report <- function(gate, mode, dom, detail_df) {
  if (is.null(detail_df) || nrow(detail_df) == 0) {
    note("[%s] gate %s: clean", dom, gate)
    return(invisible(TRUE))
  }
  detail_df$gate <- gate
  detail_df$domain <- dom
  .GATE$rows[[length(.GATE$rows) + 1L]] <- detail_df
  msg <- sprintf("[%s] gate %s flagged %d item(s). See the gate_audit sheet.",
                 dom, gate, nrow(detail_df))
  if (identical(mode, "fail")) fail("%s", msg) else note("%s", msg)
  invisible(FALSE)
}

gate_table <- function() {
  if (length(.GATE$rows) == 0) {
    return(tibble(gate = character(), domain = character(), study_id = character(),
                  item = character(), detail = character()))
  }
  bind_rows(.GATE$rows)
}

ALIAS <- list(
  study_id            = c("study_id", "Study_ID"),
  arm_id              = c("arm_id", "Arm_ID"),
  drug_node           = c("drug_node", "Treatment_Node"),
  drug_name           = c("drug_name", "Drug_Name"),
  cohort              = c("population", "Population"),
  population          = c("adult_or_pediatric", "Adult_or_Pediatric"),
  design_binary       = c("study_design_binary"),
  design_text         = c("study_design", "RCT_or_NRS"),
  overall_rob         = c("overall_rob", "ROB_Overall"),
  rob_tool            = c("rob_tool", "ROB_Tool"),
  pmid                = c("pmid", "PMID"),
  doi                 = c("doi", "DOI"),
  n_analyzed          = c("n_analyzed", "N_Analyzed"),
  total               = c("total", "total_patients", "Total"),
  total_fallback      = c("n_analyzed", "sample_size_used", "N_Analyzed"),
  los_icu_mean        = c("icu_los_mean_days"),
  ascertainment       = c("ascertainment_method", "Seizure_Ascertainment"),
  ascertainment_group = c("ascertainment_group"),
  primary_timepoint   = c("primary_timepoint"),
  followup_timepoint  = c("followup_timepoint"),
  followup_window     = c("Followup_Days", "followup_days"),
  eligible            = c("Eligible_for_NMA"),
  events_early        = c("Early_Seizure_Events"),
  events_late         = c("late_seizure_events"),
  events_mort         = c("mortality_events"),
  nonevents           = c("NonEvents"),
  events_ae           = c("patients_with_event"),
  events_func         = c("function_events_favorable"),
  events_neuro        = c("events"),
  los_mean            = c("hospital_los_mean_days"),
  los_sd              = c("hospital_los_sd")
)

resolve_col <- function(df, concept, required = TRUE) {
  cands <- ALIAS[[concept]]
  hit <- cands[cands %in% names(df)]
  if (length(hit) == 0) {
    if (required) fail("column concept '%s' resolved to nothing. Tried: %s",
                       concept, paste(cands, collapse = ", "))
    return(NA_character_)
  }
  hit[1]
}

manifest_write <- function(dir = CFG$in_dir, path = MANIFEST_PATH) {
  fs <- file.path(dir, unname(FILES))
  ok <- file.exists(fs)
  if (!all(ok)) fail("manifest_write: missing %s", paste(fs[!ok], collapse = ", "))
  m <- tibble(file = unname(FILES),
              md5 = unname(tools::md5sum(fs)),
              bytes = file.info(fs)$size,
              frozen_on = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  utils::write.csv(m, path, row.names = FALSE)
  note("source manifest written to %s for %d files", path, nrow(m))
  m
}

manifest_check <- function(dir = CFG$in_dir, path = MANIFEST_PATH) {
  if (!file.exists(path)) {
    note("no source manifest found. Writing one now from the current workbooks.")
    manifest_write(dir, path)
    return(invisible(TRUE))
  }
  m <- utils::read.csv(path, stringsAsFactors = FALSE)
  now <- unname(tools::md5sum(file.path(dir, m$file)))
  bad <- m$file[is.na(now) | now != m$md5]
  if (length(bad) > 0) {
    fail(paste0("frozen source modified since %s: %s. ",
                "Revert the file and move the change into apply_corrections()."),
         m$frozen_on[1], paste(bad, collapse = ", "))
  }
  note("source integrity ok, %d files match the manifest", nrow(m))
  invisible(TRUE)
}

coerce_numeric_strict <- function(x, label, study, dom) {
  raw <- trimws(as.character(x))
  is_nr <- raw %in% c("NR", "NA", "N/A", "", "None") | is.na(raw)
  num <- suppressWarnings(as.numeric(raw))
  offend <- which(!is_nr & is.na(num))
  if (length(offend) > 0) {
    fail("non-numeric text in analysis column '%s' [%s]: %s",
         label, dom,
         paste(sprintf("%s='%s'", study[offend], raw[offend]), collapse = "; "))
  }
  num
}

check_event_identity <- function(d, dom, stage = "import") {
  bad <- d %>%
    filter(!is.na(events), !is.na(total), !is.na(nonevents),
           abs(events + nonevents - total) > 1e-8)
  if (nrow(bad) > 0) {
    fail("[%s/%s] events + nonevents != total in %d arm(s):\n%s",
         dom, stage, nrow(bad),
         paste(sprintf("  %s | %s | events=%g nonevents=%g total=%g",
                       bad$study_id, bad$arm_id, bad$events, bad$nonevents, bad$total),
               collapse = "\n"))
  }
  invisible(TRUE)
}

NODE_TOKENS <- tibble::tribble(
  ~token,          ~node,
  "levetiracetam", "LEV",
  "keppra",        "LEV",
  "phenytoin",     "PHT",
  "fosphenytoin",  "PHT",
  "dilantin",      "PHT",
  "valproate",     "VPA",
  "valproic",      "VPA",
  "depakote",      "VPA",
  "carbamazepine", "CBZ",
  "tegretol",      "CBZ",
  "phenobarbital", "PB",
  "primidone",     "PB",
  "perampanel",    "PER",
  "lacosamide",    "LCM",
  "brivaracetam",  "BRV",
  "magnesium",     "MG"
)

NOTX_STRONG <- c("no prophylaxis", "no prophylactic", "no asm", "no aed",
                 "no levetiracetam", "no phenytoin", "no anticonvulsant",
                 "no antiepileptic", "no seizure prophylaxis", "no treatment",
                 "without prophylaxis", "did not receive")

NOTX_TOKENS <- c("placebo", "observation", "diluent", "normal saline",
                 "usual care", "no prophylaxis", "no prophylactic",
                 "control", "no asm", "no aed", "none")

MIXED_PATTERNS <- c("first- and second", "first/second", "mixed asm", "mixed aed",
                    "asm prophylaxis", "aed prophylaxis", "prophylaxis group",
                    "various", "levetiracetam or phenytoin", "antiepileptic drugs")

COMBO_PATTERNS <- c("after iv phenytoin loading", "after phenytoin loading",
                    "following phenytoin load")

map_node <- function(drug_name, drug_node, arm_id) {
  s <- tolower(paste(drug_node, drug_name, arm_id, sep = " | "))
  s <- gsub("\u2264", "<=", s)
  s <- gsub("\u2265", ">=", s)

  if (any(str_detect(s, fixed(COMBO_PATTERNS)))) return("COMBO")
  if (any(str_detect(s, fixed(NOTX_STRONG))))    return("NoTx")
  if (any(str_detect(s, fixed(MIXED_PATTERNS)))) return("MIXED_ASM")

  hits <- unique(NODE_TOKENS$node[str_detect(s, fixed(NODE_TOKENS$token))])
  if (length(hits) == 1) return(hits)
  if (length(hits) > 1)  return("MIXED_ASM")
  if (any(str_detect(s, fixed(NOTX_TOKENS)))) return("NoTx")
  "UNRESOLVED"
}

COHORT_SPLIT_REGISTRY <- tibble::tribble(
  ~study_id,   ~domain, ~correction, ~rationale,
  "Cheng2026", "mort",  "C21", "One publication reporting three independent acute brain injury cohorts (ischemic stroke, haemorrhagic stroke, traumatic brain injury) with a separate no-ASM comparator in each. These are separate studies for network purposes. Without the split, C18 collapsed the three comparators into a single arm of 30797/657953.",
  "Cheng2026", "los",   "C21", "Same publication, same three cohorts."
)

canonicalise <- function(d) {

  d$node <- vapply(
    seq_len(nrow(d)),
    function(i) map_node(d$drug_name_raw[i], d$drug_node_raw[i], d$arm_id[i]),
    character(1)
  )

  dom <- d$domain[1]
  registered <- COHORT_SPLIT_REGISTRY$study_id[COHORT_SPLIT_REGISTRY$domain == dom]

  coh <- trimws(as.character(d$cohort))
  coh[is.na(coh) | coh == ""] <- "Overall"
  coh <- gsub("[^A-Za-z0-9]+", "_", coh)
  coh <- gsub("_+", "_", coh)
  coh <- gsub("^_|_$", "", coh)

  n_coh <- ave(coh, d$study_id, FUN = function(x) length(unique(x)))
  do_split <- (n_coh > 1) & (d$study_id %in% registered)

  d$cohort_label <- coh
  d$study_unit <- ifelse(do_split, paste(d$study_id, coh, sep = "_"), d$study_id)

  fired <- unique(d$study_id[do_split])
  if (length(fired) > 0) {
    for (s in fired) {
      log_line(dom, "C21", s, "study_unit", s,
               paste(sort(unique(d$study_unit[d$study_id == s])), collapse = " | "),
               COHORT_SPLIT_REGISTRY$rationale[
                 COHORT_SPLIT_REGISTRY$study_id == s & COHORT_SPLIT_REGISTRY$domain == dom][1])
    }
  }

  unreg <- unique(d$study_id[(n_coh > 1) & !(d$study_id %in% registered)])
  if (length(unreg) > 0) {
    det <- data.frame(
      study_id = unreg, item = "cohort text varies across arms",
      detail = "not registered in COHORT_SPLIT_REGISTRY, so no split was applied. Confirm this is prose variation and not a genuine multi-cohort publication.",
      stringsAsFactors = FALSE)
    gate_report("cohort_text_variation", "warn", dom, det)
  }

  d
}

import_domain <- function(dom, file, event_concept) {
  path <- file.path(CFG$in_dir, file)
  if (!file.exists(path)) fail("frozen input not found: %s", path)

  raw <- readxl::read_excel(path, .name_repair = "minimal")
  raw_names <- names(raw)
  blank_name <- is.na(raw_names) | trimws(raw_names) == ""

  if (any(blank_name)) {
    populated_blank <- which(
      blank_name & vapply(raw[blank_name], function(x) any(!is.na(x)), logical(1))
    )
    if (length(populated_blank) > 0) {
      fail("[%s] populated source column(s) have blank names: %s",
           dom, paste(populated_blank, collapse = ", "))
    }
    note("[%s] removing %d unnamed empty source column(s)", dom, sum(blank_name))
    raw <- raw[, !blank_name, drop = FALSE]
  }
  names(raw) <- trimws(names(raw))

  cn <- list(
    sid  = resolve_col(raw, "study_id"),
    arm  = resolve_col(raw, "arm_id"),
    nd   = resolve_col(raw, "drug_node"),
    drug = resolve_col(raw, "drug_name"),
    coh  = resolve_col(raw, "cohort", required = FALSE),
    pop  = resolve_col(raw, "population"),
    des  = resolve_col(raw, "design_binary"),
    rob  = resolve_col(raw, "overall_rob"),
    rbt  = resolve_col(raw, "rob_tool", required = FALSE),
    pmid = resolve_col(raw, "pmid", required = FALSE),
    doi  = resolve_col(raw, "doi",  required = FALSE),
    tot  = resolve_col(raw, "total"),
    ev   = resolve_col(raw, event_concept),
    ne   = resolve_col(raw, "nonevents", required = FALSE),
    asc  = resolve_col(raw, "ascertainment", required = dom %in% c("early", "late")),
    ascg = resolve_col(raw, "ascertainment_group", required = dom %in% c("early", "late")),
    win  = resolve_col(raw, "followup_window", required = FALSE),
    elig = resolve_col(raw, "eligible", required = FALSE),
    ptp  = resolve_col(raw, "primary_timepoint", required = identical(dom, "mort"))
  )

  gettxt <- function(col) {
    if (is.na(col)) rep(NA_character_, nrow(raw)) else trimws(as.character(raw[[col]]))
  }

  d <- tibble(
    study_id      = trimws(as.character(raw[[cn$sid]])),
    arm_id        = trimws(as.character(raw[[cn$arm]])),
    drug_node_raw = as.character(raw[[cn$nd]]),
    drug_name_raw = as.character(raw[[cn$drug]]),
    cohort        = gettxt(cn$coh),
    population    = trimws(as.character(raw[[cn$pop]])),
    design_binary = trimws(as.character(raw[[cn$des]])),
    overall_rob   = gettxt(cn$rob),
    rob_tool      = gettxt(cn$rbt),
    pmid          = gettxt(cn$pmid),
    doi           = gettxt(cn$doi),
    events_raw    = raw[[cn$ev]],
    total_raw     = raw[[cn$tot]],
    nonevents_raw = if (!is.na(cn$ne)) raw[[cn$ne]] else NA,
    ascertainment       = gettxt(cn$asc),
    ascertainment_group = gettxt(cn$ascg),
    followup_window     = gettxt(cn$win),
    eligible_flag       = gettxt(cn$elig),
    primary_timepoint   = if (!is.na(cn$ptp)) gettxt(cn$ptp) else rep("Yes", nrow(raw))
  )
  d$domain <- dom
  d$row_in_file <- seq_len(nrow(d))

  d$events    <- coerce_numeric_strict(d$events_raw, cn$ev,  d$study_id, dom)
  d$total     <- coerce_numeric_strict(d$total_raw,  cn$tot, d$study_id, dom)
  d$nonevents <- if (!is.na(cn$ne)) {
    coerce_numeric_strict(d$nonevents_raw, cn$ne, d$study_id, dom)
  } else {
    rep(NA_real_, nrow(d))
  }

  check_event_identity(d, dom, "import")
  d
}

SOURCE_VERIFICATION <- tibble::tribble(
  ~study_id,    ~domain,        ~verified_on,  ~verified_against,                          ~finding,
  "Bahey2024",  "early",        "2026-07-25",  "J Emerg Trauma Shock 2024;17:25-32, Table 1 and Figure 1",
  "Table 1 gives 13/183 phenytoin and 0/456 no-phenytoin. Both are correctly extracted. Figure 1 shows 173 received phenytoin alone with 9 events, the other 10 also received levetiracetam. Methods state seizures were clinically witnessed fits and continuous EEG was not feasible, so neither arm is EEG ascertained.",
  "Bahey2024",  "mort",         "2026-07-25",  "J Emerg Trauma Shock 2024;17:25-32, Table 1",
  "Mortality 22/183 phenytoin and 10/456 no-phenytoin confirmed. Not split by monotherapy in the source, so C13 is not applied to this domain. Phenytoin group had median GCS 10 versus 15 and 54.4 percent severe TBI versus 12.9 percent, so the contrast is confounded by indication. This study is retained. In v1.4 it falls into the P2 non-randomised network, where the confounding is the finding rather than a defect in the primary estimate.",
  "KhanSA2016", "early",        "2026-07-25",  "J Ayub Med Coll Abbottabad 2016;28(3):455-60, Table 1",
  "Study is real and correctly cited. Phenytoin 4/77 and levetiracetam 7/77 confirmed. Age range 5 to 50 years with observed range 7 to 48, so the Mixed population label is right. No EEG monitoring, so Clinical ascertainment is right. Source has an internal typo, the female count is given as 29 in the text and 39 in the cross tables, which does not affect the 2x2.",
  "Manaka1992", "late",         "2026-07-25",  "Jpn J Psychiatry Neurol 1992;46:311-15",
  "Phenobarbital 8/50, randomised control 8/76 and mild-injury group II 0/65 all confirmed. Group II was a separate non-randomised mild-injury cohort, not a comparator arm, so it is quarantined by C15. All three arms share identical ascertainment text. Drug started at the beginning of the second month, so this is not acute-window prophylaxis."
)

PENDING_VERIFICATION <- tibble::tribble(
  ~study_id,      ~domain, ~reason,
  "Ahmed2024",    "mort",  "arm rows triplicated with inconsistent events (20, 18, 20 on the same denominator)",
  "Young2004",    "mort",  "mortality events identical to the early seizure events, and arm rows duplicated with blank events",
  "Haque2021",    "early", "follow-up window recorded as Hospitalization rather than 7 days, event rate 37 to 41 percent is not compatible with early post-traumatic seizure"
)

ASCERTAINMENT_REGISTRY <- tibble::tribble(
  ~study_id,    ~domain, ~new_group,  ~correction, ~rationale,
  "Bahey2024",  "early", "Clinical",  "C14",
  "Source Methods state continuous EEG monitoring was not feasible and seizures were clinically witnessed fits. The EEG-based label on the control arm was an extraction error and split the study across both Table 4 strata.",
  "Manaka1992", "late",  "EEG-based", "C16",
  "All three arms carry the identical ascertainment text 'Clinical observation + EEG'. Two arms were grouped Clinical and one EEG-based, which is an extraction inconsistency."
)

QC_EXCEPTIONS <- tibble::tribble(
  ~study,       ~domain, ~reason,
  "Klein2012",  "late",  "PDF confirms late PTE 6/66 and 8/60. Not copied from early seizure.",
  "Temkin1990", "late",  "NEJM Fig 1 and Fig 2 both report 26 placebo events independently.",
  "Inglet2016", "early", "Publication reports 2/557 for prophylaxis in BOTH analyses. Control differs.",
  "Manaka1992", "late",  "Two design labels in one study. Group II is quarantined by C15, so only the randomised arms remain."
)

COLLAPSE_REGISTRY <- tibble::tribble(
  ~study,        ~node, ~correction, ~rationale,
  "Zangbar2016", "PHT", "C03", "Phenytoin + fosphenytoin (same active drug)",
  "Ohman2022",   "LEV", "C08", "Dose-stratified levetiracetam arms",
  "Temkin1999",  "VPA", "C01", "Two valproate duration arms",
  "Temkin2007",  "MG",  "C11", "Multiple magnesium dose arms",
  "Cheng2026",   "NoTx", "C18", "Retained only as a fallback. With the v1.4 cohort split (V2) this should no longer fire, because the three acute brain injury cohorts now become separate study units. If it still fires, the cohort column did not resolve and that must be investigated before anything downstream is quoted."
)

SCOPE_EXCLUSIONS <- tibble::tribble(
  ~study_id,    ~cohort_pattern,        ~correction, ~rationale,
  "Cheng2026",  "Ischemic stroke",      "C20", "Ischemic stroke cohort is not traumatic brain injury and is outside the review question.",
  "Cheng2026",  "Hemorrhagic stroke",   "C20", "Haemorrhagic stroke cohort is not traumatic brain injury and is outside the review question.",
  "Cheng2026",  "Excluded",             "C20", "Cohort marked Excluded in the frozen workbook. Retained as a quarantined row so that the included-studies table records the exclusion with a reason rather than dropping it silently."
)

RETIRED_CORRECTIONS <- tibble::tribble(
  ~correction, ~retired_in, ~reason,
  "C12", "v1.3",
  "Manaka1992 study-unit splitting. After the phenobarbital arm falls out as a non-core node, both derived units held a single NoTx arm and were dropped as singletons. Replaced by C15.",
  "PED_NETWORK", "v1.4",
  "The paediatric network fit is retired. k was 2 under Mantel-Haenszel and 3 under inverse variance with I-squared 0.88, and the LEV vs NoTx odds ratio of 7.97 was produced by Surtees2021 (NoTx 0/123) and McNamara2025 (NoTx 2/430), which is confounding by indication. The blueprint already stated that paediatric is a subgroup and not a network. Replaced by describe_pediatric()."
)

DIVERGENT_CORRECTIONS <- tibble::tribble(
  ~correction, ~study,        ~workflow_states,   ~workbook_holds, ~impact_if_changed, ~action,
  "C02", "Zangbar2016", "control 27 of 1471", "control 7 of 208",
  "MATERIAL. The no-prophylaxis event rate falls from 3.4 to 1.8 percent and the NoTx node gains a large amount of weight in the early network. Direction of change is to weaken the apparent benefit of prophylaxis further.",
  "Check the PDF. If the study is propensity matched, 208 against 208 is the correct analysis population and the workbook is right. If 1471 is the full unmatched cohort, using it reintroduces the confounding the matching removed. Record the choice either way. Do not change the workbook without a log line.",
  "C04", "Ohman2022",  "events 9, 9 and 33", "events 11, 11 and 29",
  "NONE. All three arms are levetiracetam dose strata, the study is flagged non-comparative by C04 and never enters any network.",
  "Reconcile the numbers in the workflow document for the record. No analytic action.",
  "C06", "Pingue2022", "reclassify as a mixed-drug arm", "Treatment_Node is 'AED prophylaxis', drug name is 'First/Second gen AEDs'",
  "NONE. map_node() already resolves this to MIXED_ASM through the 'aed prophylaxis' and 'first/second' patterns, so the arm is quarantined and the study falls out as a singleton. The correction is already in force.",
  "Mark C06 as implemented in the workflow document.",
  "-", "Young1983", "entered twice with two different denominators", "two clean arms, 5 of 136 and 4 of 108, no duplication",
  "NONE. Already fixed in the frozen workbook.",
  "Remove this item from the defect table in section 6 of the workflow."
)

CORPUS_RECONCILIATION <- tibble::tribble(
  ~workbook,                  ~workflow_arms, ~workflow_studies, ~actual_arms, ~actual_studies, ~status,
  "01_Early_Seizure.xlsx",    106, 50, 102, 48, "MISMATCH. Four arms and two studies fewer than the document states.",
  "02_Late_Seizure.xlsx",      46, 20,  43, 19, "MISMATCH. Three arms and one study fewer.",
  "03_Mortality.xlsx",         47, 20,  57, 20, "MISMATCH. Ten arms more on the same study count. Consistent with the Cheng2026 cohort rows and the Ahmed2024 triplication.",
  "04_Adverse_Event.xlsx",     55, 25,  55, 25, "match",
  "05_Function.xlsx",          16,  8,  16,  8, "match",
  "06_LOS.xlsx",               37, 16,  37, 16, "match",
  "07_Neurobehavior.xlsx",     22,  9,  22,  9, "match",
  "TOTAL unique studies",      NA, 65,  NA, 62, "MISMATCH. Reconcile before the PRISMA flow diagram is drawn."
)

NETWORK_RECONCILIATION <- tibble::tribble(
  ~outcome, ~workflow_states,              ~run_produced,          ~note,
  "early",  "21 studies, closed triangle", "22 studies, closed triangle", "reconcile the count",
  "late",   "9 studies, closed triangle",  "8 studies, closed triangle",  "reconcile the count",
  "mort",   "9 studies, OPEN PATH",        "10 studies, CLOSED triangle",
  "The workflow expects netsplit() to fail on mortality because there is no loop. That is stale. All three edges are present (LEV-PHT 4, NoTx-PHT 5, LEV-NoTx 1), so mortality has a closed loop and inconsistency IS testable. Update Phase 5 of the workflow."
)

classify_window <- function(x) {
  s <- tolower(trimws(as.character(x)))
  s[is.na(s)] <- ""
  out <- rep("unclassified", length(s))
  out[str_detect(s, "^7 ?days?$|^<=ance?7|^\u22647|^<= ?7|^\u2264 ?7 ?days?$")] <- "within_7d"
  out[str_detect(s, "7 ?days")] <- "within_7d"
  out[str_detect(s, "7\u201310|7-10")] <- "extended_7_to_10d"
  out[str_detect(s, "hospitali|inpatient")] <- "admission_bounded"
  out[str_detect(s, "^0 ?days?$")] <- "zero_or_blank"
  out[s == ""] <- "zero_or_blank"
  out[str_detect(s, "\\+[A-Z]{2}[0-9]+:")] <- "corrupted_formula"
  out[str_detect(s, "month|year|180|365|730|484|808|~30")] <- "long_study_followup"
  out
}

apply_corrections <- function(d, dom) {

  d$noncomparative <- rep(FALSE, nrow(d))
  if (any(d$study_id == "Ohman2022")) {
    d$noncomparative <- d$noncomparative | d$study_id == "Ohman2022"
    log_line(dom, "C04", "Ohman2022", "noncomparative", "FALSE", "TRUE",
             "single-agent dose comparison, no between-drug contrast")
  }

  if (identical(dom, "late") && any(d$study_id == "Manaka1992" & d$design_binary == "NRS")) {
    hit <- d$study_id == "Manaka1992" & d$design_binary == "NRS"
    d$noncomparative <- d$noncomparative | hit
    log_line(dom, "C15", "Manaka1992", "noncomparative", "FALSE", "TRUE",
             "Group II was a separate mild-injury cohort that was never randomised and had no comparator within the trial. PDF verified.")
  }

  pend <- PENDING_VERIFICATION$study_id[PENDING_VERIFICATION$domain == dom]
  if (length(pend) > 0 && any(d$study_id %in% pend)) {
    d$pending_verification <- d$study_id %in% pend
    for (s in intersect(pend, unique(d$study_id))) {
      rsn <- PENDING_VERIFICATION$reason[
        PENDING_VERIFICATION$domain == dom & PENDING_VERIFICATION$study_id == s][1]
      log_line(dom, "C17", s, "pending_verification", "FALSE", "TRUE", rsn)
    }
  } else {
    d$pending_verification <- rep(FALSE, nrow(d))
  }

  d$out_of_scope <- rep(FALSE, nrow(d))
  if (isTRUE(CFG$apply_C20_scope)) {
    for (i in seq_len(nrow(SCOPE_EXCLUSIONS))) {
      hit <- d$study_id == SCOPE_EXCLUSIONS$study_id[i] &
        !is.na(d$cohort) &
        str_detect(tolower(d$cohort), fixed(tolower(SCOPE_EXCLUSIONS$cohort_pattern[i])))
      if (!any(hit)) next
      d$out_of_scope <- d$out_of_scope | hit
      log_line(dom, "C20", SCOPE_EXCLUSIONS$study_id[i], "out_of_scope", "FALSE", "TRUE",
               SCOPE_EXCLUSIONS$rationale[i])
    }
  }

  d$window_class <- if (identical(dom, "early")) classify_window(d$followup_window) else NA_character_
  d$window_excluded <- rep(FALSE, nrow(d))
  if (identical(dom, "early") && isTRUE(CFG$apply_C19_window)) {
    hit <- d$window_class %in% c("admission_bounded", "zero_or_blank", "corrupted_formula")
    if (any(hit)) {
      d$window_excluded <- hit
      for (s in unique(d$study_id[hit])) {
        log_line(dom, "C19", s, "window_excluded", "FALSE", "TRUE",
                 sprintf("Ascertainment window recorded as '%s', which cannot be a seven-day early-seizure window. Applied uniformly to every arm with this defect, which is what v1.3 did not do.",
                         paste(unique(d$followup_window[hit & d$study_id == s]), collapse = " / ")))
      }
    }
  }

  areg <- ASCERTAINMENT_REGISTRY[ASCERTAINMENT_REGISTRY$domain == dom, , drop = FALSE]
  if (nrow(areg) > 0) {
    for (i in seq_len(nrow(areg))) {
      hit <- d$study_id == areg$study_id[i]
      if (!any(hit)) next
      old <- paste(sort(unique(d$ascertainment_group[hit])), collapse = " + ")
      if (identical(old, areg$new_group[i])) next
      d$ascertainment_group[hit] <- areg$new_group[i]
      log_line(dom, areg$correction[i], areg$study_id[i], "ascertainment_group",
               old, areg$new_group[i], areg$rationale[i])
    }
  }

  if (identical(dom, "early") && isTRUE(CFG$apply_C13)) {
    idx <- which(d$study_id == "Bahey2024" & d$node == "PHT")
    if (length(idx) == 1) {
      old <- sprintf("%g/%g", d$events[idx], d$total[idx])
      d$events[idx] <- 9
      d$total[idx]  <- 173
      if (!all(is.na(d$nonevents))) d$nonevents[idx] <- 164
      log_line(dom, "C13", "Bahey2024", "node:PHT", old, "9/173",
               "Figure 1 of the source: 173 patients received phenytoin alone and 9 developed an early seizure. Set CFG$apply_C13 = FALSE to report the published 13/183 instead.")
    }
  }

  check_event_identity(d, dom, "post-correction")
  d
}

ROB_OUTCOME_MAP <- c(early = "early_seizure", late = "late_seizure",
                     mort = "mortality",      ae = "adverse_event",
                     func = "function",       los = "los",
                     neuro = "neurobehavior")

ROB_VOCAB <- list("RoB 2"    = c("Low", "Some concerns", "High"),
                  "ROBINS-I" = c("Low", "Moderate", "Serious", "Critical", "No information"))

.ROBM <- new.env(parent = emptyenv())
.ROBM$tbl <- NULL

load_rob_master <- function() {
  if (!isTRUE(CFG$use_rob_master)) {
    note("rob_master disabled by CFG$use_rob_master. Falling back to the workbook columns.")
    return(invisible(NULL))
  }
  path <- file.path(CFG$in_dir, CFG$rob_master_file)
  if (!file.exists(path)) {
    note("rob_master not found at %s. Falling back to the workbook columns.", path)
    return(invisible(NULL))
  }
  sheets <- readxl::excel_sheets(path)
  sh <- if ("rob_long" %in% sheets) "rob_long" else sheets[1]
  r <- readxl::read_excel(path, sheet = sh, .name_repair = "minimal")
  names(r) <- trimws(names(r))

  need <- c("study_id", "outcome", "tool_required", "overall_rob")
  miss <- setdiff(need, names(r))
  if (length(miss) > 0) {
    fail("rob_master sheet '%s' is missing required column(s): %s. Expected a long format with one row per study per outcome.",
         sh, paste(miss, collapse = ", "))
  }

  r <- r %>%
    transmute(study_id = trimws(as.character(study_id)),
              outcome  = trimws(as.character(outcome)),
              tool     = trimws(as.character(tool_required)),
              overall  = trimws(as.character(overall_rob)),
              d1 = if ("d1" %in% names(r)) trimws(as.character(d1)) else NA_character_,
              d2 = if ("d2" %in% names(r)) trimws(as.character(d2)) else NA_character_,
              d3 = if ("d3" %in% names(r)) trimws(as.character(d3)) else NA_character_,
              d4 = if ("d4" %in% names(r)) trimws(as.character(d4)) else NA_character_,
              d5 = if ("d5" %in% names(r)) trimws(as.character(d5)) else NA_character_,
              d6 = if ("d6" %in% names(r)) trimws(as.character(d6)) else NA_character_,
              d7 = if ("d7" %in% names(r)) trimws(as.character(d7)) else NA_character_)

  blank <- function(x) is.na(x) | x %in% c("", "NA", "n/a", "NaN")
  r$overall[blank(r$overall)] <- NA_character_
  r$tool[blank(r$tool)] <- NA_character_

  r$judgment_ok <- mapply(function(tl, ov) {
    if (is.na(tl) || is.na(ov)) return(FALSE)
    v <- ROB_VOCAB[[tl]]
    !is.null(v) && ov %in% v
  }, r$tool, r$overall, USE.NAMES = FALSE)

  dup <- r %>% count(study_id, outcome) %>% filter(n > 1)
  if (nrow(dup) > 0) {
    fail("rob_master has %d duplicated study-outcome key(s), for example %s / %s. One judgment per study per outcome.",
         nrow(dup), dup$study_id[1], dup$outcome[1])
  }

  .ROBM$tbl <- r
  note("rob_master loaded from sheet '%s': %d study-outcome rows, %d with a complete judgment",
       sh, nrow(r), sum(r$judgment_ok))
  invisible(r)
}

attach_rob_master <- function(d, dom) {
  r <- .ROBM$tbl
  if (is.null(r)) return(d)
  key <- unname(ROB_OUTCOME_MAP[dom])
  sub <- r[r$outcome == key & r$judgment_ok, , drop = FALSE]
  if (nrow(sub) == 0) {
    note("[%s] rob_master holds no completed judgment for this outcome", dom)
    return(d)
  }
  idx <- match(d$study_id, sub$study_id)
  hit <- !is.na(idx)
  if (!any(hit)) return(d)

  old_tool <- d$rob_tool
  old_ov   <- d$overall_rob
  d$rob_tool[hit]    <- sub$tool[idx[hit]]
  d$overall_rob[hit] <- sub$overall[idx[hit]]

  changed <- hit & (!identical(old_tool, d$rob_tool) | !identical(old_ov, d$overall_rob))
  for (st in unique(d$study_id[hit])) {
    i <- which(d$study_id == st)[1]
    if (identical(old_tool[i], d$rob_tool[i]) && identical(old_ov[i], d$overall_rob[i])) next
    log_line(dom, "C22", st, "risk_of_bias",
             sprintf("%s / %s", old_tool[i] %||% "NA", old_ov[i] %||% "NA"),
             sprintf("%s / %s", d$rob_tool[i], d$overall_rob[i]),
             "Overridden from rob_master.xlsx, which is the single source of truth for risk of bias. The workbook value was carried from a per-outcome extraction that used an inconsistent tool.")
  }
  note("[%s] rob_master applied to %d of %d studies",
       dom, n_distinct(d$study_id[hit]), n_distinct(d$study_id))
  d
}

gate_rob_coverage <- function(a, dom) {
  r <- .ROBM$tbl
  key <- unname(ROB_OUTCOME_MAP[dom])
  studies <- sort(unique(a$study_id))
  if (is.null(r)) {
    det <- data.frame(study_id = "-", item = "rob_master not loaded",
                      detail = "risk of bias is being read from the extraction workbooks, which disagree across outcomes. Supply rob_master.xlsx before Phase 7.",
                      stringsAsFactors = FALSE)
    return(gate_report("rob_coverage", CFG$gate_rob_coverage, dom, det))
  }
  sub <- r[r$outcome == key, , drop = FALSE]
  done <- sub$study_id[sub$judgment_ok]
  present <- sub$study_id
  det <- data.frame(
    study_id = setdiff(studies, done),
    stringsAsFactors = FALSE)
  if (nrow(det) == 0) return(gate_report("rob_coverage", CFG$gate_rob_coverage, dom, NULL))
  det$item <- ifelse(det$study_id %in% present, "row exists, judgment incomplete", "no row in rob_master")
  det$detail <- sprintf("study contributes to the fitted %s network. PRISMA-NMA requires a risk-of-bias judgment for every study in a synthesis.", key)
  gate_report("rob_coverage", CFG$gate_rob_coverage, dom, det)
}

gate_duplicate_keys <- function(d, dom) {
  dup <- d %>%
    count(study_unit, arm_id, name = "n_rows") %>%
    filter(n_rows > 1) %>%
    transmute(study_id = study_unit,
              item = arm_id,
              detail = sprintf("arm key appears %d times within one study unit", n_rows))
  gate_report("duplicate_arm_key", CFG$gate_duplicate_keys, dom, as.data.frame(dup))
}

ROB_EXPECTED <- list(
  RCT = list(tool = "RoB 2",     judgments = c("Low", "Some concerns", "High")),
  NRS = list(tool = "ROBINS-I",  judgments = c("Low", "Moderate", "Serious", "Critical", "No information"))
)

gate_rob <- function(d, dom) {
  s <- d %>% distinct(study_id, design_binary, rob_tool, overall_rob)
  out <- list()
  for (i in seq_len(nrow(s))) {
    des <- s$design_binary[i]
    if (is.na(des) || !des %in% names(ROB_EXPECTED)) next
    exp <- ROB_EXPECTED[[des]]
    tool <- s$rob_tool[i]; judg <- s$overall_rob[i]
    probs <- character(0)
    if (is.na(tool) || !identical(trimws(tool), exp$tool)) {
      probs <- c(probs, sprintf("tool is '%s', expected '%s' for a %s", tool %||% "NA", exp$tool, des))
    }
    if (is.na(judg)) {
      probs <- c(probs, "no overall judgment")
    } else if (nchar(judg) > 30) {
      probs <- c(probs, "free text found in the overall_rob column")
    } else if (!trimws(judg) %in% exp$judgments) {
      probs <- c(probs, sprintf("judgment '%s' is not in the %s vocabulary", judg, exp$tool))
    }
    if (length(probs) > 0) {
      out[[length(out) + 1L]] <- data.frame(
        study_id = s$study_id[i], item = des,
        detail = paste(probs, collapse = "; "), stringsAsFactors = FALSE)
    }
  }
  det <- if (length(out) == 0) NULL else do.call(rbind, out)
  gate_report("risk_of_bias", CFG$gate_rob, dom, det)
}

gate_identifiers <- function(d, dom) {
  s <- d %>%
    group_by(study_id) %>%
    summarise(has_pmid = any(!is.na(pmid) & nzchar(pmid) & pmid != "NR" & pmid != "PMID"),
              has_doi  = any(!is.na(doi)  & nzchar(doi)  & doi  != "NR"),
              n_pmid = n_distinct(pmid[!is.na(pmid) & nzchar(pmid) & pmid != "NR"]),
              n_doi  = n_distinct(doi[!is.na(doi) & nzchar(doi) & doi != "NR"]),
              .groups = "drop")
  det <- s %>%
    filter(!has_pmid | !has_doi | n_pmid > 1 | n_doi > 1) %>%
    transmute(study_id,
              item = case_when(
                n_pmid > 1 ~ "more than one PMID for one study",
                n_doi  > 1 ~ "more than one DOI for one study",
                !has_pmid & !has_doi ~ "no PMID and no DOI",
                !has_pmid ~ "no PMID",
                TRUE ~ "no DOI"),
              detail = "one study must have one identity. Reconcile before the reference list is built.")
  gate_report("identifiers", CFG$gate_identifiers, dom, as.data.frame(det))
}

gate_ascertainment <- function(d, dom) {
  if (all(is.na(d$ascertainment_group))) return(invisible(TRUE))
  det <- d %>%
    filter(!is.na(ascertainment_group), nzchar(ascertainment_group)) %>%
    group_by(study_id) %>%
    summarise(k = n_distinct(ascertainment_group),
              groups = paste(sort(unique(ascertainment_group)), collapse = " + "),
              .groups = "drop") %>%
    filter(k > 1) %>%
    transmute(study_id, item = groups,
              detail = "arms of one study carry different ascertainment groups, so the study is silently dropped from every Table 4 stratum.")
  gate_report("ascertainment_consistency", CFG$gate_ascertainment, dom, as.data.frame(det))
}

gate_window <- function(d, dom) {
  if (!identical(dom, "early")) return(invisible(TRUE))
  det <- d %>%
    filter(!window_class %in% c("within_7d", "extended_7_to_10d")) %>%
    group_by(study_id) %>%
    summarise(item = paste(sort(unique(window_class)), collapse = " + "),
              raw = paste(sort(unique(followup_window)), collapse = " | "),
              .groups = "drop") %>%
    transmute(study_id, item,
              detail = sprintf("recorded window '%s'. In v1.3 Haque2021 was quarantined for this and Bhullar2014 was not. Set CFG$apply_C19_window = TRUE to apply the rule uniformly. Measured impact of dropping Bhullar2014 from the v1.3 leave-one-out: LEV vs NoTx 0.615 to 0.608.", raw))
  gate_report("ascertainment_window", CFG$gate_window, dom, as.data.frame(det))
}

gate_eligibility <- function(d, dom) {
  if (all(is.na(d$eligible_flag))) return(invisible(TRUE))
  vals <- unique(trimws(d$eligible_flag[!is.na(d$eligible_flag) & nzchar(d$eligible_flag)]))
  det <- NULL
  if (length(vals) > 1) {
    det <- data.frame(
      study_id = "-", item = paste(vals, collapse = " / "),
      detail = "Eligible_for_NMA uses more than one spelling for the same judgment. Normalise to a single controlled value.",
      stringsAsFactors = FALSE)
  }
  disagree <- d %>%
    filter(!is.na(eligible_flag), nzchar(eligible_flag)) %>%
    mutate(elig_yes = tolower(trimws(eligible_flag)) %in% c("yes", "eligible")) %>%
    filter(!elig_yes) %>%
    transmute(study_id, item = eligible_flag,
              detail = "extractor marked this arm not eligible for the network. Confirm the pipeline agrees.")
  det <- rbind(det, as.data.frame(disagree))
  gate_report("eligibility_flag", CFG$gate_eligibility, dom, det)
}

gate_cross_domain_identity <- function(all_t1) {
  key <- all_t1 %>% filter(!is.na(events)) %>% distinct(domain, study_id, node, events, total)
  wide <- key %>%
    filter(domain %in% c("early", "mort")) %>%
    pivot_wider(names_from = domain, values_from = c(events, total),
                values_fn = function(x) x[1])
  if (!all(c("events_early", "events_mort") %in% names(wide))) return(invisible(TRUE))
  allow <- QC_EXCEPTIONS$study
  det <- wide %>%
    filter(!is.na(events_early), !is.na(events_mort),
           events_early == events_mort, !study_id %in% allow) %>%
    transmute(study_id, item = node,
              detail = sprintf("early seizure events and mortality events are both %g for this node.", events_early))
  gate_report("cross_domain_identity", CFG$gate_cross_domain, "all", as.data.frame(det))
}

split_sets <- function(d, node_set = CFG$core_nodes, population = "adult_mixed") {
  is_ped <- !is.na(d$population) & tolower(d$population) == "pediatric"
  excl <- if (identical(population, "pediatric")) !is_ped else is_ped
  pop_reason <- if (identical(population, "pediatric")) {
    "adult or mixed, outside the paediatric set"
  } else {
    "paediatric, excluded from the adult network"
  }

  d$pop_excluded <- excl
  d$timepoint_ok <- tolower(d$primary_timepoint) %in% "yes"
  if (!"out_of_scope" %in% names(d))     d$out_of_scope <- FALSE
  if (!"window_excluded" %in% names(d))  d$window_excluded <- FALSE

  d <- d %>%
    mutate(
      analysable =
        !is.na(events) & !is.na(total) & total > 0 & events <= total &
        node %in% node_set & !noncomparative & !pending_verification &
        !pop_excluded & timepoint_ok & !out_of_scope & !window_excluded,
      quarantine_reason = case_when(
        out_of_scope                         ~ "cohort outside the review question",
        pop_excluded                         ~ pop_reason,
        pending_verification                 ~ "pending source verification",
        window_excluded                      ~ "ascertainment window not compatible with early seizure",
        !timepoint_ok                        ~ "secondary timepoint",
        noncomparative                       ~ "non-comparative study",
        node == "MIXED_ASM"                  ~ "multi-agent arm, outside node set",
        node == "COMBO"                      ~ "combination arm, outside node set",
        node == "UNRESOLVED"                 ~ "node could not be resolved",
        !node %in% node_set                  ~ paste0("non-core node: ", node),
        is.na(events)                        ~ "events not reported",
        is.na(total) | total == 0            ~ "denominator not reported",
        events > total                       ~ "events exceed denominator",
        TRUE                                 ~ NA_character_
      )
    )

  if (any(d$node == "UNRESOLVED")) {
    fail("unresolved node labels: %s",
         paste(unique(d$drug_node_raw[d$node == "UNRESOLVED"]), collapse = " | "))
  }
  list(table1 = d, analysis = filter(d, analysable))
}

collapse_duplicate_nodes <- function(a, dom) {
  a <- as.data.frame(a)
  if (nrow(a) == 0) return(a)

  dup <- a %>% count(study_unit, node, name = "n_arms") %>% filter(n_arms > 1)
  if (nrow(dup) == 0) return(a)

  unreg <- dup %>%
    anti_join(COLLAPSE_REGISTRY, by = c("study_unit" = "study", "node" = "node"))
  if (nrow(unreg) > 0) {
    fail(paste0("[%s] unregistered within-study node duplication: %s. ",
                "Register it in COLLAPSE_REGISTRY, add the study to PENDING_VERIFICATION, ",
                "or fix the extraction. Do not edit the workbook."),
         dom, paste(paste(unreg$study_unit, unreg$node, sep = "/"), collapse = ", "))
  }

  keys <- dup %>% select(study_unit, node)
  out <- a
  for (i in seq_len(nrow(keys))) {
    su <- keys$study_unit[i]; nd <- keys$node[i]
    sel <- which(out$study_unit == su & out$node == nd)
    if (length(sel) < 2) next
    reg <- COLLAPSE_REGISTRY[COLLAPSE_REGISTRY$study == su & COLLAPSE_REGISTRY$node == nd, ]
    old <- paste0(out$events[sel], "/", out$total[sel], collapse = " + ")
    first <- sel[1]
    out$arm_id[first] <- paste0("collapsed[", paste(out$arm_id[sel], collapse = " + "), "]")
    out$events[first] <- sum(out$events[sel], na.rm = TRUE)
    out$total[first]  <- sum(out$total[sel],  na.rm = TRUE)
    if ("nonevents" %in% names(out)) {
      out$nonevents[first] <- if (all(is.na(out$nonevents[sel]))) NA_real_ else sum(out$nonevents[sel], na.rm = TRUE)
    }
    log_line(dom, reg$correction[1], su, paste0("node:", nd), old,
             paste0(out$events[first], "/", out$total[first]),
             sprintf("%d arms collapsed. %s", length(sel), reg$rationale[1]))
    out <- out[-sel[-1], , drop = FALSE]
  }
  as.data.frame(out)
}

validate <- function(a, dom) {
  a <- as.data.frame(a)
  if (nrow(a) == 0) fail("[%s] analysis set is empty before validation", dom)

  dup <- a %>% count(study_unit, node) %>% filter(n > 1)
  if (nrow(dup) > 0) {
    fail("[%s] duplicated node within a study after canonicalisation: %s",
         dom, paste(dup$study_unit, dup$node, collapse = "; "))
  }

  narm <- a %>% count(study_unit) %>% filter(n < 2)
  if (nrow(narm) > 0) {
    note("[%s] dropping %d single-arm studies: %s", dom, nrow(narm),
         paste(narm$study_unit, collapse = ", "))
  }
  a <- filter(a, !study_unit %in% narm$study_unit)
  if (nrow(a) == 0) fail("[%s] no study contributes two arms", dom)

  des <- a %>% group_by(study_unit) %>%
    summarise(k = n_distinct(design_binary), .groups = "drop") %>% filter(k > 1)
  allowed <- QC_EXCEPTIONS$study[QC_EXCEPTIONS$domain == dom]
  unexpected <- setdiff(des$study_unit, allowed)
  if (length(unexpected) > 0) {
    fail("[%s] study carries two design labels without a registered exception: %s",
         dom, paste(unexpected, collapse = ", "))
  }

  zz <- a %>% group_by(study_unit) %>%
    summarise(all_zero = all(events == 0), .groups = "drop") %>% filter(all_zero)
  if (nrow(zz) > 0) {
    note("[%s] %d double-zero studies excluded before model fitting: %s",
         dom, nrow(zz), paste(zz$study_unit, collapse = ", "))
    a <- a %>% filter(!study_unit %in% zz$study_unit)
  }
  attr(a, "zero_audit") <- zz
  attr(a, "singletons") <- narm

  if (nrow(a) == 0) fail("[%s] no studies remain after exclusion of double-zero studies", dom)
  a
}

check_connected <- function(a, dom) {
  edges <- a %>% group_by(study_unit) %>% filter(n_distinct(node) >= 2) %>%
    summarise(nodes = list(sort(unique(node))), .groups = "drop")
  if (nrow(edges) == 0) fail("[%s] no study contributes a contrast", dom)

  nodes <- sort(unique(unlist(edges$nodes)))
  if (length(nodes) < 2) fail("[%s] fewer than two nodes in the network", dom)

  adj <- matrix(FALSE, length(nodes), length(nodes), dimnames = list(nodes, nodes))
  for (nn in edges$nodes) {
    for (p in combn(nn, 2, simplify = FALSE)) {
      adj[p[1], p[2]] <- TRUE; adj[p[2], p[1]] <- TRUE
    }
  }
  seen <- nodes[1]; frontier <- nodes[1]
  while (length(frontier) > 0) {
    nb <- nodes[apply(adj[frontier, , drop = FALSE], 2, any)]
    new <- setdiff(nb, seen); seen <- c(seen, new); frontier <- new
  }
  if (length(seen) < length(nodes)) {
    fail("[%s] network is disconnected. Reachable: %s", dom, paste(seen, collapse = ", "))
  }
  note("[%s] network connected across %d nodes", dom, length(nodes))
  invisible(TRUE)
}

fit_network <- function(a, dom) {
  a <- as.data.frame(a)

  eligible <- a %>% group_by(study_unit) %>%
    filter(n_distinct(node) >= 2, !all(events == 0), !all(events == total)) %>% ungroup()
  if (nrow(eligible) == 0) fail("[%s] no analyzable study remains after zero-event filtering", dom)

  zero_arm_audit <- eligible %>% group_by(study_unit) %>%
    summarise(n_arms = n(), n_nodes = n_distinct(node),
              zero_event_arms = sum(events == 0),
              zero_event_nodes = paste(node[events == 0], collapse = " + "),
              all_zero = all(events == 0), all_event = all(events == total),
              .groups = "drop") %>%
    filter(zero_event_arms > 0)

  p <- pairwise(treat = node, event = events, n = total,
                studlab = study_unit, data = eligible, sm = CFG$sm)
  p <- as.data.frame(p)
  if (nrow(p) == 0) fail("[%s] pairwise() returned zero comparisons", dom)

  dropped <- setdiff(unique(eligible$study_unit), unique(p$studlab))

  m <- try(netmetabin(event1 = p$event1, n1 = p$n1, event2 = p$event2, n2 = p$n2,
                      treat1 = p$treat1, treat2 = p$treat2, studlab = p$studlab,
                      data = p, sm = CFG$sm, method = CFG$method,
                      reference.group = CFG$reference, common = TRUE, random = FALSE),
           silent = TRUE)
  if (inherits(m, "try-error")) fail("[%s] netmetabin failed: %s", dom, as.character(m))
  if (is.null(m$TE.common)) fail("[%s] netmetabin returned no common-effect matrix", dom)

  het <- try(netmeta(TE = p$TE, seTE = p$seTE, treat1 = p$treat1, treat2 = p$treat2,
                     studlab = p$studlab, data = p, sm = CFG$sm,
                     reference.group = CFG$reference, common = TRUE, random = TRUE),
             silent = TRUE)

  list(pairwise = p, model = m, het = het,
       k_mh = m$k %||% NA_integer_,
       k_iv = if (inherits(het, "try-error")) NA_integer_ else (het$k %||% NA_integer_),
       zero_arm_audit = zero_arm_audit, pairwise_dropped_studies = dropped)
}

.contrast_rows <- function(TE, LO, HI, PV, dom, label, spec, model_tag, method_tag,
                           k, ntrt, tau2, I2, role,
                           PLO = NULL, PHI = NULL) {
  if (is.null(TE) || is.null(rownames(TE))) return(NULL)
  trts <- rownames(TE)
  if (length(trts) < 2) return(NULL)
  pr <- t(combn(trts, 2))
  g <- function(M, i, j) if (is.null(M)) NA_real_ else M[i, j]
  tibble(
    outcome    = dom,
    spec       = spec,
    analysis   = label,
    model      = model_tag,
    method     = method_tag,
    role       = role,
    treat1     = pr[, 1],
    treat2     = pr[, 2],
    comparison = paste(pr[, 1], "vs", pr[, 2]),
    is_vs_reference = pr[, 1] == CFG$reference | pr[, 2] == CFG$reference,
    OR = exp(mapply(function(i, j) g(TE, i, j), pr[, 1], pr[, 2], USE.NAMES = FALSE)),
    lo = exp(mapply(function(i, j) g(LO, i, j), pr[, 1], pr[, 2], USE.NAMES = FALSE)),
    hi = exp(mapply(function(i, j) g(HI, i, j), pr[, 1], pr[, 2], USE.NAMES = FALSE)),
    pi_lo = exp(mapply(function(i, j) g(PLO, i, j), pr[, 1], pr[, 2], USE.NAMES = FALSE)),
    pi_hi = exp(mapply(function(i, j) g(PHI, i, j), pr[, 1], pr[, 2], USE.NAMES = FALSE)),
    p_value = mapply(function(i, j) g(PV, i, j), pr[, 1], pr[, 2], USE.NAMES = FALSE),
    tau2 = tau2, I2 = I2, k_studies = k, n_treatments = ntrt
  )
}

extract_estimates <- function(fit, dom, label = "primary", spec = "P3_pooled") {
  m <- fit$model
  ref <- CFG$reference
  if (!ref %in% rownames(m$TE.common)) fail("[%s] reference '%s' absent from the fit", dom, ref)
  self <- exp(m$TE.common[ref, ref])
  if (!isTRUE(all.equal(self, 1, tolerance = 1e-8))) {
    fail("[%s] reference against itself is %.6f, expected 1. Extraction is misindexed.", dom, self)
  }

  is_stratum <- spec %in% c("P1_randomised", "P2_nonrandomised")
  role_mh <- if (is_stratum) "primary_stratum" else "sensitivity"
  role_iv <- if (is_stratum) "companion_PI"    else "sensitivity"

  rows <- list()
  rows[[1]] <- .contrast_rows(
    m$TE.common, m$lower.common, m$upper.common,
    if (!is.null(m$pval.common)) m$pval.common else NULL,
    dom, label, spec, "common_MH", CFG$method, m$k, m$n, NA_real_, NA_real_,
    role = role_mh)

  h <- fit$het
  if (!inherits(h, "try-error") && !is.null(h$TE.random)) {
    rows[[2]] <- .contrast_rows(
      h$TE.random, h$lower.random, h$upper.random,
      if (!is.null(h$pval.random)) h$pval.random else NULL,
      dom, label, spec, "random_IV", "Inverse variance",
      h$k, h$n,
      if (!is.null(h$tau2)) h$tau2 else NA_real_,
      if (!is.null(h$I2)) h$I2 else NA_real_,
      role = role_iv,
      PLO = if (!is.null(h$lower.predict)) h$lower.predict else NULL,
      PHI = if (!is.null(h$upper.predict)) h$upper.predict else NULL)
  }
  bind_rows(rows)
}

.iv_pool <- function(TE, seTE) {
  w <- 1 / (seTE^2)
  ok <- is.finite(w) & is.finite(TE)
  if (!any(ok)) return(c(NA_real_, NA_real_, 0))
  w <- w[ok]; TE <- TE[ok]
  m <- sum(w * TE) / sum(w)
  c(m, 1 / sqrt(sum(w)), length(TE))
}

run_nodesplit <- function(fit, dom, spec = "P3_pooled") {
  p <- fit$pairwise
  trts <- sort(unique(c(p$treat1, p$treat2)))
  if (length(trts) < 3) {
    note("[%s/%s] node-split needs at least three nodes", dom, spec)
    return(NULL)
  }
  n_multi <- p %>% count(studlab) %>% filter(n > 1) %>% nrow()
  pr <- t(combn(trts, 2))
  out <- list()

  for (r in seq_len(nrow(pr))) {
    x <- pr[r, 1]; y <- pr[r, 2]
    is_dir <- (p$treat1 == x & p$treat2 == y) | (p$treat1 == y & p$treat2 == x)
    if (!any(is_dir)) next

    te <- ifelse(p$treat1[is_dir] == x, p$TE[is_dir], -p$TE[is_dir])
    dpool <- .iv_pool(te, p$seTE[is_dir])

    rest <- p[!p$studlab %in% unique(p$studlab[is_dir]), , drop = FALSE]
    ind_te <- NA_real_; ind_se <- NA_real_
    if (nrow(rest) > 0 && length(unique(c(rest$treat1, rest$treat2))) >= length(trts)) {
      f2 <- try(netmeta(TE = rest$TE, seTE = rest$seTE,
                        treat1 = rest$treat1, treat2 = rest$treat2,
                        studlab = rest$studlab, data = rest, sm = CFG$sm,
                        reference.group = CFG$reference, common = TRUE, random = FALSE),
                silent = TRUE)
      if (!inherits(f2, "try-error") && !is.null(f2$TE.common) &&
          all(c(x, y) %in% rownames(f2$TE.common))) {
        ind_te <- f2$TE.common[x, y]
        ind_se <- (f2$upper.common[x, y] - f2$lower.common[x, y]) / (2 * 1.959964)
      }
    }

    diff <- dpool[1] - ind_te
    sed  <- sqrt(dpool[2]^2 + ind_se^2)
    z    <- diff / sed

    out[[length(out) + 1L]] <- tibble(
      outcome = dom, spec = spec, comparison = paste(x, "vs", y),
      k_direct = dpool[3],
      direct_OR = exp(dpool[1]),
      direct_lo = exp(dpool[1] - 1.959964 * dpool[2]),
      direct_hi = exp(dpool[1] + 1.959964 * dpool[2]),
      indirect_OR = exp(ind_te),
      indirect_lo = exp(ind_te - 1.959964 * ind_se),
      indirect_hi = exp(ind_te + 1.959964 * ind_se),
      ratio_direct_over_indirect = exp(diff),
      p_inconsistency = 2 * stats::pnorm(-abs(z)),
      n_multiarm_studies = n_multi,
      caveat = if (n_multi > 0) "network contains a multi-arm study. This node-split treats its contrasts as independent, which slightly overstates precision. Cross-check against the native netsplit sheet." else NA_character_,
      source_model = "self-contained IV node-split"
    )
  }
  if (length(out) == 0) return(NULL)
  bind_rows(out)
}

run_netsplit_native <- function(fit, dom, spec = "P3_pooled") {
  ns <- try(netsplit(fit$model), silent = TRUE)
  src <- "netmetabin_MH"
  if (inherits(ns, "try-error")) {
    if (inherits(fit$het, "try-error")) return(NULL)
    ns <- try(netsplit(fit$het), silent = TRUE)
    src <- "netmeta_IV"
    if (inherits(ns, "try-error")) return(NULL)
  }
  pick <- function(nms) { for (n in nms) if (!is.null(ns[[n]])) return(ns[[n]]); NULL }
  cmp <- pick(c("compare.common", "compare.fixed", "common", "fixed"))
  dir <- pick(c("direct.common", "direct.fixed"))
  ind <- pick(c("indirect.common", "indirect.fixed"))
  if (is.null(cmp) || is.null(cmp$TE)) return(NULL)

  lab <- if (!is.null(cmp$comparison)) cmp$comparison else
    if (!is.null(ns$comparison)) ns$comparison else rep(NA_character_, length(cmp$TE))
  n <- length(cmp$TE)
  take <- function(v) if (is.null(v) || length(v) < n) rep(NA_real_, n) else v[seq_len(n)]

  tibble(outcome = dom, spec = spec, source_model = src,
         comparison = as.character(lab)[seq_len(n)],
         direct_OR = exp(take(dir$TE)), indirect_OR = exp(take(ind$TE)),
         diff_logOR = cmp$TE[seq_len(n)], p_inconsistency = take(cmp$p))
}

run_loo <- function(a, dom, spec = "P3_pooled") {
  studies <- a %>% group_by(study_unit) %>% filter(n_distinct(node) >= 2) %>%
    pull(study_unit) %>% unique()
  if (length(studies) < 4) {
    note("[%s/%s] LOO skipped, only %d studies", dom, spec, length(studies))
    return(NULL)
  }
  map_dfr(studies, function(s) {
    sub <- a %>% filter(study_unit != s) %>%
      group_by(study_unit) %>% filter(n_distinct(node) >= 2) %>% ungroup()
    blank <- tibble(outcome = dom, spec = spec, omitted = s, comparison = NA_character_,
                    OR = NA_real_, lo = NA_real_, hi = NA_real_)
    if (nrow(sub) == 0) return(mutate(blank, note = "no studies remain"))
    ok <- try(check_connected(sub, paste0(dom, "/LOO/", s)), silent = TRUE)
    if (inherits(ok, "try-error")) return(mutate(blank, note = "network disconnects without this study"))
    f <- try(fit_network(sub, dom), silent = TRUE)
    if (inherits(f, "try-error")) return(mutate(blank, note = "fit failed"))
    e <- try(extract_estimates(f, dom, paste0("LOO_drop_", s), spec), silent = TRUE)
    if (inherits(e, "try-error")) return(mutate(blank, note = "extraction failed"))
    keep <- CFG$primary_model
    e %>% filter(model == keep) %>%
      transmute(outcome, spec, omitted = s, comparison, OR, lo, hi, note = NA_character_)
  })
}

.fit_subset <- function(sub, dom, label, spec) {
  sub <- sub %>% group_by(study_unit) %>% filter(n_distinct(node) >= 2) %>% ungroup()
  k <- n_distinct(sub$study_unit)
  if (k < CFG$min_studies_network) {
    note("[%s] %s skipped, only %d studies (below CFG$min_studies_network = %d)",
         dom, label, k, CFG$min_studies_network)
    return(NULL)
  }
  ok <- try(check_connected(sub, paste0(dom, "/", label)), silent = TRUE)
  if (inherits(ok, "try-error")) { note("[%s] %s skipped, network disconnected", dom, label); return(NULL) }
  f <- try(fit_network(sub, dom), silent = TRUE)
  if (inherits(f, "try-error")) { note("[%s] %s skipped, fit failed", dom, label); return(NULL) }
  e <- try(extract_estimates(f, dom, label, spec), silent = TRUE)
  if (inherits(e, "try-error")) return(NULL)
  attr(e, "fit") <- f
  e
}

run_specifications <- function(a, dom) {
  out <- list(); fits <- list()

  e1 <- .fit_subset(filter(a, design_binary == "RCT"), dom,
                    "P1_randomised_only", "P1_randomised")
  if (!is.null(e1)) { out$P1 <- e1; fits$P1 <- attr(e1, "fit") }

  e2 <- .fit_subset(filter(a, design_binary == "NRS"), dom,
                    "P2_nonrandomised_only", "P2_nonrandomised")
  if (!is.null(e2)) { out$P2 <- e2; fits$P2 <- attr(e2, "fit") }

  e3 <- .fit_subset(a, dom, "P3_pooled_EXPLORATORY_do_not_quote", "P3_pooled")
  if (!is.null(e3)) { out$P3 <- e3; fits$P3 <- attr(e3, "fit") }

  list(estimates = bind_rows(out), fits = fits)
}

run_sensitivity <- function(a, dom) {
  out <- list()
  out$S1 <- .fit_subset(filter(a, tolower(population) == "adult"), dom,
                        "S1_adult_only", "S_sensitivity")
  if ("ascertainment_group" %in% names(a)) {
    icd <- unique(a$study_unit[!is.na(a$ascertainment_group) &
                                 a$ascertainment_group == "ICD-based"])
    log_line(dom, "S4", "-", "ascertainment", "-", as.character(length(icd)),
             sprintf("S4 removes %d ICD-ascertained studies: %s", length(icd),
                     if (length(icd) == 0) "none" else paste(icd, collapse = ", ")))
    if (length(icd) == 0) {
      note("[%s] S4 is identical to the pooled analysis BY CONSTRUCTION, zero ICD studies.", dom)
    } else {
      out$S4 <- .fit_subset(filter(a, !study_unit %in% icd), dom,
                            "S4_no_ICD_ascertainment", "S_sensitivity")
    }
  }
  bind_rows(out)
}

run_subgroup_table4 <- function(a, dom) {
  if (!"ascertainment_group" %in% names(a)) return(NULL)
  grps <- sort(unique(na.omit(a$ascertainment_group)))
  grps <- grps[nzchar(grps)]
  if (length(grps) == 0) return(NULL)
  map_dfr(grps, function(g) {
    sub <- filter(a, !is.na(ascertainment_group), ascertainment_group == g) %>%
      group_by(study_unit) %>% filter(n_distinct(node) >= 2) %>% ungroup()
    k <- n_distinct(sub$study_unit)
    e <- .fit_subset(sub, dom, paste0("T4_", g), "T4_subgroup")
    if (!is.null(e)) return(e)
    tibble(outcome = dom, spec = "T4_subgroup", analysis = paste0("T4_", g),
           model = NA_character_, method = NA_character_, role = "sensitivity",
           treat1 = NA_character_, treat2 = NA_character_, comparison = NA_character_,
           is_vs_reference = NA, OR = NA_real_, lo = NA_real_, hi = NA_real_,
           pi_lo = NA_real_, pi_hi = NA_real_,
           p_value = NA_real_, tau2 = NA_real_, I2 = NA_real_,
           k_studies = k, n_treatments = NA_real_)
  })
}

run_C13_sensitivity <- function(d_canon, dom) {
  if (!identical(dom, "early") || !isTRUE(CFG$apply_C13)) return(NULL)
  idx <- which(d_canon$study_id == "Bahey2024" & d_canon$node == "PHT")
  if (length(idx) != 1) return(NULL)
  d2 <- d_canon
  d2$events[idx] <- 13; d2$total[idx] <- 183
  if (!all(is.na(d2$nonevents))) d2$nonevents[idx] <- 170
  s2 <- split_sets(d2)
  a2 <- try(validate(collapse_duplicate_nodes(s2$analysis, dom), dom), silent = TRUE)
  if (inherits(a2, "try-error")) return(NULL)
  .fit_subset(a2, dom, "S7_Bahey_as_published", "S_sensitivity")
}

describe_pediatric <- function(d_canon, dom) {
  if (!isTRUE(CFG$describe_pediatric)) return(NULL)
  sets <- split_sets(d_canon, population = "pediatric")
  arms <- sets$analysis
  if (nrow(arms) == 0) {
    return(list(arms = NULL,
                audit = tibble(domain = dom, k_studies = 0L, nodes = NA_character_,
                               verdict = "no paediatric arms survive filtering")))
  }
  k <- n_distinct(arms$study_unit)
  nodes <- paste(sort(unique(arms$node)), collapse = ", ")
  audit <- tibble(
    domain = dom, k_studies = k, nodes = nodes,
    verdict = sprintf("DESCRIPTIVE ONLY. %d study/studies. No network is fitted in v1.4. In v1.3 the early paediatric fit produced LEV vs NoTx OR 7.97 from k = 2 under Mantel-Haenszel and 22.72 with I-squared 0.88 under inverse variance. Those numbers reflect confounding by indication, since the untreated paediatric arms were the mildly injured (Surtees2021 NoTx 0/123, McNamara2025 NoTx 2/430).", k))
  list(arms = arms %>%
         transmute(domain = dom, study_unit, node, design_binary,
                   events, total, event_rate = round(events / total, 4)),
       audit = audit)
}

DESCRIPTIVE_SPEC <- tibble::tribble(
  ~dom,    ~file,                      ~event_concept, ~kind,
  "ae",    "04_Adverse_Event.xlsx",    "events_ae",    "binary",
  "func",  "05_Function.xlsx",         "events_func",  "binary",
  "los",   "06_LOS.xlsx",              "los_mean",     "continuous",
  "neuro", "07_Neurobehavior.xlsx",    "events_neuro", "binary"
)

evidence_map <- function() {
  if (!isTRUE(CFG$run_evidence_map)) return(NULL)
  maps <- list(); verdicts <- list()

  for (i in seq_len(nrow(DESCRIPTIVE_SPEC))) {
    dom  <- DESCRIPTIVE_SPEC$dom[i]
    path <- file.path(CFG$in_dir, DESCRIPTIVE_SPEC$file[i])
    if (!file.exists(path)) { note("[%s] descriptive workbook not found, skipped", dom); next }

    raw <- readxl::read_excel(path, .name_repair = "minimal")
    nm <- names(raw); keep <- !(is.na(nm) | trimws(nm) == "")
    raw <- raw[, keep, drop = FALSE]; names(raw) <- trimws(names(raw))

    cn <- list(
      sid = resolve_col(raw, "study_id"),
      arm = resolve_col(raw, "arm_id"),
      nd  = resolve_col(raw, "drug_node"),
      dn  = resolve_col(raw, "drug_name"),
      coh = resolve_col(raw, "cohort", required = FALSE),
      des = resolve_col(raw, "design_binary", required = FALSE),
      tot = resolve_col(raw, "total", required = FALSE),
      totf= resolve_col(raw, "total_fallback", required = FALSE),
      ev  = resolve_col(raw, DESCRIPTIVE_SPEC$event_concept[i], required = FALSE),
      ev2 = if (identical(DESCRIPTIVE_SPEC$dom[i], "los"))
              resolve_col(raw, "los_icu_mean", required = FALSE) else NA_character_
    )
    if (is.na(cn$tot)) cn$tot <- cn$totf

    g <- function(col) if (is.na(col)) rep(NA_character_, nrow(raw)) else trimws(as.character(raw[[col]]))

    d <- tibble(
      outcome  = dom,
      study_id = g(cn$sid),
      arm_id   = g(cn$arm),
      cohort   = g(cn$coh),
      design   = g(cn$des),
      node = vapply(seq_len(nrow(raw)),
                    function(j) map_node(g(cn$dn)[j], g(cn$nd)[j], g(cn$arm)[j]),
                    character(1)),
      value = if (is.na(cn$ev)) NA_real_ else suppressWarnings(as.numeric(raw[[cn$ev]])),
      total = if (is.na(cn$tot)) NA_real_ else suppressWarnings(as.numeric(raw[[cn$tot]]))
    )
    if (!is.na(cn$ev2)) {
      alt <- suppressWarnings(as.numeric(raw[[cn$ev2]]))
      d$value <- ifelse(is.na(d$value), alt, d$value)
    }

    reg <- COHORT_SPLIT_REGISTRY$study_id[COHORT_SPLIT_REGISTRY$domain == dom]
    coh <- ifelse(is.na(d$cohort) | d$cohort == "", "Overall", d$cohort)
    n_coh <- ave(coh, d$study_id, FUN = function(x) length(unique(x)))
    do_split <- (n_coh > 1) & (d$study_id %in% reg)
    d$study_unit <- ifelse(do_split, paste(d$study_id, gsub("[^A-Za-z0-9]+", "_", coh), sep = "_"), d$study_id)

    d$usable <- !is.na(d$value) & !is.na(d$total) & d$total > 0

    per <- d %>% filter(usable, node %in% CFG$core_nodes) %>%
      group_by(study_unit) %>% summarise(n_core = n_distinct(node), .groups = "drop")
    k_net <- sum(per$n_core >= 2)

    verdicts[[dom]] <- tibble(
      outcome = dom,
      kind = DESCRIPTIVE_SPEC$kind[i],
      n_rows = nrow(d),
      n_studies = n_distinct(d$study_id),
      n_study_units = n_distinct(d$study_unit),
      usable_core_arms = sum(d$usable & d$node %in% CFG$core_nodes),
      studies_with_two_core_nodes = k_net,
      non_core_nodes_present = paste(sort(setdiff(unique(d$node[d$usable]),
                                                  c(CFG$core_nodes, "MIXED_ASM", "COMBO", "UNRESOLVED"))),
                                     collapse = ", "),
      fittable = k_net >= CFG$min_studies_network,
      verdict = if (k_net >= CFG$min_studies_network) {
        "MEETS the minimum study threshold. Review transitivity before fitting."
      } else {
        sprintf("NOT FITTABLE. %d study/studies carry two core nodes, threshold is %d. Report as an evidence gap, not as an estimate.",
                k_net, CFG$min_studies_network)
      }
    )

    maps[[dom]] <- d %>%
      count(outcome, study_unit, design, node, name = "n_arms") %>%
      arrange(outcome, study_unit, node)
  }

  list(coverage = bind_rows(maps), feasibility = bind_rows(verdicts))
}

observed_counts <- function(a, dom) {
  a <- as.data.frame(a)
  st <- unique(a$study_unit)
  rows <- list(
    tibble(outcome = dom, assertion = "studies", observed = length(st)),
    tibble(outcome = dom, assertion = "N",       observed = sum(a$total,  na.rm = TRUE)),
    tibble(outcome = dom, assertion = "events",  observed = sum(a$events, na.rm = TRUE))
  )
  nodes <- sort(unique(a$node))
  if (length(nodes) >= 2) {
    pr <- t(combn(nodes, 2))
    for (r in seq_len(nrow(pr))) {
      x <- pr[r, 1]; y <- pr[r, 2]
      k <- sum(vapply(st, function(s) all(c(x, y) %in% a$node[a$study_unit == s]), logical(1)))
      rows[[length(rows) + 1L]] <- tibble(outcome = dom,
                                          assertion = paste0("edge_", x, "_", y), observed = k)
    }
  }
  bind_rows(rows)
}

EXPECTED <- tibble::tribble(
  ~outcome, ~assertion,        ~value,  ~signed_off,
  "early",  "studies",          22,     FALSE,
  "early",  "edge_LEV_PHT",     10,     FALSE,
  "early",  "edge_NoTx_PHT",     8,     FALSE,
  "early",  "edge_LEV_NoTx",     6,     FALSE,
  "early",  "N",              6606,     FALSE,
  "early",  "events",          340,     FALSE,
  "late",   "studies",           8,     FALSE,
  "late",   "edge_LEV_PHT",      3,     FALSE,
  "late",   "edge_NoTx_PHT",     3,     FALSE,
  "late",   "edge_LEV_NoTx",     2,     FALSE,
  "late",   "N",              1071,     FALSE,
  "late",   "events",          115,     FALSE,
  "mort",   "studies",          10,     FALSE,
  "mort",   "edge_LEV_PHT",      4,     FALSE,
  "mort",   "edge_NoTx_PHT",     5,     FALSE,
  "mort",   "edge_LEV_NoTx",     1,     FALSE,
  "mort",   "N",              2809,     FALSE,
  "mort",   "events",          287,     FALSE
)

assert_gate <- function(obs) {
  g <- EXPECTED %>% left_join(obs, by = c("outcome", "assertion")) %>%
    mutate(pass = !is.na(observed) & abs(observed - value) < 1e-8)
  bad <- g %>% filter(!pass)
  if (nrow(bad) > 0) {
    note("REGRESSION GATE FAILED on %d assertion(s):", nrow(bad))
    for (i in seq_len(nrow(bad))) {
      note("  %s / %s : expected %g, observed %s", bad$outcome[i], bad$assertion[i],
           bad$value[i], ifelse(is.na(bad$observed[i]), "NA", format(bad$observed[i])))
    }
    note("v1.4 must not change the arm set. Investigate before quoting anything.")
  } else {
    note("regression gate passed on all %d assertions. The v1.4 arm set matches v1.3.", nrow(g))
  }
  if (!all(g$signed_off)) {
    note("NOTE: no EXPECTED row is signed off yet. A passing gate proves stability, not correctness.")
  }
  g
}

write_expected_template <- function(obs) {
  out <- obs %>% transmute(outcome, assertion, observed,
                           signed_off_by = "", signed_off_date = "",
                           evidence = "state the PDF or PRISMA count that confirms this")
  utils::write.csv(out, file.path(CFG$out_dir, "EXPECTED_candidate.csv"), row.names = FALSE)
  out
}

.fig <- function(name) file.path(CFG$fig_dir, name)

fig_netgraph <- function(fit, dom, tag) {
  grDevices::pdf(.fig(sprintf("fig2_netgraph_%s_%s.pdf", dom, tag)), 7, 7)
  try(netgraph(fit$model, plastic = FALSE, thickness = "number.of.studies"), silent = TRUE)
  grDevices::dev.off()
}

fig_forest <- function(fit, dom, tag) {
  if (!inherits(fit$het, "try-error")) {
    grDevices::pdf(.fig(sprintf("fig3_forest_random_IV_%s_%s.pdf", dom, tag)), 8, 5)
    try(forest(fit$het, reference.group = CFG$reference, random = TRUE, common = FALSE), silent = TRUE)
    grDevices::dev.off()
  }
  grDevices::pdf(.fig(sprintf("fig3b_forest_common_MH_%s_%s.pdf", dom, tag)), 8, 5)
  try(forest(fit$model, reference.group = CFG$reference), silent = TRUE)
  grDevices::dev.off()
}

.forest_base <- function(lab, or, lo, hi, main, path, height = NULL) {
  ok <- is.finite(or) & is.finite(lo) & is.finite(hi) & or > 0 & lo > 0 & hi > 0
  if (!any(ok)) return(invisible(FALSE))
  lab <- lab[ok]; or <- or[ok]; lo <- lo[ok]; hi <- hi[ok]
  n <- length(or)
  h <- if (is.null(height)) max(4, 0.3 * n + 2) else height
  grDevices::pdf(path, 8, h)
  op <- par(mar = c(5, 16, 4, 2))
  plot(NA, xlim = range(c(lo, hi)), ylim = c(0.5, n + 0.5), log = "x", yaxt = "n",
       xlab = "Odds ratio (log scale)", ylab = "", main = main)
  abline(v = 1, lty = 3)
  segments(lo, seq_len(n), hi, seq_len(n))
  points(or, seq_len(n), pch = 16)
  axis(2, at = seq_len(n), labels = lab, las = 1, cex.axis = 0.65)
  par(op); grDevices::dev.off()
  invisible(TRUE)
}

fig_nodesplit <- function(ns, dom) {
  if (is.null(ns) || nrow(ns) == 0) return(invisible(FALSE))
  lab <- c(paste(ns$comparison, "direct"), paste(ns$comparison, "indirect"))
  .forest_base(lab, c(ns$direct_OR, ns$indirect_OR), c(ns$direct_lo, ns$indirect_lo),
               c(ns$direct_hi, ns$indirect_hi),
               sprintf("%s: direct versus indirect evidence", dom),
               .fig(sprintf("fig4_direct_indirect_%s.pdf", dom)))
}

fig_loo <- function(loo, dom) {
  if (is.null(loo) || nrow(loo) == 0) return(invisible(FALSE))
  for (cmp in unique(na.omit(loo$comparison))) {
    d <- loo[!is.na(loo$comparison) & loo$comparison == cmp, , drop = FALSE]
    d <- d[order(d$OR), , drop = FALSE]
    .forest_base(paste("omit", d$omitted), d$OR, d$lo, d$hi,
                 sprintf("%s: %s, leave one out", dom, cmp),
                 .fig(sprintf("fig5_loo_%s_%s.pdf", dom, gsub("[^A-Za-z0-9]+", "_", cmp))))
  }
  invisible(TRUE)
}

fig_design <- function(est, dom) {
  d <- est %>%
    filter(outcome == dom, model == CFG$primary_model,
           spec %in% c("P1_randomised", "P2_nonrandomised", "P3_pooled"), !is.na(OR))
  if (nrow(d) == 0) return(invisible(FALSE))
  d <- d[order(d$comparison, d$spec), , drop = FALSE]
  .forest_base(paste(d$comparison, "|", d$spec), d$OR, d$lo, d$hi,
               sprintf("%s: randomised versus non-randomised evidence, common-effect MH", dom),
               .fig(sprintf("fig1_design_effect_%s.pdf", dom)))
}

fig_league <- function(fit, dom, tag) {
  lg <- try(netleague(fit$het, digits = 2), silent = TRUE)
  if (inherits(lg, "try-error") || is.null(lg$random)) {
    lg <- try(netleague(fit$model, digits = 2), silent = TRUE)
    if (inherits(lg, "try-error") || is.null(lg$common)) return(invisible(FALSE))
    writexl::write_xlsx(list(league = as.data.frame(lg$common)),
                        file.path(CFG$out_dir, sprintf("table3_league_%s_%s.xlsx", dom, tag)))
    return(invisible(TRUE))
  }
  writexl::write_xlsx(list(league_random = as.data.frame(lg$random)),
                      file.path(CFG$out_dir, sprintf("table3_league_%s_%s.xlsx", dom, tag)))
  invisible(TRUE)
}

.sheet <- function(x, label = "no rows in this run") {
  if (is.null(x) || !is.data.frame(x) || ncol(x) == 0) {
    return(data.frame(note = label, stringsAsFactors = FALSE))
  }
  as.data.frame(x)
}

main <- function() {
  .LOGBUF$rows <- list(); .GATE$rows <- list()
  manifest_check()
  load_rob_master()

  domains <- list(early = "events_early", late = "events_late", mort = "events_mort")

  t1_all <- list(); an_all <- list(); est_all <- list(); obs_all <- list()
  zero_all <- list(); sing_all <- list(); ns_all <- list(); nsn_all <- list()
  loo_all <- list(); ped_aud <- list(); ped_arm <- list()
  fitzero_all <- list(); fitdrop_all <- list(); kaudit_all <- list()

  for (dom in names(domains)) {
    note("---------------- %s ----------------", dom)
    init_log(dom)

    d <- import_domain(dom, FILES[[dom]], domains[[dom]])
    d <- canonicalise(d)
    d <- attach_rob_master(d, dom)
    d <- apply_corrections(d, dom)

    gate_duplicate_keys(d, dom)
    gate_rob(d, dom)
    gate_identifiers(d, dom)
    gate_ascertainment(d, dom)
    gate_window(d, dom)
    gate_eligibility(d, dom)

    sets <- split_sets(d)
    a <- collapse_duplicate_nodes(sets$analysis, dom)
    a <- validate(a, dom)
    check_connected(a, dom)
    gate_rob_coverage(a, dom)

    zero_all[[dom]] <- attr(a, "zero_audit") %||% tibble()
    sing_all[[dom]] <- attr(a, "singletons") %||% tibble()

    in_net <- unique(a$study_unit)
    t1_all[[dom]] <- sets$table1 %>%
      mutate(domain = dom, arm_survives_filter = analysable,
             study_enters_network = study_unit %in% in_net)
    an_all[[dom]] <- a
    obs_all[[dom]] <- observed_counts(a, dom)

    specs <- run_specifications(a, dom)

    est_all[[dom]] <- bind_rows(
      specs$estimates,
      run_sensitivity(a, dom),
      run_subgroup_table4(a, dom),
      run_C13_sensitivity(d, dom)
    )

    fit_pool <- specs$fits$P3
    if (!is.null(fit_pool)) {
      ns_all[[dom]]  <- run_nodesplit(fit_pool, dom, "P3_pooled")
      nsn_all[[dom]] <- run_netsplit_native(fit_pool, dom, "P3_pooled")
      fitzero_all[[dom]] <- if (nrow(fit_pool$zero_arm_audit) > 0) mutate(fit_pool$zero_arm_audit, domain = dom) else tibble()
      fitdrop_all[[dom]] <- if (length(fit_pool$pairwise_dropped_studies) > 0) {
        tibble(domain = dom, study_unit = fit_pool$pairwise_dropped_studies)
      } else tibble()
    }

    kaudit_all[[dom]] <- bind_rows(lapply(names(specs$fits), function(s) {
      f <- specs$fits[[s]]
      tibble(domain = dom, spec = s, k_common_MH = f$k_mh, k_random_IV = f$k_iv,
             note = if (!is.na(f$k_mh) && !is.na(f$k_iv) && f$k_mh != f$k_iv)
               "the two models did not retain the same study set. State both k values in the manuscript."
             else NA_character_)
    }))

    loo_all[[dom]] <- run_loo(a, dom, "P3_pooled")

    ped <- describe_pediatric(d, dom)
    if (!is.null(ped)) { ped_aud[[dom]] <- ped$audit; ped_arm[[dom]] <- ped$arms }

    for (s in names(specs$fits)) {
      fig_netgraph(specs$fits[[s]], dom, s)
      fig_forest(specs$fits[[s]], dom, s)
      fig_league(specs$fits[[s]], dom, s)
    }
    fig_nodesplit(ns_all[[dom]], dom)
    fig_loo(loo_all[[dom]], dom)

    saveRDS(a, file.path(CFG$out_dir, sprintf("analysis_set_%s.rds", dom)))
    close_log(dom)
  }

  t1  <- bind_rows(t1_all)
  est <- bind_rows(est_all)
  obs <- bind_rows(obs_all)

  gate_cross_domain_identity(t1)
  gate <- assert_gate(obs)
  write_expected_template(obs)
  for (dom in names(domains)) fig_design(est, dom)

  emap <- evidence_map()

  writexl::write_xlsx(
    list(
      README = data.frame(
        item = c("pipeline version", "primary presentation", "quotable rows",
                 "prediction intervals", "not quotable", "paediatric",
                 "which workbooks are fitted", "risk of bias source",
                 "netmetabin random effects", "regression gate"),
        value = c(
          "run_nma_v1.5.R. Cohort splitting is registry-gated, rob_master.xlsx is read, and the LOS denominator falls back to n_analyzed.",
          "design-stratified Mantel-Haenszel. The randomised and the non-randomised strata are reported side by side and are never pooled into a headline number.",
          "canonical_estimates where role = primary_stratum",
          "canonical_estimates where role = companion_PI. Columns pi_lo and pi_hi. Use these, not the confidence interval, as the honest summary, because stratifying does not remove heterogeneity (I-squared 0.58 randomised, 0.36 non-randomised, 0.46 pooled).",
          "every row with spec = P3_pooled. Kept for the design-effect figure and for transparency only.",
          "descriptive table only. No network is fitted.",
          "FITTED: 01_Early_Seizure, 02_Late_Seizure, 03_Mortality. READ BUT NEVER FITTED: 04_Adverse_Event, 05_Function, 06_LOS, 07_Neurobehavior. Those four appear only in evidence_map_feasibility and evidence_map_coverage, because 1, 0, 4 and 2 studies respectively carry two core nodes.",
          "rob_master.xlsx, long format, one row per study per outcome. It overrides the rob_tool and overall_rob columns in the seven extraction workbooks, which hold five different tools and 25 tool-versus-design contradictions. Every override is logged as C22. See the gate_audit sheet, gate rob_coverage, for studies still missing a judgment.",
          "netmetabin(method = 'MH') is a common-effect estimator. The workflow's netmetabin(method = 'MH', random = TRUE) cannot execute as written. The random fit is produced by a separate netmeta() call, which is the correct workaround.",
          "must pass on all 18 assertions. v1.4 does not change the arm set."),
        stringsAsFactors = FALSE),
      canonical_estimates           = .sheet(est),
      specification_k_audit         = .sheet(bind_rows(kaudit_all)),
      inconsistency_nodesplit       = .sheet(bind_rows(ns_all)),
      inconsistency_netsplit_native = .sheet(bind_rows(nsn_all), "netsplit() did not dispatch on this netmeta version"),
      leave_one_out                 = .sheet(bind_rows(loo_all)),
      evidence_map_feasibility      = .sheet(emap$feasibility, "evidence map disabled"),
      evidence_map_coverage         = .sheet(emap$coverage, "evidence map disabled"),
      pediatric_descriptive_arms    = .sheet(bind_rows(ped_arm), "no paediatric arms survived filtering"),
      pediatric_descriptive_audit   = .sheet(bind_rows(ped_aud)),
      table1_all_included = .sheet(t1 %>%
        select(domain, study_id, study_unit, cohort_label, arm_id, node, design_binary,
               population, rob_tool, overall_rob, pmid, doi, events, total,
               ascertainment, ascertainment_group, window_class,
               arm_survives_filter, study_enters_network, quarantine_reason)),
      quarantine_audit = .sheet(t1 %>% filter(!analysable) %>%
        count(domain, quarantine_reason, name = "n_arms")),
      singleton_audit        = .sheet(bind_rows(sing_all, .id = "domain")),
      zero_event_audit       = .sheet(bind_rows(zero_all, .id = "domain"), "no double-zero studies"),
      fit_zero_event_audit   = .sheet(bind_rows(fitzero_all), "no zero-event arms"),
      fit_pairwise_dropped_audit = .sheet(bind_rows(fitdrop_all), "no study dropped during pairwise()"),
      gate_audit             = .sheet(gate_table(), "all data-quality gates clean"),
      regression_gate        = .sheet(gate),
      correction_log         = .sheet(log_table(), "no corrections fired"),
      source_verification    = .sheet(SOURCE_VERIFICATION),
      pending_verification   = .sheet(PENDING_VERIFICATION),
      scope_exclusions       = .sheet(SCOPE_EXCLUSIONS),
      qc_exceptions          = .sheet(QC_EXCEPTIONS),
      collapse_registry      = .sheet(COLLAPSE_REGISTRY),
      cohort_split_registry  = .sheet(COHORT_SPLIT_REGISTRY),
      rob_master_applied     = .sheet(.ROBM$tbl, "rob_master.xlsx was not found or is disabled"),
      ascertainment_registry = .sheet(ASCERTAINMENT_REGISTRY),
      retired_corrections    = .sheet(RETIRED_CORRECTIONS),
      registry_divergence    = .sheet(DIVERGENT_CORRECTIONS),
      corpus_reconciliation  = .sheet(CORPUS_RECONCILIATION),
      network_reconciliation = .sheet(NETWORK_RECONCILIATION)
    ),
    file.path(CFG$out_dir, "PTS_NMA_results_v1.5.xlsx")
  )

  note("done. %d estimate rows written to %s",
       nrow(est), file.path(CFG$out_dir, "PTS_NMA_results_v1.5.xlsx"))
  invisible(est)
}

if (isTRUE(CFG$autorun)) invisible(main())
