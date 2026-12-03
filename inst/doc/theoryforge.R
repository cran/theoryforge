## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = FALSE, comment = "")
# Console colour carries no meaning on a rendered page. pkgdown turns it on for
# its own build, and the escape sequences then reach the reader as literal text,
# so colour is switched off here for a plain vignette render and a site build
# alike. The fixed width keeps printed output inside the documentation column.
options(cli.num_colors = 1, cli.hyperlink = FALSE, crayon.enabled = FALSE,
        width = 80)
# Both optional packages are needed to turn the DOT source into an inline
# SVG, so the rendering chunk below is skipped when either is absent.
has_diagram <- requireNamespace("DiagrammeR", quietly = TRUE) &&
  requireNamespace("DiagrammeRsvg", quietly = TRUE)

## ----setup--------------------------------------------------------------------
library(theoryforge)

## ----worked-result------------------------------------------------------------
weak <- tf_read(tf_example_path("weak-theory.theory.yaml"))
report <- tf_check(weak)

report$aggregate_score
report$aggregate_range
report$gate

open_items <- Filter(function(item) item$status != "pass", report$items)
data.frame(
  item = vapply(open_items, function(item) item$id, character(1)),
  status = vapply(open_items, function(item) item$status, character(1)),
  if_failed = vapply(open_items, function(item) item$severity_if_fail, character(1))
)

## ----read---------------------------------------------------------------------
theory <- tf_read(tf_example_path("modality-switching.theory.yaml"))

## ----validate-----------------------------------------------------------------
isTRUE(tf_validate(theory))
isTRUE(tf_validate(theory, full = TRUE))

## ----validate-failure, error = TRUE-------------------------------------------
broken <- theory
broken$predictions[[1]]$derives_from <- list("p_missing")
isTRUE(tf_validate(broken))
tf_validate(broken, full = TRUE)

## ----hash---------------------------------------------------------------------
tf_content_hash(theory)

## ----hash-recorded, error = TRUE----------------------------------------------
recorded <- theory
recorded$version$content_hash <- tf_content_hash(recorded)
isTRUE(tf_validate(recorded, full = TRUE))

recorded$constructs[[1]]$definition <- paste(
  recorded$constructs[[1]]$definition, "Edited after registration."
)
tf_validate(recorded, full = TRUE)

## ----check--------------------------------------------------------------------
report <- tf_check(theory)

report$checklist_version
report$aggregate_score
report$aggregate_range
report$coverage
report$gate

data.frame(
  item = vapply(report$items, function(item) item$id, character(1)),
  status = vapply(report$items, function(item) item$status, character(1)),
  score = vapply(report$items, function(item) {
    if (is.null(item$score)) NA_real_ else item$score
  }, numeric(1))
)

## ----build--------------------------------------------------------------------
built <- tf_theory("panic-demo", "A demonstration theory of panic") |>
  tf_add_construct("c_arousal", "Physiological arousal",
                   "Bodily activation in response to a stressor.",
                   measurement = "heart rate variability",
                   boundary_conditions = "awake adults") |>
  tf_add_construct("c_threat", "Perceived threat",
                   "Appraised danger of bodily sensations.",
                   measurement = "self-report appraisal scale",
                   boundary_conditions = "awake adults") |>
  tf_add_proposition("p1", "c_arousal", "c_threat", "increases",
                     mechanism = "Activation raises the salience of threat cues.") |>
  tf_add_prediction("h1", "Arousal raises threat appraisal.", "directional",
                    derives_from = "p1",
                    claim = list(kind = "effect", x = "c_arousal",
                                 y = "c_threat", sign = "positive"))

isTRUE(tf_validate(built, full = TRUE))
do.call(rbind, lapply(built$provenance, as.data.frame))

## ----build-rival--------------------------------------------------------------
built <- built |>
  tf_add_alternative(
    "alt_reverse", "Threat drives arousal",
    propositions = list(list(id = "r1", from = "c_threat", to = "c_arousal",
                             relation = "increases"))
  )
length(built$alternatives[[1]]$propositions)

## ----io-----------------------------------------------------------------------
path <- tempfile(fileext = ".json")
tf_write(built, path)
identical(tf_content_hash(tf_read(path)), tf_content_hash(built))

## ----dagitty------------------------------------------------------------------
dagitty_file <- "dag {
  sensorimotor_experience -> modality_activation
  modality_activation -> switch_cost
  modality_activation -> conceptual_access
  lexical_familiarity -> conceptual_access
}"
definitions <- read.csv(text = "Concept,Synonym,Definition,Operationalization
Sensorimotor experience,,Perceptual and motor engagement with the referent of a concept.,Perceptual strength ratings
Modality activation,,Recruitment of one modality's perceptual system while a word is understood.,Interference from a concurrent load
Switch cost,,The extra time taken when consecutive trials address different modalities.,Switch-minus-repeat response time
Conceptual access,,The speed with which the meaning of a word becomes available.,Semantic categorisation latency",
  stringsAsFactors = FALSE)

imported <- tf_read_dagitty(
  dagitty_file,
  id = "modality-switching-fair",
  title = "Modality switching in grounded conceptual processing",
  relation = "increases"
)
key <- gsub(" ", "_", tolower(trimws(definitions$Concept)))
for (i in seq_along(imported$constructs)) {
  row <- match(imported$constructs[[i]]$id, key)
  if (!is.na(row)) {
    imported$constructs[[i]]$label <- trimws(definitions$Concept[row])
    imported$constructs[[i]]$definition <- trimws(definitions$Definition[row])
  }
}

ids <- vapply(imported$constructs, function(c) c$id, character(1))
defined <- vapply(imported$constructs, function(c) nzchar(c$definition), logical(1))
ids[!defined]

## ----dagitty-check------------------------------------------------------------
imported$constructs[[match("lexical_familiarity", ids)]]$definition <-
  "How well established the form of a word is for a reader."
isTRUE(tf_validate(imported, full = TRUE))

imported_report <- tf_check(imported)
imported_report$gate
Filter(function(item) item$status != "pass", imported_report$items) |>
  vapply(function(item) paste(item$id, item$status), character(1))

## ----redundancy---------------------------------------------------------------
head(tf_redundancy_check(theory), 3)

## ----embedding-redundancy-----------------------------------------------------
vocab <- c("bodily", "activation", "appraised", "danger", "salience")
embedder <- function(definition) {
  words <- strsplit(tolower(definition), "[^a-z]+")[[1]]
  vapply(vocab, function(w) sum(words == w), numeric(1))
}
tf_embedding_redundancy(built, embedder)

## ----diagram------------------------------------------------------------------
cat(tf_diagram(theory, type = "nomological_net"))

## ----diagram-render, results = "asis", eval = has_diagram---------------------
#  cat(
#    '<div class="tf-figure tf-diagram">',
#    tf_render_diagram(theory, "nomological_net", as = "svg"),
#    '</div>',
#    sep = ""
#  )

## ----causal-dag---------------------------------------------------------------
cat(tf_diagram(theory, type = "causal_dag"))

