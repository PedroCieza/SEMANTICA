# Shared scientific definitions and runtime configuration; sourcing never executes a study.
timestamp <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
scalar <- function(x, default = NA_real_) if (is.atomic(x) && length(x) == 1L) unname(x) else default
model_config <- list(
  backend = "unsloth",
  chat_model = "unsloth/Qwen3.5-4B-GGUF",
  
  embed_backend = "unsloth_embeddings",
  embed_model = "nomic-ai/nomic-embed-text-v1.5-GGUF",
  
  api_key_env = "UNSLOTH_API_KEY",
  embed_api_key_env = "UNSLOTH_API_KEY",
  
  base_url = "http://127.0.0.1:8888",
  embed_base_url = "http://127.0.0.1:8888",
  embedding_instruction = NULL
)
# --vanilla ignores .Renviron. Supply inherited credentials, or use
# --no-restore --no-save with a user-level .Renviron. Never store keys here.
study_config <- list(
  replications = 100L, seed = 20261008L, pool_per_factor = 40L,
  selected_per_factor = 4L, language = "Spanish", temperature = 0.4,
  protocol_id = "hexaco-continuous-weights-v1",
  esem_utility = "continuous_balanced",
  content_policy_id = "habitual_wording_and_facet_coverage_v1",
  ants = 90L, search_patience = 50L, max_total_iter = 100L, max_esem_fits = 300L
)

# One prospective wording policy for every condition. These are instructions,
# not new numerical quality thresholds or validated content ratings.
content_policy <- list(id = study_config$content_policy_id,
  general = paste(
    "Describe una tendencia habitual, no una regla universal; evita 'siempre', 'nunca' y 'cada vez'.",
    "Expresa directamente lo que sueles sentir o hacer, no si una reacci\u00f3n es normal, correcta u obligatoria.",
    "Mant\u00e9n una sola proposici\u00f3n central y var\u00eda manifestaciones compatibles con la misma faceta; cambiar solo la persona o el escenario no garantiza contenido distinto."),
  facets = list(
    Dependence = paste("Vincula compartir dificultades con buscar apoyo emocional de personas cercanas.",
      "No sustituyas esa necesidad por obligaci\u00f3n, urgencia o incapacidad general para afrontar problemas."),
    Sentimentality = paste("Expresa apego o emoci\u00f3n por v\u00ednculos y vivencias de personas cercanas.",
      "Incluye experiencias positivas o dif\u00edciles cuando correspondan; no centres todo el conjunto en tristeza o p\u00e9rdida.",
      "No uses pel\u00edculas o desconocidos como sustitutos del v\u00ednculo cercano.")))

hexaco <- list(
  Honesty_Humility = list(
    description = "Relaciones sinceras y justas, poco inter\u00e9s por el lujo y trato modesto; evita aprovecharse de otros para obtener beneficios.",
    facets = c(Sincerity = "Se relaciona de forma aut\u00e9ntica, sin fingir afecto ni adular para obtener favores.",
      Fairness = "Evita enga\u00f1ar, robar o sacar ventajas injustas de otras personas.",
      Greed_Avoidance = "Tiene poco inter\u00e9s por la riqueza, los lujos y las se\u00f1ales de estatus social.",
      Modesty = "Se considera una persona com\u00fan, sin superioridad ni derecho a un trato especial.")),
  Emotionality = list(
    description = "Temor al da\u00f1o f\u00edsico, preocupaci\u00f3n cotidiana, necesidad de apoyo emocional y v\u00ednculos afectivos intensos, sin s\u00edntomas cl\u00ednicos.",
    facets = c(Fearfulness = "Siente temor por su propia seguridad ante peligros f\u00edsicos cotidianos.",
      Anxiety = "Se preocupa por dificultades y resultados inciertos en distintas situaciones cotidianas.",
      Dependence = "Necesita compartir sus dificultades con personas cercanas para recibir apoyo emocional.",
      Sentimentality = "Siente v\u00ednculos afectivos profundos y se conmueve por las experiencias de personas cercanas.")),
  Extraversion = list(
    description = "Valoraci\u00f3n positiva de s\u00ed mismo, confianza al hablar ante otros, disfrute de la compa\u00f1\u00eda y entusiasmo habitual.",
    facets = c(Social_Self_Esteem = "Se valora positivamente y considera que tiene cualidades agradables para otras personas, especialmente en situaciones sociales.",
      Social_Boldness = "Se siente c\u00f3modo al hablar ante grupos, asumir liderazgo o acercarse a desconocidos.",
      Sociability = "Disfruta conversar, compartir tiempo y participar en reuniones con otras personas.",
      Liveliness = "Suele sentirse alegre, optimista y lleno de energ\u00eda y entusiasmo, incluso en actividades solitarias.")),
  Agreeableness = list(
    description = "Disposici\u00f3n a perdonar, juzgar con suavidad, ceder en desacuerdos y conservar la calma ante provocaciones.",
    facets = c(Forgiveness = "Recupera la confianza y el afecto hacia quienes le han causado un da\u00f1o, dejando atr\u00e1s el resentimiento.",
      Gentleness = "Juzga con indulgencia los errores y limitaciones de otras personas.",
      Flexibility = "Acepta acuerdos y cede en sus preferencias cuando otras personas discrepan.",
      Patience = "Mantiene la calma y tarda en enojarse ante molestias o provocaciones.")),
  Conscientiousness = list(
    description = "Orden, esfuerzo disciplinado, cuidado de los detalles y reflexi\u00f3n antes de actuar.",
    facets = c(Organization = "Organiza su tiempo y mantiene ordenados sus objetos y espacios cotidianos.",
      Diligence = "Trabaja con esfuerzo y disciplina para cumplir sus tareas y objetivos.",
      Perfectionism = "Revisa los detalles para detectar errores y mejorar la precisi\u00f3n de su trabajo.",
      Prudence = "Piensa en las opciones y sus consecuencias antes de decidir o actuar.")),
  Openness_to_Experience = list(
    description = "Disfrute del arte y la belleza, curiosidad por aprender, b\u00fasqueda de ideas originales y aceptaci\u00f3n de perspectivas poco habituales.",
    facets = c(Aesthetic_Appreciation = "Se emociona y disfruta al apreciar la belleza del arte y la naturaleza.",
      Inquisitiveness = "Busca informaci\u00f3n para conocer y comprender el mundo natural y social.",
      Creativity = "Imagina ideas originales y busca soluciones nuevas para problemas o actividades.",
      Unconventionality = "Acepta ideas y personas poco habituales y considera perspectivas distintas de las convencionales."))
)
hexaco <- lapply(hexaco, function(factor) {
  factor$facets <- lapply(factor$facets, function(description) list(description = description))
  factor$extra_instructions <- paste(
    "Escribe frases breves en primera persona y presente, en espa\u00f1ol latinoamericano natural.",
    "Cada frase debe expresar una sola tendencia habitual del polo alto de la faceta asignada.",
    "Usa situaciones plausibles o valoraciones personales directas cuando correspondan a la faceta.",
    "Evita negaciones, \u00edtems invertidos, s\u00edntomas cl\u00ednicos, etiquetas de rasgos y autoelogios exagerados.",
    "Var\u00eda el contenido de los \u00edtems; revisa en silencio su gram\u00e1tica y su significado.",
    "Entrega exactamente la cantidad solicitada; no copies ni reformules las frases prohibidas de otras facetas.",
    content_policy$general
  )
  factor
})
# Apply one concise contrastive prompt pattern to every facet.
hexaco <- lapply(hexaco, function(factor) {
  descriptions <- vapply(factor$facets, function(facet) facet$description, character(1L))
  for (facet in names(factor$facets)) {
    siblings <- setdiff(names(descriptions), facet)
    factor$facets[[facet]]$extra_instructions <- paste(
      "Tendencia que debe expresar:", descriptions[[facet]],
      "Distingue esta tendencia de las facetas vecinas:",
      paste(paste0(siblings, ": ", descriptions[siblings]), collapse = "; "),
      "Comprueba el significado completo, no solo palabras parecidas.",
      content_policy$facets[[facet]])
  }
  factor
})
hexaco$Extraversion$facets$Social_Self_Esteem$extra_instructions <- paste(
  hexaco$Extraversion$facets$Social_Self_Esteem$extra_instructions,
  "Expresa satisfacci\u00f3n contigo mismo o cualidades que te hacen agradable para otros.",
  "Decir la verdad, defender la justicia, confrontar al jefe o iniciar conversaciones no expresa por s\u00ed solo autoestima.")

# The semantic contribution is implicit; calibration can change effective ESEM weights.
weight_configurations <- function() {
  # Compatibility adapter: only the pure W table is shared. Seeds/order stay here.
  definitions <- new.env(parent = baseenv())
  sys.source("examples/semantica-benchmark-config.R", envir = definitions)
  definitions$benchmark_weights()
}
# Shared randomization preserves the caller's RNG and the original seed/order mapping.
shuffle_blocks <- function(rows, seed, groups = rows$replication,
                           phase = rep(1L, nrow(rows))) {
  old_kind <- RNGkind(); old_seed <- get0(".Random.seed", .GlobalEnv, inherits = FALSE)
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (is.null(old_seed)) rm(".Random.seed", envir = .GlobalEnv)
    else assign(".Random.seed", old_seed, .GlobalEnv)
  }, add = TRUE)
  set.seed(seed, kind = "L'Ecuyer-CMRG")
  permutation <- unlist(lapply(split(seq_len(nrow(rows)), groups), sample), use.names = FALSE)
  rows <- rows[permutation, ]
  rows <- rows[order(phase[permutation], rows$replication), ]
  rownames(rows) <- NULL; rows$execution_order <- seq_len(nrow(rows))
  rows
}
weight_design <- function(config = study_config) {
  weights <- weight_configurations()
  rows <- weights[rep(seq_len(nrow(weights)), config$replications), ]
  rows$replication <- rep(seq_len(config$replications), each = nrow(weights))
  rows$run_id <- sprintf("%s_R%03d", rows$condition_id, rows$replication)
  rows$seed <- as.integer(config$seed + seq_len(nrow(rows)))
  rows <- shuffle_blocks(rows, config$seed)
  stopifnot(nrow(weights) == 22L, !anyDuplicated(weights[c("esem_weight", "pfa_weight")]),
    config$replications == 100L, nrow(rows) == 2200L, all(table(rows$condition_id) == 100L),
    !anyNA(rows$seed), !anyDuplicated(rows$seed), !anyDuplicated(rows$run_id),
    length(hexaco) * config$pool_per_factor == 240L,
    length(hexaco) * config$selected_per_factor == 24L)
  list(weights = weights, runs = rows)
}

load_study <- function() {
  if (!requireNamespace("pkgload", quietly = TRUE)) stop("Install pkgload and package dependencies first.")
  if (!file.exists("DESCRIPTION") || read.dcf("DESCRIPTION")[1, "Package"] != "SEMANTICA") stop("Run from the SEMANTICA package root.")
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
}
study_arguments <- function(config = study_config) {
  if (!identical(config$content_policy_id, content_policy$id))
    stop("The study content policy changed; use its current shared configuration and a new output directory.")
  if (!identical(config$protocol_id, "hexaco-continuous-weights-v1") ||
      !isTRUE(config$esem_utility %in% c("continuous_structure", "continuous_reconstruction", "continuous_balanced")))
    stop("Use the versioned continuous-utility study configuration and a new output directory.")
  list(scale_name = "HEXACO ACO weight study",
    scale_description = "HEXACO semantic item selection and continuous structural-proxy optimization.",
    factors = hexaco, item_counts = SEMANTICA::semantica_item_count_config(
      pool = config$pool_per_factor, selected = config$selected_per_factor),
    generation = SEMANTICA::semantica_generation_config(language = config$language,
      temperature = config$temperature, overgenerate = 1.5, pool_topup = FALSE,
      pool_topup_max_rounds = 0L, structured_output = "numbered",
      prompt_history = "omit", history_dedup = "lexical"),
    quality = SEMANTICA::semantica_quality_config(cohesion_retention = 1,
      content_alignment_mode = "guard", psychometric_guard_action = "report_only",
      final_structure_repair = FALSE, final_selection_mode = "scalar"),
    esem = SEMANTICA::semantica_esem_config(score_mode = config$esem_utility,
      cadence_mode = "fixed", bounds = "none", exploration_slots = 0L),
    fit_calibration = SEMANTICA::semantica_fit_calibration_config(mode = "heuristic_semantic",
      warmup_iters = 0L,
      fallback_policy = "requested_only"),
    diagnostics = SEMANTICA::semantica_diagnostics_config(final_fit = "off",
      semantic_n_execution = "isolated", semantic_n_max_seconds = 30),
    ants = config$ants, search_patience = config$search_patience,
    max_total_iter = config$max_total_iter, max_esem_fits = config$max_esem_fits,
    esem_failure_policy = "semantic_fallback", uncalibrated_esem_policy = "fail_early",
    resources = SEMANTICA::semantica_resource_config(cpu_cores = 1L),
    compute = SEMANTICA::semantica_compute_config(retain_embeddings = TRUE),
    plots = "none", checkpoint_on_exit = TRUE, restart_seeds = NULL, verbose = FALSE)
}
model_issues <- function(models) {
  required <- c("backend", "chat_model", "embed_backend", "embed_model", "api_key_env", "embed_api_key_env")
  required[vapply(models[required], function(x) length(x) != 1L || is.na(x) || !nzchar(x), logical(1))]
}
model_runtime <- function(models, output_dir) {
  missing <- model_issues(models)
  if (length(missing)) stop("Fill model placeholders before execution: ", paste(missing, collapse = ", "))
  key <- function(env) {
    if (identical(env, "NONE")) return(NULL)
    value <- Sys.getenv(env, unset = "")
    if (!nzchar(trimws(value))) stop("Missing credential environment variable: ", env)
    value
  }
  credentials <- list(key(models$api_key_env), key(models$embed_api_key_env))
  redact <- function(message) {
    for (secret in Filter(Negate(is.null), credentials)) message <- gsub(secret, "[REDACTED]", message, fixed = TRUE)
    message
  }
  # This custom embedding backend sends the configured key as a Bearer token.
  embed_spec <- if (identical(models$embed_backend, "unsloth_embeddings")) {
    SEMANTICA::semantica_backend_spec(
      protocol = "openai_compat", label = "Authenticated local embeddings",
      embed_url = paste0(sub("/+$", "", models$embed_base_url), "/v1/embeddings"),
      auth_header = "Bearer")
  } else NULL
  list(redact = redact, llm = SEMANTICA::semantica_llm_config(
    backend = models$backend, embed_backend = models$embed_backend,
    embed_backend_spec = embed_spec,
    api_key = credentials[[1]], embed_api_key = credentials[[2]],
    base_url = models$base_url, embed_base_url = models$embed_base_url,
    embedding_instruction = models$embedding_instruction,
    retry_max_tries = 4L, retry_on_failure = TRUE, timeout_s = 180,
    embedding_cache_dir = file.path(output_dir, "checkpoints", "embedding_cache")))
}
