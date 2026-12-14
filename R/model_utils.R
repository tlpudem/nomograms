# Model loading, input-to-matrix mapping, and survival prediction utilities

DEFAULTS <- list(
  # Signalment & History
  days_in_milk = 30,
  lactation_number = 3,

  # Clinical Exam
  downer_cow = FALSE,
  general_state = "slightly",
  appetite = "normal",
  temperature = 39.4,
  heart_rate = 100,
  respiratory_rate = 30,
  crt = "minus2",
  ruminal_frequency = 1,
  dehydration = "light",
  diarrhea = FALSE,

  # Mammary Exam
  several_quarters = FALSE,

  # Paraclinical & Bacteriology
  troponin = 0.03,
  lactate = 1.6,
  hematocrit = 33,
  platelets = 201,
  leucocytes = 4.36,
  neutrophils = 1.11,
  band_neutrophils = 0.04,
  toxic_neutrophils = FALSE,
  monocytes = 0.12,
  fibrinogen = 6,
  bacteriology = "gram_neg"
)

BOUNDS <- list(
  days_in_milk = c(0, 1000),
  lactation_number = c(1, 20),
  temperature = c(30, 45),
  heart_rate = c(20, 220),
  respiratory_rate = c(5, 160),
  ruminal_frequency = c(0, 10),
  troponin = c(0, 100),
  lactate = c(0, 30),
  hematocrit = c(5, 75),
  platelets = c(0, 1500),
  leucocytes = c(0, 100),
  neutrophils = c(0, 100),
  band_neutrophils = c(0, 50),
  monocytes = c(0, 20),
  fibrinogen = c(0, 30)
)

load_nomogram_bundle <- function(mode = c("clinical", "paraclinical"), base_dir = ".") {
  mode <- match.arg(mode)
  model_path <- file.path(base_dir, "model", paste0(mode, "_model.rdata"))
  x_path <- file.path(base_dir, "data", paste0(mode, "_x.csv"))
  y_path <- file.path(base_dir, "data", paste0(mode, "_y.csv"))

  env <- new.env(parent = emptyenv())
  load(model_path, envir = env)

  x_df <- utils::read.table(x_path, header = TRUE, sep = ",", as.is = TRUE)
  y_df <- utils::read.table(y_path, header = TRUE, sep = ",", as.is = TRUE)
  x_mat <- as.matrix(x_df)

  list(
    mode = mode,
    fit = env$fit,
    x = x_mat,
    y = y_df,
    cols = colnames(x_mat)
  )
}

safe_num <- function(val, key) {
  default_val <- DEFAULTS[[key]]
  if (is.null(val) || length(val) == 0L || is.na(val) || !is.finite(suppressWarnings(as.numeric(val)))) {
    return(as.numeric(default_val))
  }
  num <- as.numeric(val)[1L]
  if (!is.null(BOUNDS[[key]])) {
    b <- BOUNDS[[key]]
    num <- max(b[1L], min(b[2L], num))
  }
  num
}

safe_bool <- function(val, default_val = FALSE) {
  if (is.null(val) || length(val) == 0L || is.na(val)) {
    return(as.numeric(isTRUE(default_val)))
  }
  as.numeric(isTRUE(as.logical(val)[1L]))
}

safe_choice <- function(val, allowed, default_val) {
  if (is.null(val) || length(val) == 0L || is.na(val) || !(as.character(val)[1L] %in% allowed)) {
    return(default_val)
  }
  as.character(val)[1L]
}

build_newx <- function(input_list, mode = c("clinical", "paraclinical"), target_cols) {
  mode <- match.arg(mode)
  mat <- matrix(0, nrow = 1L, ncol = length(target_cols))
  colnames(mat) <- target_cols

  set_col <- function(col_name, value) {
    if (col_name %in% target_cols) {
      mat[1L, col_name] <<- as.numeric(value)
    }
  }

  # Continuous & binary clinical predictors
  set_col("Days.in.milk", safe_num(input_list$days_in_milk, "days_in_milk"))
  set_col("Lactation.Number", safe_num(input_list$lactation_number, "lactation_number"))
  set_col("Downer.Cow", safe_bool(input_list$downer_cow, DEFAULTS$downer_cow))
  set_col("Temperature", safe_num(input_list$temperature, "temperature"))
  set_col("Heart.Rate", safe_num(input_list$heart_rate, "heart_rate"))
  set_col("Respiratory.Rate", safe_num(input_list$respiratory_rate, "respiratory_rate"))
  set_col("Ruminal.Frequency", safe_num(input_list$ruminal_frequency, "ruminal_frequency"))
  set_col("Several.affected.quarters", safe_bool(input_list$several_quarters, DEFAULTS$several_quarters))
  set_col("diarrhea", safe_bool(input_list$diarrhea, DEFAULTS$diarrhea))

  # Grouped categorical clinical predictors (mutually exclusive)
  gs <- safe_choice(input_list$general_state, c("alert", "slightly", "severely"), DEFAULTS$general_state)
  set_col("General.State_Slightly.Depressed", as.numeric(gs == "slightly"))
  set_col("General.State_Severely.Depressed", as.numeric(gs == "severely"))

  app <- safe_choice(input_list$appetite, c("normal", "0.25", "0"), DEFAULTS$appetite)
  set_col("Appetite_0", as.numeric(app == "0"))
  set_col("Appetite_0.25", as.numeric(app == "0.25"))

  crt <- safe_choice(input_list$crt, c("minus2", "2s", "plus2"), DEFAULTS$crt)
  set_col("Capillary.Refilling.Time_2s", as.numeric(crt == "2s"))
  set_col("Capillary.Refilling.Time_Plus.2s", as.numeric(crt == "plus2"))

  deh <- safe_choice(input_list$dehydration, c("absence", "light", "moderate", "severe"), DEFAULTS$dehydration)
  set_col("Dehydration_Light", as.numeric(deh == "light"))
  set_col("Dehydration_Moderate", as.numeric(deh == "moderate"))
  set_col("Dehydration_Severe", as.numeric(deh == "severe"))

  if (mode == "paraclinical") {
    set_col("Troponin", safe_num(input_list$troponin, "troponin"))
    set_col("Lactate", safe_num(input_list$lactate, "lactate"))
    set_col("Hematocrit", safe_num(input_list$hematocrit, "hematocrit"))
    set_col("Platelets", safe_num(input_list$platelets, "platelets"))
    set_col("Leucocytes", safe_num(input_list$leucocytes, "leucocytes"))
    set_col("Neutrophils", safe_num(input_list$neutrophils, "neutrophils"))
    set_col("Band.Neutrophils", safe_num(input_list$band_neutrophils, "band_neutrophils"))
    set_col("Toxic.Neutrophils", safe_bool(input_list$toxic_neutrophils, DEFAULTS$toxic_neutrophils))
    set_col("Monocytes", safe_num(input_list$monocytes, "monocytes"))
    set_col("Fibrinogen", safe_num(input_list$fibrinogen, "fibrinogen"))

    bact <- safe_choice(input_list$bacteriology, c("none", "gram_neg", "gram_pos", "yeast"), DEFAULTS$bacteriology)
    set_col("bacteriology.gramm.neg", as.numeric(bact == "gram_neg"))
    set_col("bacteriology.gramm.pos", as.numeric(bact == "gram_pos"))
    set_col("bacteriology.yeast", as.numeric(bact == "yeast"))
  }

  mat
}

predict_survival_point <- function(bundle, newx, pred_at = 60) {
  t <- suppressWarnings(as.numeric(pred_at))
  if (length(t) == 0L || is.na(t) || !is.finite(t)) {
    t <- 60
  }
  t <- max(0, min(60, t))
  if (t == 0) {
    return(1.0)
  }
  pred_fn <- get("predict.hdnom.model", envir = asNamespace("hdnom"))
  pred_mat <- pred_fn(bundle$fit, bundle$x, bundle$y, newx, pred.at = t)
  val <- as.numeric(pred_mat[1L, 1L])
  max(0, min(1, val))
}

predict_survival_curve <- function(bundle, newx, times = seq(0, 60, by = 5)) {
  probs <- vapply(times, function(t) predict_survival_point(bundle, newx, t), numeric(1L))
  data.frame(time = as.numeric(times), survival = probs)
}
