# Bilingual (FR / EN) dictionary for the Severe Mastitis Survival Nomogram App

TRANSLATIONS <- list(
  en = list(
    app_title = "Severe Mastitis Survival Nomogram",
    nav_home = "Calculator",
    nav_about = "About",
    lang_label = "Language",

    # Model switch
    model_switch_label = "Include paraclinical & bacteriology predictors",
    model_switch_help = "Toggle ON when bloodwork (lactate, hematology, troponin, fibrinogen) and/or milk bacteriology are available. Your clinical inputs are preserved.",
    badge_clinical = "Clinical Model (18 predictors)",
    badge_paraclinical = "Paraclinical Model (31 predictors)",

    # Section titles
    sec_history = "Signalment & History",
    sec_clinical = "Clinical Examination",
    sec_mammary = "Mammary Examination",
    sec_paraclinical = "Paraclinical & Bacteriology",
    sec_prediction = "60-Day Survival Prediction",

    # Buttons & time
    pred_at_label = "Prediction time point (days)",
    pred_at_help = "Time horizon (0 to 60 days) for estimating overall survival probability (no death or culling).",
    btn_predict = "Predict Survival Probability",
    btn_reset = "Reset to Medians",

    # Output labels
    out_prob_title = "Predicted Survival Probability",
    out_cull_risk = "Estimated risk of death / culling",
    out_horizon_prefix = "at day",
    plot_title = "Predicted Overall Survival Curve (0–60 Days)",
    plot_xlab = "Days after diagnosis",
    plot_ylab = "Survival probability",

    # Variable labels & tooltips (Clinical)
    days_in_milk_label = "Days in milk (days)",
    days_in_milk_help = "Number of days since calving (range in cohort: 0–468 days).",
    lactation_number_label = "Lactation number (parity)",
    lactation_number_help = "Current lactation rank (1 = primiparous, >=2 = multiparous; range: 1–8).",
    downer_cow_label = "Downer cow (unable to stand)",
    downer_cow_help = "Is the cow recumbent and unable to rise on its own at presentation?",
    general_state_label = "General demeanor / mental state",
    general_state_help = "Overall attitude and responsiveness during clinical examination.",
    appetite_label = "Appetite (compared to normal)",
    appetite_help = "Estimated feed intake compared to the cow's normal intake.",
    temperature_label = "Rectal temperature (°C)",
    temperature_help = "Body temperature in °C (normal bovine range: ~38.0–39.2 °C; cohort: 36.3–42.0 °C).",
    heart_rate_label = "Heart rate (bpm)",
    heart_rate_help = "Beats per minute (normal adult cow: ~60–80 bpm; cohort: 60–160 bpm).",
    respiratory_rate_label = "Respiratory rate (/min)",
    respiratory_rate_help = "Breaths per minute (normal adult cow: ~15–35 /min; cohort: 16–120 /min).",
    crt_label = "Capillary refilling time (CRT)",
    crt_help = "Mucous membrane capillary refill time (< 2 s normal, 2 s borderline, > 2 s prolonged).",
    ruminal_frequency_label = "Ruminal contractions (/2 min)",
    ruminal_frequency_help = "Number of ruminal contractions auscultated over 2 minutes (normal: 2–3 /2 min).",
    dehydration_label = "Dehydration status",
    dehydration_help = "Clinical dehydration estimated by skin tenting, eyeball recession, and mucosal dryness.",
    diarrhea_label = "Diarrhea / abnormal feces",
    diarrhea_help = "Presence of diarrhea, melena, blood, or fibrin in the feces.",
    several_quarters_label = "Multiple quarters affected",
    several_quarters_help = "Are two or more udder quarters clinically affected by mastitis?",

    # Variable labels & tooltips (Paraclinical)
    troponin_label = "Cardiac troponin I (ng/mL)",
    troponin_help = "Marker of myocardial injury (cohort range: 0–10.89).",
    lactate_label = "Blood lactate (mmol/L)",
    lactate_help = "Marker of tissue hypoperfusion / endotoxemia (normal < 2.0 mmol/L; cohort: 0–12.7).",
    hematocrit_label = "Hematocrit (%)",
    hematocrit_help = "Packed cell volume in % (normal adult cow: ~24–36%; cohort: 20–47%).",
    platelets_label = "Platelets (×10⁹/L)",
    platelets_help = "Platelet count (cohort range: 15–680 ×10⁹/L).",
    leucocytes_label = "Leukocytes (×10⁹/L)",
    leucocytes_help = "Total white blood cell count (cohort range: 0.19–19.9 ×10⁹/L).",
    neutrophils_label = "Mature neutrophils (×10⁹/L)",
    neutrophils_help = "Segmented neutrophil count (cohort range: 0–14.52 ×10⁹/L).",
    band_neutrophils_label = "Band neutrophils (×10⁹/L)",
    band_neutrophils_help = "Immature neutrophil count indicating left shift (cohort range: 0–6.16 ×10⁹/L).",
    toxic_neutrophils_label = "Toxic neutrophils present",
    toxic_neutrophils_help = "Presence of toxic changes in neutrophils on blood smear.",
    monocytes_label = "Monocytes (×10⁹/L)",
    monocytes_help = "Monocyte count (cohort range: 0–1.42 ×10⁹/L).",
    fibrinogen_label = "Fibrinogen (g/L)",
    fibrinogen_help = "Acute-phase inflammatory protein (normal ~2–7 g/L; cohort: 1–13 g/L).",
    bacteriology_label = "Milk bacteriology",
    bacteriology_help = "Primary pathogen group isolated from milk culture.",

    # Choice vectors
    general_state_choices = c(
      "Alert" = "alert",
      "Slightly depressed" = "slightly",
      "Severely depressed" = "severely"
    ),
    appetite_choices = c(
      "Normal / ≥ 50%" = "normal",
      "Reduced (~25%)" = "0.25",
      "Anorexic (0%)" = "0"
    ),
    crt_choices = c(
      "< 2 seconds" = "minus2",
      "2 seconds" = "2s",
      "> 2 seconds" = "plus2"
    ),
    dehydration_choices = c(
      "Absent" = "absence",
      "Mild / Light" = "light",
      "Moderate" = "moderate",
      "Severe" = "severe"
    ),
    bacteriology_choices = c(
      "No pathogen / Other" = "none",
      "Gram-negative (E. coli, Klebsiella, etc.)" = "gram_neg",
      "Gram-positive (S. aureus, Strep., etc.)" = "gram_pos",
      "Yeast" = "yeast"
    )
  ),

  fr = list(
    app_title = "Nomogramme de survie — Mammite sévère",
    nav_home = "Calculateur",
    nav_about = "À propos",
    lang_label = "Langue",

    # Model switch
    model_switch_label = "Inclure les prédicteurs paracliniques et bactériologiques",
    model_switch_help = "Activer lorsque les analyses sanguines (lactates, hématologie, troponine, fibrinogène) et/ou la bactériologie du lait sont disponibles. Les données cliniques saisies sont conservées.",
    badge_clinical = "Modèle clinique (18 prédicteurs)",
    badge_paraclinical = "Modèle paraclinique (31 prédicteurs)",

    # Section titles
    sec_history = "Signalement et anamnèse",
    sec_clinical = "Examen clinique",
    sec_mammary = "Examen mammaire",
    sec_paraclinical = "Paraclinique et bactériologie",
    sec_prediction = "Prédiction de survie à 60 jours",

    # Buttons & time
    pred_at_label = "Horizon de prédiction (jours)",
    pred_at_help = "Délai (0 à 60 jours) pour estimer la probabilité de survie globale (sans mortalité ni réforme).",
    btn_predict = "Calculer la probabilité de survie",
    btn_reset = "Valeurs médianes",

    # Output labels
    out_prob_title = "Probabilité de survie prédite",
    out_cull_risk = "Risque estimé de mortalité / réforme",
    out_horizon_prefix = "à J",
    plot_title = "Courbe de survie prédite (0–60 jours)",
    plot_xlab = "Jours après le diagnostic",
    plot_ylab = "Probabilité de survie",

    # Variable labels & tooltips (Clinical)
    days_in_milk_label = "Jours en lait (jours)",
    days_in_milk_help = "Nombre de jours depuis le vêlage (plage cohorte : 0–468 jours).",
    lactation_number_label = "Rang de lactation",
    lactation_number_help = "Numéro de lactation (1 = primipare, >=2 = multipare ; plage : 1–8).",
    downer_cow_label = "Vache couchée (incapable de se lever)",
    downer_cow_help = "La vache est-elle en décubitus et incapable de se relever seule lors de l'examen ?",
    general_state_label = "État général",
    general_state_help = "Comportement global et réactivité de l'animal lors de l'examen clinique.",
    appetite_label = "Appétit (par rapport à la normale)",
    appetite_help = "Prise alimentaire estimée par rapport à l'appétit habituel de la vache.",
    temperature_label = "Température rectale (°C)",
    temperature_help = "Température corporelle en °C (normale ~38,0–39,2 °C ; cohorte : 36,3–42,0 °C).",
    heart_rate_label = "Fréquence cardiaque (bpm)",
    heart_rate_help = "Battements par minute (normale adulte : ~60–80 bpm ; cohorte : 60–160 bpm).",
    respiratory_rate_label = "Fréquence respiratoire (/min)",
    respiratory_rate_help = "Mouvements respiratoires par minute (normale : ~15–35 /min ; cohorte : 16–120 /min).",
    crt_label = "Temps de recoloration capillaire (TRC)",
    crt_help = "Temps de remplissage capillaire des muqueuses (< 2 s normal, 2 s limite, > 2 s augmenté).",
    ruminal_frequency_label = "Contractions ruminales (/2 min)",
    ruminal_frequency_help = "Nombre de contractions du rumen auscultées sur 2 minutes (normale : 2–3 /2 min).",
    dehydration_label = "État de déshydratation",
    dehydration_help = "Déshydratation clinique évaluée par le pli de peau, l'enophtalmie et l'humidité des muqueuses.",
    diarrhea_label = "Diarrhée / fèces anormales",
    diarrhea_help = "Présence de diarrhée, méléna, sang ou fibrine dans les fèces.",
    several_quarters_label = "Plusieurs quartiers atteints",
    several_quarters_help = "Deux quartiers ou plus sont-ils cliniquement atteints de mammite ?",

    # Variable labels & tooltips (Paraclinical)
    troponin_label = "Troponine cardiaque I (ng/mL)",
    troponin_help = "Marqueur de lésion myocardique (plage cohorte : 0–10,89).",
    lactate_label = "Lactates sanguins (mmol/L)",
    lactate_help = "Marqueur d'hypoperfusion tissulaire / endotoxémie (normal < 2,0 mmol/L ; cohorte : 0–12,7).",
    hematocrit_label = "Hématocrite (%)",
    hematocrit_help = "Hématocrite en % (normale adulte : ~24–36 % ; cohorte : 20–47 %).",
    platelets_label = "Plaquettes (×10⁹/L)",
    platelets_help = "Numération plaquettaire (plage cohorte : 15–680 ×10⁹/L).",
    leucocytes_label = "Leucocytes (×10⁹/L)",
    leucocytes_help = "Numération leucocytaire totale (plage cohorte : 0,19–19,9 ×10⁹/L).",
    neutrophils_label = "Neutrophiles segmentés (×10⁹/L)",
    neutrophils_help = "Neutrophiles matures (plage cohorte : 0–14,52 ×10⁹/L).",
    band_neutrophils_label = "Neutrophiles immatures / bands (×10⁹/L)",
    band_neutrophils_help = "Neutrophiles non segmentés / déviation à gauche (plage cohorte : 0–6,16 ×10⁹/L).",
    toxic_neutrophils_label = "Présence de neutrophiles toxiques",
    toxic_neutrophils_help = "Observation de changements toxiques des neutrophiles au frottis sanguin.",
    monocytes_label = "Monocytes (×10⁹/L)",
    monocytes_help = "Numération monocytaire (plage cohorte : 0–1,42 ×10⁹/L).",
    fibrinogen_label = "Fibrinogène (g/L)",
    fibrinogen_help = "Protéine de phase aiguë de l'inflammation (normale ~2–7 g/L ; cohorte : 1–13 g/L).",
    bacteriology_label = "Bactériologie du lait",
    bacteriology_help = "Groupe de pathogène principal isolé à la culture du lait.",

    # Choice vectors
    general_state_choices = c(
      "Alerte" = "alert",
      "Légèrement abattue" = "slightly",
      "Sévèrement abattue" = "severely"
    ),
    appetite_choices = c(
      "Normal / ≥ 50 %" = "normal",
      "Diminué (~25 %)" = "0.25",
      "Anorexie (0 %)" = "0"
    ),
    crt_choices = c(
      "< 2 secondes" = "minus2",
      "2 secondes" = "2s",
      "> 2 secondes" = "plus2"
    ),
    dehydration_choices = c(
      "Absente" = "absence",
      "Légère" = "light",
      "Modérée" = "moderate",
      "Sévère" = "severe"
    ),
    bacteriology_choices = c(
      "Aucun pathogène / Autre" = "none",
      "Gram négatif (E. coli, Klebsiella, etc.)" = "gram_neg",
      "Gram positif (S. aureus, Strep., etc.)" = "gram_pos",
      "Levures" = "yeast"
    )
  )
)

tr <- function(key, lang = "en") {
  lang <- if (is.null(lang) || !(lang %in% names(TRANSLATIONS))) "en" else lang
  val <- TRANSLATIONS[[lang]][[key]]
  if (is.null(val)) key else val
}

tr_choices <- function(key, lang = "en") {
  lang <- if (is.null(lang) || !(lang %in% names(TRANSLATIONS))) "en" else lang
  TRANSLATIONS[[lang]][[key]]
}
