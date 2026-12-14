### About This Application

This clinical decision-support tool estimates the **60-day overall survival probability** (absence of death or culling) in dairy cows presenting with **severe mastitis**, developed at the **Université de Montréal** (Faculté de médecine vétérinaire).

#### Available Models
- **Clinical Model (18 predictors):** Uses signalment, history, general clinical examination, and mammary examination findings available cow-side.
- **Paraclinical Model (31 predictors):** Adds blood biochemistry/hematology (troponin, lactate, hematocrit, platelets, leukocytes, neutrophils, band neutrophils, toxic neutrophils, monocytes, fibrinogen) and milk bacteriology to the clinical predictors.

Both models are penalized Cox proportional hazards models (`hdnom::fit_aenet`) trained on a retrospective/prospective cohort of dairy cows with severe mastitis.

#### Disclaimer

The authors make no claims of the accuracy of the information contained herein. Neither the authors nor any other party involved in the preparation or publication of this site shall be liable for any special, consequential, or exemplary damages resulting in whole or part from any user's use of or reliance upon this material. This tool is intended as an adjunct to—not a substitute for—veterinary clinical judgment.
