### About This Application

This clinical decision-support tool estimates the **60-day overall survival probability** (absence of death or culling) in dairy cows presenting with **severe mastitis**, developed at the **Université de Montréal** (Faculté de médecine vétérinaire).

#### Available Models
- **Clinical Model:** Uses active clinical predictors retained by the penalized Cox model (lactation number, downer cow status, general demeanor, capillary refilling time, ruminal contractions, and dehydration status).
- **Paraclinical Model:** Adds appetite and active laboratory/bacteriology predictors (blood lactate, hematocrit, band neutrophils, toxic neutrophils, monocytes, and milk bacteriology) to the clinical predictors.

Both models are penalized Cox proportional hazards models (`hdnom::fit_aenet`) trained on a retrospective/prospective cohort of dairy cows with severe mastitis.

#### Disclaimer

The authors make no claims of the accuracy of the information contained herein. Neither the authors nor any other party involved in the preparation or publication of this site shall be liable for any special, consequential, or exemplary damages resulting in whole or part from any user's use of or reliance upon this material. This tool is intended as an adjunct to—not a substitute for—veterinary clinical judgment.
