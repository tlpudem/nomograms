### À propos de cette application

Cet outil d'aide à la décision clinique estime la **probabilité de survie globale à 60 jours** (absence de mortalité ou de réforme) chez les vaches laitières atteintes de **mammite sévère**, développé à l'**Université de Montréal** (Faculté de médecine vétérinaire).

#### Modèles disponibles
- **Modèle clinique (18 prédicteurs) :** Utilise les données de signalement, d'anamnèse, d'examen clinique général et d'examen mammaire recueillies directement à la ferme.
- **Modèle paraclinique (31 prédicteurs) :** Ajoute aux prédicteurs cliniques les analyses sanguines (troponine, lactate, hématocrite, plaquettes, leucocytes, neutrophiles, neutrophiles immatures/*bands*, neutrophiles toxiques, monocytes, fibrinogène) et la bactériologie du lait.

Les deux modèles sont des modèles de survie de Cox pénalisés (`hdnom::fit_aenet`) entraînés sur une cohorte de vaches laitières atteintes de mammite sévère.

#### Avertissement

Les auteurs ne garantissent en aucun cas l'exactitude des informations contenues dans cet outil. Ni les auteurs ni aucune autre partie impliquée dans la préparation ou la publication de ce site ne pourront être tenus responsables des dommages directs, indirects ou consécutifs résultant de l'utilisation de ces résultats. Cet outil vient en appui au jugement clinique vétérinaire et ne le remplace pas.
