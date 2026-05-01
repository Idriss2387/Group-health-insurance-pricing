# Outil de tarification en assurance santé collective

## 🔗 Démo interactive
👉 https://idriss6539.shinyapps.io/tarification-sante-collective/

## 🎯 Objectif
Développer un modèle actuariel permettant d’estimer le coût moyen d’un groupe d’assurés et de déterminer une prime adaptée en assurance santé collective

## ⚙️ Modèle
- GLM (loi Gamma avec lien log)
- Variables : âge moyen, secteur d’activité, niveau de garantie, région

## 📈 Résultats
- Modèle adapté à des coûts positifs et asymétriques
- Effet significatif de l’âge et du niveau de garantie
- Identification de segments plus risqués (ex : BTP, garanties élevées)

## 💼 Application
Outil d’aide à la décision en souscription permettant :
- Estimation du coût moyen et total d’un groupe
- Calcul d’une prime technique
- Analyse du ratio S/P (sinistres / primes)
- Classification du contrat (rentable, à surveiller, risqué)

## 📊 Gestion du risque
- Simulation Monte Carlo (loi Gamma)
- Estimation du 95e percentile (VaR)
- Identification des scénarios extrêmes (risque élevé)

## 🛠️ Technologies
- R
- Shiny
- GLM (Gamma)
- ggplot2
- bundle (déploiement du modèle)
