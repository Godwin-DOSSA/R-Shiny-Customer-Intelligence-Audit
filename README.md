# 🚀 Audit Expert : Dashboard d'Intelligence Client (R-Shiny)

## 📌 Présentation du Projet
Ce projet est un outil d'**Analyse de Sentiment et d'Audit Client** interactif développé avec **R Shiny**. 
Il permet aux entreprises de transformer des milliers d'avis textuels (données Amazon Musical Instruments) en insights stratégiques actionnables.

L'objectif est de détecter les points de friction produits, d'analyser la réputation de la marque et de segmenter les retours clients par niveau d'expertise.

## 🛠️ Fonctionnalités Clés
- **Investigation Dynamique** : Filtrage en temps réel par sentiment (Positif/Négatif) et par mot-clé précis.
- **Smart Highlighting** : Mise en évidence automatique des mots-clés recherchés en **gras rouge** dans les commentaires pour une lecture rapide.
- **Analyse Sémantique** : Génération de nuages de mots (WordClouds) basés sur les filtres appliqués.
- **Profilage Client** : Algorithme de segmentation automatique identifiant le niveau d'expertise du client (Débutant vs Expert) selon le vocabulaire utilisé.
- **Indicateurs de Performance (KPIs)** :
  - Score de satisfaction global.
  - Impact Communautaire (Moyenne des votes utiles).

## 📊 Stack Technique
- **Langage** : R
- **Interface** : Shiny, Shinythemes (Thème Flatly)
- **Visualisation** : ggplot2, Wordcloud
- **NLP (Traitement de texte)** : tm, stringr, Regular Expressions (Regex)
- **Manipulation de données** : dplyr

## 🚀 Installation et Utilisation
1. Clonez ce dépôt : `git clone https://github.com/TON_PSEUDO/TON_DEPOT.git`
2. Assurez-vous d'avoir les packages suivants installés dans R :
   ```r
   install.packages(c("shiny", "shinythemes", "ggplot2", "wordcloud", "tm", "RColorBrewer", "dplyr"))