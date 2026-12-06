# **Application Shiny interactive d’exploration et d’analyse statistique avec R**

# **1. Présentation du projet**

Ce projet consiste à développer une application web interactive avec **R et Shiny**, permettant d’importer, d’explorer, d’analyser et de visualiser différents types de fichiers de données.

L’application est conçue pour fonctionner avec plusieurs jeux de données, sans imposer un fichier précis. L’utilisateur peut importer son propre fichier CSV ou Excel, puis utiliser les différentes fonctionnalités proposées.

## **Objectifs du projet**

- Faciliter l’exploration des données.
- Automatiser les calculs statistiques descriptifs.
- Produire des visualisations graphiques.
- Étudier les relations entre les variables.
- Permettre l'exportation des résultats.
- Proposer une interface simple et interactive.

## **Technologies utilisées**

| Technologie | Rôle                                                                                                    |
| ----------- | ------------------------------------------------------------------------------------------------------- |
| R           | Langage de programmation principal                                                                      |
| Shiny       | Création de l'application web interactive                                                               |
| readxl      | Lecture des fichiers Excel                                                                              |
| DT          | Affichage interactif des tableaux                                                                       |
| ggplot2     | Création des graphiques                                                                                 |
| dplyr       | Manipulation des données (chargé dans le script, mais non utilisé directement dans la version actuelle) |

# **2. Structure du projet**

Voici une structure recommandée pour organiser le dépôt Git :

```
application-shiny-statistique/
│
├── app.R
│
├── README.md
│
├── .gitignore
│
└── exemples/
    └── dataset_exemple.csv
```

### **Description des fichiers**

- **app.R** : contient tout le code source de l'application Shiny.
- **README.md** : contient la documentation du projet.
- **.gitignore** : indique à Git quels fichiers ne doivent pas être ajoutés au dépôt.
- **exemples/** : peut contenir des fichiers de démonstration facultatifs.

L'application ne contient aucun jeu de données obligatoire au démarrage. L'utilisateur doit importer ses propres données.

# **3. Installation et configuration**

## **3.1 Installer R**

Télécharger et installer R depuis le site officiel :

[https://cran.r-project.org/](https://cran.r-project.org/?utm_source=chatgpt.com)

## **3.2 Installer RStudio**

RStudio permet d'écrire et d'exécuter facilement le code R.

[https://posit.co/download/rstudio-desktop/](https://posit.co/download/rstudio-desktop/?utm_source=chatgpt.com)

## **3.3 Installer les bibliothèques nécessaires**

Ouvrir la console RStudio et exécuter :

```
install.packages("shiny")
install.packages("readxl")
install.packages("DT")
install.packages("ggplot2")
install.packages("dplyr")
```

Ces bibliothèques fournissent les fonctionnalités nécessaires à l'application.

## **3.4 Lancer l'application**

1. Ouvrir le fichier `app.R` dans RStudio.
2. Vérifier que les bibliothèques sont installées.
3. Exécuter le code.
4. Cliquer sur **Run App** dans RStudio.

Il est également possible d'exécuter :

```
shiny::runApp()
```

# **4. Comprendre le fonctionnement de Shiny**

Avant d'étudier le code, il faut comprendre les principaux concepts de Shiny.

Shiny repose principalement sur deux parties :

## **4.1 UI : User Interface**

L'UI représente l'interface visible par l'utilisateur.

Elle contient :

- Les titres.
- Les menus.
- Les boutons.
- Les champs d'importation.
- Les tableaux.
- Les graphiques.
- Les différentes pages de l'application.

Exemple :

```
ui <- fluidPage(
  titlePanel("Mon application"),
  textInput("nom", "Votre nom")
)
```

`fluidPage()` crée une page web dont les éléments s'adaptent à la taille de l'écran.

`titlePanel()` affiche un titre.

`textInput()` permet à l'utilisateur de saisir du texte.

## **4.2 Server : serveur**

Le serveur contient la logique de l'application.

Il permet de :

- Récupérer les informations saisies par l'utilisateur.
- Charger les fichiers.
- Effectuer les calculs.
- Générer les tableaux.
- Produire les graphiques.
- Mettre à jour l'interface.

Exemple :

```
server <- function(input, output, session) {

  output$message <- renderText({
    paste("Bonjour", input$nom)
  })

}
```

Explication :

- `server` : fonction qui contient le fonctionnement de l'application.
- `input` : contient les valeurs saisies par l'utilisateur.
- `output` : contient les résultats affichés.
- `session` : représente la session de l'utilisateur.
- `renderText()` : génère un texte dynamique.
- `paste()` : assemble plusieurs éléments de texte.

## **4.3 La réactivité**

La réactivité est l'un des concepts les plus importants de Shiny.

Elle permet à l'application de réagir automatiquement aux actions de l'utilisateur.

Par exemple :

1. L'utilisateur importe un fichier.
2. Shiny détecte le changement.
3. Les données sont chargées.
4. Les tableaux et les graphiques sont actualisés.

Il n'est pas nécessaire de recharger manuellement toute l'application.

## **4.4 Les fonctions réactives principales**

| Fonction         | Rôle                                                     |
| ---------------- | -------------------------------------------------------- |
| `reactiveVal()`  | Stocke une valeur qui peut changer pendant l'exécution   |
| `reactive()`     | Crée une expression réactive calculée automatiquement    |
| `observe()`      | Surveille les changements de ses dépendances             |
| `observeEvent()` | Exécute une action lorsqu'un événement précis se produit |
| `req()`          | Vérifie qu'une valeur nécessaire existe                  |
| `validate()`     | Permet de contrôler la validité d'un résultat            |
| `need()`         | Affiche un message si une condition n'est pas satisfaite |

Exemple :

```
donnees <- reactiveVal(NULL)
```

Cette instruction crée un espace de stockage réactif initialement vide.

Lorsque l'utilisateur importe un fichier, on peut enregistrer les données avec :

```
donnees(nouvelles_donnees)
```

Pour récupérer les données, on utilise :

```
donnees()
```

# **5. Explication détaillée du fichier app.R**

Cette partie présente l'organisation générale du code source et le rôle des différentes fonctions.

## **5.1 Chargement des bibliothèques**

Le début du fichier contient les bibliothèques nécessaires :

```
library(shiny)
library(readxl)
library(DT)
library(ggplot2)
library(dplyr)
```

### `library()`

Cette fonction charge une bibliothèque dans l'environnement R.

**shiny**

Permet de créer l'interface web, gérer les événements et construire les sorties dynamiques.

**readxl**

Permet de lire les fichiers Excel.

**DT**

Permet d'afficher des tableaux interactifs avec recherche, pagination et tri.

**ggplot2**

Permet de créer des graphiques statistiques.

**dplyr**

Propose des fonctions de manipulation de données comme `filter()`, `select()` et `mutate()`. Cette bibliothèque est chargée dans le script actuel, mais n'est pas directement utilisée.

## **5.2 Les fonctions personnalisées**

Une fonction personnalisée est une fonction créée par le développeur pour répondre à un besoin particulier du projet.

Dans notre application, deux fonctions principales sont utilisées.

### **A. Fonction&#x20;**`calculer_type()`

Cette fonction permet d'identifier automatiquement le type d'une variable.

Elle distingue notamment :

- Les variables numériques.
- Les variables catégorielles.
- Les autres types de variables.

Exemple de principe :

```
calculer_type <- function(x) {

  if (is.numeric(x)) {
    return("Numérique")
  }

  return("Catégorielle")

}
```

Explication :

- `function(x)` : crée une fonction qui reçoit un argument appelé `x`.
- `is.numeric(x)` : vérifie si la variable est numérique.
- `if` : exécute une instruction si une condition est vraie.
- `return()` : retourne le résultat de la fonction.

Cette fonction permet à l'application d'adapter ses analyses au type de variable importée.

### **B. Fonction&#x20;**`resumer_variable()`

Cette fonction calcule plusieurs indicateurs statistiques pour une variable.

Les indicateurs peuvent comprendre :

- Le nombre de valeurs.
- Le nombre de valeurs manquantes.
- La moyenne.
- La médiane.
- Le minimum.
- Le maximum.
- L'écart-type.
- La variance.

Exemple simplifié :

```
resumer_variable <- function(x) {

  x <- x[!is.na(x)]

  data.frame(
    moyenne = mean(x),
    mediane = median(x),
    minimum = min(x),
    maximum = max(x)
  )

}
```

Explication :

- `is.na(x)` : identifie les valeurs manquantes.
- `!` : inverse une condition logique.
- `mean()` : calcule la moyenne.
- `median()` : calcule la médiane.
- `min()` : retourne la valeur minimale.
- `max()` : retourne la valeur maximale.
- `data.frame()` : crée un tableau de résultats.

Cette fonction permet de centraliser les calculs statistiques et d'éviter de répéter les mêmes instructions dans plusieurs parties du programme.

**Remarque :** dans le script complet, la fonction peut également contrôler le type de variable et le nombre de valeurs disponibles avant d'effectuer les calculs.

# **6. Explication de l'interface utilisateur (UI)**

L'interface est construite avec les fonctions de Shiny et du HTML/CSS.

## **6.1&#x20;**`fluidPage()`

Cette fonction crée la structure principale de la page.

Elle permet d'organiser les différents éléments de l'interface.

## **6.2&#x20;**`tags$head()`

Permet d'ajouter des informations dans la partie HTML `head` de la page.

On l'utilise notamment pour ajouter du CSS.

## **6.3&#x20;**`tags$style()`

Permet d'ajouter du code CSS pour personnaliser l'apparence de l'application.

Le CSS sert notamment à définir :

- Les couleurs.
- Les polices.
- Les marges.
- Les espacements.
- Les bordures.
- L'apparence des boutons.
- Le style des tableaux et des cartes.

Exemple :

```
tags$style(HTML("
  body {
    background-color: #f5f6fa;
    font-family: Arial;
  }
"))
```

`HTML()` permet d'insérer du contenu HTML ou CSS dans l'interface.

## **6.4&#x20;**`navbarPage()`

Cette fonction crée une navigation sous forme de barre de menus.

Elle permet de passer d'une page à une autre sans quitter l'application.

## **6.5&#x20;**`tabPanel()`

Chaque `tabPanel()` représente une page ou un onglet.

Dans notre application, la navigation est organisée autour de plusieurs espaces fonctionnels.

# **7. Présentation des différentes pages**

## **7.1 Page Accueil**

Cette page présente l'application et son objectif.

Elle permet à l'utilisateur de comprendre :

- Le rôle de l'application.
- Les principales fonctionnalités.
- Les étapes d'utilisation.

L'objectif est de fournir une première présentation claire avant l'importation des données.

## **7.2 Page Importation**

Cette page permet de charger un fichier externe.

Les formats prévus sont :

- CSV.
- Excel (`.xlsx` et `.xls`).

### **Fonction&#x20;**`fileInput()`

Cette fonction crée un bouton permettant de sélectionner un fichier depuis l'ordinateur.

Exemple :

```
fileInput(
  "fichier",
  "Choisir un fichier"
)
```

Le premier argument, `"fichier"`, est l'identifiant utilisé pour récupérer le fichier dans le serveur.

### **Fonction&#x20;**`read.csv()`

Cette fonction permet de lire un fichier CSV.

Exemple :

```
read.csv("donnees.csv")
```

### **Fonction&#x20;**`read_excel()`

Cette fonction appartient à la bibliothèque `readxl`.

Elle permet de lire un fichier Excel.

Exemple :

```
read_excel("donnees.xlsx")
```

### **Fonction&#x20;**`excel_sheets()`

Elle permet de récupérer la liste des feuilles présentes dans un fichier Excel.

Cette fonctionnalité est utile lorsqu'un classeur contient plusieurs feuilles.

### **Fonction&#x20;**`observeEvent()`

Elle permet de déclencher une action lorsqu'un événement se produit.

Dans notre application, elle est utilisée pour déclencher l'importation lorsque l'utilisateur clique sur le bouton correspondant.

### **Fonction&#x20;**`tryCatch()`

Elle permet de gérer les erreurs pendant l'exécution.

Par exemple, si le fichier est incorrect ou impossible à lire, l'application peut afficher un message plutôt que de s'arrêter brutalement.

## **7.3 Page Dashboard**

Le Dashboard présente une vue générale du jeu de données importé.

Il affiche des indicateurs synthétiques, notamment :

- Le nombre de lignes.
- Le nombre de colonnes.
- Le nombre de variables numériques.
- Le nombre de variables catégorielles.
- Le nombre de valeurs manquantes.

### **Fonction&#x20;**`nrow()`

Retourne le nombre de lignes d'un tableau.

```
nrow(donnees)
```

### **Fonction&#x20;**`ncol()`

Retourne le nombre de colonnes.

```
ncol(donnees)
```

### **Fonction&#x20;**`names()`

Retourne les noms des colonnes.

```
names(donnees)
```

### **Fonction&#x20;**`sum()`

Calcule la somme des valeurs.

Elle peut aussi servir à compter les valeurs manquantes lorsqu'on lui fournit un vecteur logique.

### **Fonction&#x20;**`is.na()`

Identifie les valeurs manquantes.

### **Fonction&#x20;**`textOutput()`

Crée un emplacement destiné à afficher du texte dynamique.

### **Fonction&#x20;**`renderText()`

Calcule le texte qui sera affiché dans cet emplacement.

## **7.4 Page Exploration**

Cette page permet d'examiner directement les données importées.

Elle peut présenter :

- Un aperçu du tableau.
- Les noms des variables.
- Le type des variables.
- La structure générale du jeu de données.

### **Fonction&#x20;**`DTOutput()`

Crée un emplacement destiné à recevoir un tableau interactif.

### **Fonction&#x20;**`renderDT()`

Génère le tableau interactif à afficher.

### **Fonction&#x20;**`datatable()`

Appartient à la bibliothèque DT.

Elle transforme un tableau R en tableau interactif.

Les fonctionnalités possibles comprennent :

- La recherche.
- Le tri.
- La pagination.
- La navigation entre les lignes.

### **Fonction&#x20;**`head()`

Affiche les premières lignes d'un tableau.

```
head(donnees)
```

Cette fonction est utile pour vérifier rapidement le contenu d'un jeu de données.

### **Fonction&#x20;**`str()`

Affiche la structure d'un objet R.

Elle permet notamment de voir les types des colonnes et quelques informations sur leur contenu.

## **7.5 Page Statistiques**

Cette page permet de calculer des indicateurs statistiques descriptifs.

Les résultats dépendent du type de variable sélectionné.

### **Pour les variables numériques**

On peut calculer :

| Indicateur | Fonction R |
| ---------- | ---------- |
| Moyenne    | `mean()`   |
| Médiane    | `median()` |
| Minimum    | `min()`    |
| Maximum    | `max()`    |
| Écart-type | `sd()`     |
| Variance   | `var()`    |
| Somme      | `sum()`    |

### **Pour les variables catégorielles**

On peut notamment étudier :

- Les modalités disponibles.
- Les effectifs.
- Les fréquences.
- Le nombre de catégories différentes.

### **Fonction&#x20;**`table()`

Elle permet de compter le nombre d'occurrences de chaque catégorie.

Exemple :

```
table(donnees$genre)
```

### **Fonction&#x20;**`round()`

Elle permet d'arrondir les résultats numériques.

Exemple :

```
round(mean(donnees$age, na.rm = TRUE), 2)
```

Ici, la moyenne est arrondie à deux chiffres après la virgule.

### **Argument&#x20;**`na.rm = TRUE`

Cet argument demande à certaines fonctions statistiques d'ignorer les valeurs manquantes pendant le calcul.

## **7.6 Page Visualisations**

Cette page permet de représenter graphiquement les données.

La bibliothèque utilisée principalement est `ggplot2`.

### **Fonction&#x20;**`ggplot()`

Elle initialise la création d'un graphique.

### **Fonction&#x20;**`aes()`

Elle définit les correspondances entre les variables et les propriétés visuelles du graphique.

Par exemple :

- Une variable sur l'axe horizontal.
- Une variable sur l'axe vertical.
- Une variable utilisée pour distinguer les catégories.

### **Fonction&#x20;**`geom_histogram()`

Permet de créer un histogramme.

Il est principalement utilisé pour étudier la distribution d'une variable numérique.

### **Fonction&#x20;**`geom_bar()`

Permet de représenter les effectifs des différentes catégories.

### **Fonction&#x20;**`geom_boxplot()`

Permet de visualiser la distribution d'une variable numérique et d'étudier sa dispersion.

### **Fonction&#x20;**`geom_point()`

Permet de créer un nuage de points.

Il est utilisé pour visualiser la relation entre deux variables numériques.

### **Fonction&#x20;**`geom_smooth()`

Permet d'ajouter une courbe de tendance ou un ajustement statistique à un graphique.

### **Fonction&#x20;**`labs()`

Permet de définir les titres et les noms des axes.

### **Fonction&#x20;**`theme_minimal()`

Applique un thème graphique minimaliste.

### **Fonction&#x20;**`theme()`

Permet de personnaliser différents éléments visuels du graphique.

### **Fonction&#x20;**`plotOutput()`

Crée un emplacement pour afficher un graphique dans l'interface Shiny.

### **Fonction&#x20;**`renderPlot()`

Génère le graphique à afficher.

## **7.7 Page Relations**

Cette page permet d'étudier les relations entre deux variables.

Elle peut notamment afficher :

- Des nuages de points.
- Des relations entre variables numériques.
- Des informations sur la corrélation.

### **Fonction&#x20;**`cor()`

Cette fonction calcule la corrélation entre deux variables numériques.

Exemple :

```
cor(
  donnees$age,
  donnees$salaire,
  use = "complete.obs"
)
```

Le coefficient de corrélation est généralement compris entre -1 et 1.

| Valeur       | Interprétation générale    |
| ------------ | -------------------------- |
| Proche de 1  | Relation linéaire positive |
| Proche de -1 | Relation linéaire négative |
| Proche de 0  | Faible relation linéaire   |

Attention : une corrélation ne prouve pas qu'une variable cause l'autre.

### **Fonction&#x20;**`complete.cases()`

Identifie les lignes qui ne contiennent aucune valeur manquante parmi les variables examinées.

Cette fonction peut être utilisée avant certains calculs statistiques.

## **7.8 Page Exportation**

Cette page permet de récupérer les résultats produits par l'application.

Elle peut proposer :

- L'exportation des données.
- L'exportation d'un tableau de statistiques.
- Le téléchargement des résultats au format CSV.

### **Fonction&#x20;**`downloadButton()`

Crée un bouton de téléchargement dans l'interface.

### **Fonction&#x20;**`downloadHandler()`

Définit ce qui doit se produire lorsque l'utilisateur clique sur le bouton de téléchargement.

### **Fonction&#x20;**`write.csv()`

Permet d'enregistrer un tableau au format CSV.

Exemple :

```
write.csv(
  donnees,
  "resultats.csv",
  row.names = FALSE
)
```

`row.names = FALSE` évite d'ajouter une colonne supplémentaire contenant les numéros des lignes.

# **8. Les fonctions importantes utilisées dans le projet**

Cette section regroupe les fonctions rencontrées dans le code.

## **8.1 Fonctions de base de R**

Ces fonctions appartiennent à R et ne nécessitent pas de bibliothèque externe particulière.

| Fonction           | Utilité                                               |
| ------------------ | ----------------------------------------------------- |
| `function()`       | Créer une fonction                                    |
| `if`               | Tester une condition                                  |
| `else`             | Définir une alternative                               |
| `for`              | Répéter des instructions                              |
| `return()`         | Retourner un résultat                                 |
| `c()`              | Créer un vecteur                                      |
| `is.numeric()`     | Vérifier si une variable est numérique                |
| `is.na()`          | Détecter les valeurs manquantes                       |
| `mean()`           | Calculer la moyenne                                   |
| `median()`         | Calculer la médiane                                   |
| `min()`            | Calculer le minimum                                   |
| `max()`            | Calculer le maximum                                   |
| `sd()`             | Calculer l'écart-type                                 |
| `var()`            | Calculer la variance                                  |
| `sum()`            | Calculer une somme                                    |
| `round()`          | Arrondir une valeur                                   |
| `nrow()`           | Compter les lignes                                    |
| `ncol()`           | Compter les colonnes                                  |
| `names()`          | Récupérer les noms des colonnes                       |
| `data.frame()`     | Créer un tableau                                      |
| `head()`           | Afficher les premières lignes                         |
| `str()`            | Examiner la structure d'un objet                      |
| `table()`          | Compter les occurrences                               |
| `lapply()`         | Appliquer une fonction à plusieurs éléments           |
| `vapply()`         | Appliquer une fonction avec un résultat attendu       |
| `rbind()`          | Combiner des tableaux par lignes                      |
| `do.call()`        | Appeler une fonction à partir d'une liste d'arguments |
| `paste()`          | Assembler des chaînes de caractères                   |
| `tolower()`        | Convertir un texte en minuscules                      |
| `complete.cases()` | Identifier les observations complètes                 |
| `cor()`            | Calculer une corrélation                              |
| `tryCatch()`       | Gérer les erreurs                                     |
| `read.csv()`       | Lire un fichier CSV                                   |
| `write.csv()`      | Exporter un fichier CSV                               |
| `object.size()`    | Estimer la taille d'un objet en mémoire               |
| `as.data.frame()`  | Convertir un objet en tableau                         |
| `is.finite()`      | Vérifier qu'une valeur est finie                      |

## **8.2 Fonctions de Shiny**

| Fonction               | Utilité                              |
| ---------------------- | ------------------------------------ |
| `fluidPage()`          | Créer une page web adaptable         |
| `navbarPage()`         | Créer une navigation par menus       |
| `tabPanel()`           | Créer une page dans la navigation    |
| `titlePanel()`         | Ajouter un titre                     |
| `fileInput()`          | Importer un fichier                  |
| `selectInput()`        | Créer une liste de sélection         |
| `radioButtons()`       | Créer des choix par boutons radio    |
| `checkboxInput()`      | Créer une case à cocher              |
| `actionButton()`       | Créer un bouton d'action             |
| `textInput()`          | Créer un champ de texte              |
| `textOutput()`         | Créer une zone de texte dynamique    |
| `verbatimTextOutput()` | Afficher du texte préformaté         |
| `plotOutput()`         | Créer une zone graphique             |
| `DTOutput()`           | Créer une zone de tableau interactif |
| `uiOutput()`           | Créer une zone d'interface dynamique |
| `downloadButton()`     | Créer un bouton de téléchargement    |
| `reactiveVal()`        | Stocker une valeur réactive          |
| `reactive()`           | Créer une expression réactive        |
| `observe()`            | Surveiller les changements           |
| `observeEvent()`       | Réagir à un événement                |
| `renderUI()`           | Générer une interface dynamique      |
| `renderText()`         | Générer un texte                     |
| `renderPrint()`        | Générer une sortie textuelle         |
| `renderPlot()`         | Générer un graphique                 |
| `renderDT()`           | Générer un tableau interactif        |
| `req()`                | Vérifier qu'une valeur existe        |
| `validate()`           | Valider un résultat                  |
| `need()`               | Vérifier une condition               |
| `updateSelectInput()`  | Modifier les choix d'une liste       |
| `showNotification()`   | Afficher une notification            |
| `downloadHandler()`    | Gérer un téléchargement              |
| `shinyApp()`           | Lancer l'application                 |

## **8.3 Fonctions de readxl**

| Fonction         | Utilité                               |
| ---------------- | ------------------------------------- |
| `read_excel()`   | Lire un fichier Excel                 |
| `excel_sheets()` | Récupérer les noms des feuilles Excel |

## **8.4 Fonctions de DT**

| Fonction      | Utilité                                      |
| ------------- | -------------------------------------------- |
| `datatable()` | Transformer un tableau en tableau interactif |
| `renderDT()`  | Générer un tableau interactif                |
| `DTOutput()`  | Définir son emplacement dans l'interface     |

## **8.5 Fonctions de ggplot2**

| Fonction           | Utilité                                                     |
| ------------------ | ----------------------------------------------------------- |
| `ggplot()`         | Initialiser un graphique                                    |
| `aes()`            | Associer les variables aux axes et aux propriétés visuelles |
| `geom_histogram()` | Créer un histogramme                                        |
| `geom_bar()`       | Créer un graphique en barres                                |
| `geom_boxplot()`   | Créer une boîte à moustaches                                |
| `geom_point()`     | Créer un nuage de points                                    |
| `geom_smooth()`    | Ajouter une courbe de tendance                              |
| `labs()`           | Définir les titres et les axes                              |
| `theme_minimal()`  | Appliquer un thème minimaliste                              |
| `theme()`          | Personnaliser le style                                      |
| `element_text()`   | Personnaliser les éléments textuels                         |

# **9. Comment fonctionne l'application du début à la fin ?**

Voici le parcours normal d'un utilisateur.

1. Il ouvre l'application.
2. Il arrive sur la page Accueil.
3. Il se rend sur la page Importation.
4. Il sélectionne un fichier CSV ou Excel.
5. L'application lit le fichier et stocke les données.
6. Le Dashboard présente les informations générales.
7. La page Exploration affiche le contenu du fichier.
8. La page Statistiques calcule les indicateurs descriptifs.
9. La page Visualisations génère les graphiques.
10. La page Relations permet d'étudier les relations entre variables.
11. La page Exportation permet de récupérer les résultats.

## **Schéma simplifié**

```
        UTILISATEUR
             |
             v
       IMPORTATION
             |
             v
      LECTURE DU FICHIER
             |
             v
       STOCKAGE REACTIF
             |
     +-------+-------+
     |       |       |
     v       v       v
 DASHBOARD EXPLORATION STATISTIQUES
     |       |       |
     +-------+-------+
             |
             v
       VISUALISATIONS
             |
             v
          RELATIONS
             |
             v
         EXPORTATION
```

# **10. Pourquoi l'application peut-elle travailler avec différents fichiers ?**

L'application n'est pas conçue pour analyser uniquement un jeu de données particulier.

Elle utilise une logique générale :

1. Importer un fichier.
2. Lire automatiquement ses colonnes.
3. Identifier les types des variables.
4. Adapter les sélections disponibles.
5. Effectuer les calculs selon les variables sélectionnées.
6. Générer les visualisations correspondantes.

Par exemple, elle peut être utilisée avec :

- Des données sur les films.
- Des données sur les étudiants.
- Des données commerciales.
- Des données financières.
- Des données médicales anonymisées.
- Des données démographiques.
- Des données scientifiques.

Cependant, toutes les analyses ne sont pas adaptées à tous les fichiers. Par exemple, une corrélation nécessite des variables numériques exploitables.

# **11. Comment ajouter le projet à GitHub ?**

## **Étape 1 : Créer un dépôt**

Sur GitHub, créer un nouveau repository.

Exemple de nom :

```
application-shiny-statistique
```

## **Étape 2 : Ajouter les fichiers**

Ajouter :

```
app.R
README.md
.gitignore
```

## **Étape 3 : Exemple de fichier .gitignore**

Créer un fichier nommé `.gitignore` contenant :

```
.Rhistory
.RData
.Ruserdata
.Rproj.user/
.Renviron
```

Ce fichier évite d'ajouter certains fichiers temporaires ou locaux au dépôt.

## **Étape 4 : Ajouter les fichiers avec Git**

Dans un terminal ouvert dans le dossier du projet :

```
git init
git add .
git commit -m "Initialisation du projet Shiny"
git branch -M main
git remote add origin URL_DU_REPOSITORY
git push -u origin main
```

Remplacer `URL_DU_REPOSITORY` par l'adresse réelle du dépôt GitHub.

# **12. Améliorations possibles**

Plusieurs améliorations peuvent être ajoutées dans les prochaines versions :

- Ajouter une gestion avancée des valeurs manquantes.
- Ajouter davantage de graphiques statistiques.
- Ajouter des filtres interactifs.
- Ajouter une matrice de corrélation.
- Ajouter une analyse des valeurs aberrantes.
- Ajouter l'exportation en Excel et PDF.
- Ajouter une gestion avancée des fichiers volumineux.
- Ajouter une page de documentation directement dans l'application.
- Ajouter des tests automatiques pour vérifier les principales fonctionnalités.

# **13. Conclusion**

Ce projet permet de mettre en pratique plusieurs notions importantes du langage R et du développement d'applications interactives.

Il combine la programmation R, la manipulation de données, les statistiques descriptives, la visualisation et le développement web avec Shiny.

L'objectif principal est de proposer un outil générique qui permet à un utilisateur d'importer ses propres données et de réaliser plusieurs analyses sans devoir écrire du code R.

Le projet constitue également une introduction pratique à Shiny pour les étudiants qui souhaitent comprendre comment construire une application web interactive à partir de R.

# **14. Références et documentation officielle**

Pour approfondir les notions utilisées dans le projet :

- Documentation officielle de R : [https://www.r-project.org/](https://www.r-project.org/?utm_source=chatgpt.com)
- Documentation Shiny : [https://shiny.posit.co/r/getstarted/shiny-basics/](https://shiny.posit.co/r/getstarted/shiny-basics/?utm_source=chatgpt.com)
- Documentation readxl : [https://readxl.tidyverse.org/](https://readxl.tidyverse.org/?utm_source=chatgpt.com)
- Documentation DT : [https://rstudio.github.io/DT/](https://rstudio.github.io/DT/?utm_source=chatgpt.com)
- Documentation ggplot2 : [https://ggplot2.tidyverse.org/](https://ggplot2.tidyverse.org/?utm_source=chatgpt.com)
- Documentation dplyr : [https://dplyr.tidyverse.org/](https://dplyr.tidyverse.org/?utm_source=chatgpt.com)
- Documentation Git : [https://git-scm.com/doc](https://git-scm.com/doc?utm_source=chatgpt.com)
- Documentation GitHub : [https://docs.github.com/](https://docs.github.com/?utm_source=chatgpt.com)
