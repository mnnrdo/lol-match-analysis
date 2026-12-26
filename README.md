# 723 parties de League of Legends pour mesurer ma progression

**En Support en Normal Draft, mon score de vision par minute a augmenté de 43 %. Est-ce que je joue mieux, ou est-ce que le jeu a changé ?** En 21 mois, je suis passée d’un mode rapide à des parties plus classiques, et une mise à jour a modifié la façon dont ce score se gagne. Comparer simplement mes premières et mes dernières parties aurait mélangé ces trois phénomènes.

[Explorer la page interactive](https://mnnrdo.github.io/lol-match-analysis/) · [Lire le rapport illustré](reports/lol_analysis_report.md) · [Consulter le code R](analysis/lol_analysis.Rmd) · [English summary](SUMMARY_EN.md)

## Ce que les parties racontent

**L’écart de vision se réduit quand je tiens compte de la date de mise à jour.** Sur 338 parties jouées en Support en Normal Draft, mon score moyen passe de 1,29 à 1,84 point par minute entre la première et la dernière période. À compte égal, l’écart est de **+0,52** (intervalle à 95 % de +0,39 à +0,65). La [version 26.1](https://www.leagueoflegends.com/fr-fr/news/game-updates/patch-26-1-notes/) a changé les règles : certaines balises révèlent une zone plus large et rapportent plus de points. Quand je distingue les parties jouées avant et après le 8 janvier 2026 (heure de Paris), l’écart tombe à **+0,17** (−0,11 à +0,45), trop peu pour conclure. D’autres changements à cette date peuvent aussi jouer. Pour 30 minutes de jeu, l’écart de balises posées vaut **+3,13** (+1,61 à +4,64) à compte égal et **+4,42** (+1,42 à +7,42) avec l’indicateur de mise à jour.

**Le Support adverse me sert de repère.** Il joue la même partie, avec les mêmes règles et la même durée. En première période, nos scores de vision sont presque identiques (écart de +0,01). En dernière période, le mien le dépasse de **0,22** point par minute (0,07 à 0,36). D’une période à l’autre, mon avance augmente de 0,18 à compte égal (−0,03 à +0,39). L’intervalle contient encore zéro.

**L’écart entre victoires et défaites change de signe quand je sépare les modes.** Toutes parties confondues, la médiane de l’or par minute est légèrement plus basse dans mes victoires. Elle y est plus élevée dans chacun des deux groupes du tableau.

| Parties | Nombre | Médiane de l’or par minute en cas de victoire | En cas de défaite | Écart des médianes |
|---|---:|---:|---:|---:|
| Ensemble | 723 | 329,60 | 336,05 | −6,45 |
| Draft et classées | 449 | 292,25 | 263,80 | +28,45 |
| Swiftplay | 274 | 547,70 | 504,00 | +43,70 |

En Swiftplay, je reçois plus d’or par minute. Ce mode représente 41 % de mes défaites et 35 % de mes victoires.

![Les 783 parties collectées, les exclusions et la part de chaque file de jeu au fil des quatre périodes](reports/figures/fig00_audit_confounders-1.png)

**Après deux défaites de suite, je ne constate pas de baisse nette de mon taux de victoire.** À partir de la troisième partie d’une session, j’ai gagné 34 parties sur 68 après au moins deux défaites consécutives, contre 113 sur 233 dans les autres cas. Cette comparaison porte uniquement sur les sessions que j’ai poursuivies. Elle ne permet pas de décider s’il fallait s’arrêter.

**Ma quête de Support est terminée plus tôt.** L’objet de départ du Support évolue quand il rapporte de l’or, jusqu’à la fin de sa quête. En Normal Draft, la moitié de mes quêtes est finie à 13:18 en dernière période, contre 15:46 en première. Pour le Support adverse, cette durée ne change presque pas : 13:50 contre 13:49. L’écart moyen évolue de **2,4 minutes** en ma faveur (1,7 à 3,2). L’estimation reste proche après ajustement sur le champion et le compte : 2,3 minutes (1,4 à 3,2). Je ne sais pas pourquoi j’accélère.

## Comment j’ai mené l’étude

1. **Choisir les parties à comparer.** J’ai réuni 783 parties de mes deux comptes avec l’API Match-v5 de Riot. Le champ <code>gameMode</code> indique Swiftplay pour 32 parties contre l’ordinateur. J’ai pu les écarter grâce au numéro de file. J’ai aussi exclu 23 parties écourtées et 5 parties en ARAM, un mode qui se joue sur une autre carte. Il reste 723 parties entre joueurs sur la Faille de l’invocateur, dont 604 en Support.
2. **Comparer des situations proches.** J’ai distingué quatre phases séparées par des pauses de plus de 30 jours. J’ai aussi délimité 244 sessions. Une nouvelle session commence quand plus de trois heures séparent les débuts de deux parties consécutives retenues. Dans les régressions principales, le calcul des erreurs-types tient compte des liens entre parties d’une même session.
3. **Tester les résultats sur une période ultérieure.** J’ai ajusté une régression logistique sur les 564 premières parties, puis je l’ai testée sur les 159 dernières. L’AUC mesure la capacité du modèle à distinguer victoires et défaites. Elle atteint **0,862**. Le score de Brier mesure l’erreur sur les probabilités estimées. Il vaut **0,151**. Le modèle utilise les statistiques finales de chaque partie. Je ne peux donc pas m’en servir pour prévoir l’issue pendant le jeu.

Le [rapport complet](reports/lol_analysis_report.md) détaille les comparaisons entre champions, les objets, les objectifs et la position des combats. J’ai examiné les chronologies de 198 parties jouées en Support. Dans 195 de ces parties, j’ai pu localiser 3 428 événements au total, en comptant mes morts, mes éliminations et mes aides.

## Parcourir le projet

| Pour comprendre… | Fichier |
|---|---|
| Le nettoyage et les variables | [Extraction des indicateurs](R/json_to_dataset.R) et [fusion des comptes](R/merge_accounts.R) |
| Les hypothèses, modèles et figures | [Étude R Markdown](analysis/lol_analysis.Rmd) |
| Les calculs de la page interactive | [Générateur R](R/build_site.R) |
| Les tables publiées et leur lecture | [Tables de l’étude](R/study_data.R) |
| Mes adversaires et les champions bannis | [Extraction](R/extract_lobby.R) et [comparaisons](R/build_matchups.R) |
| Qui j’élimine et qui m’élimine | [Collecte des éliminations](R/extract_victims.R) |
| La quête de Support et les sbires | [Collecte](R/extract_quest.R) et [calculs](R/build_quest.R) |
| Les textes de la page | [Contenu par question et par profil](analysis/site_content.js) |
| Les graphiques et filtres | [Graphiques](analysis/site_charts.js), [interactions](analysis/site.js) et [HTML](analysis/site_template.html) |

## Reproduire les calculs

Le rendu du rapport utilise R, Pandoc et les paquets ci-dessous. Une fois les tables de l’étude dans `data/`, ouvrez R à la racine du dépôt et exécutez le code suivant.

```r
paquets <- c("rmarkdown", "knitr", "dplyr", "tidyr", "ggplot2", "lubridate",
             "broom", "car", "scales", "patchwork", "forcats", "rstatix",
             "httr", "jsonlite")
manquants <- setdiff(paquets, rownames(installed.packages()))
if (length(manquants)) install.packages(manquants)

rmarkdown::render("analysis/lol_analysis.Rmd",
                  output_format = "github_document",
                  output_file = "lol_analysis_report.md",
                  output_dir = "reports")
```

Pour reconstruire la page interactive, lancez `Rscript R/build_site.R` dans un terminal à la racine du dépôt. La commande crée une page autonome dans `output/site.html` et la version à publier dans `output/web/`.

Le rendu régénère le rapport et les figures. Il ne contacte pas l’API Riot. La collecte de nouvelles parties est une opération distincte. Les fichiers de configuration, clés et exports personnels doivent rester privés.

## Analyser vos propres parties

`Rscript run_my_analysis.R` télécharge votre historique avec votre clé Riot et crée un tableau de bord local dans `output/`. Chaque rôle joué au moins 20 fois a sa propre analyse. Avec 51 % de parties en Mid et 49 % en ADC, vous passez de l’une à l’autre en haut de la page, ou vous affichez tous les rôles ensemble.

## Portée et confidentialité

Les observations viennent de mon historique personnel. Les changements de rôle, d’équipement et de contexte limitent les comparaisons entre périodes. Une association observée ne suffit pas à démontrer qu’un choix de jeu provoque une victoire.

Les pseudos et les identifiants de Riot ont été remplacés par des alias. J’ai aussi retiré la date et l’heure exactes des parties, ainsi que mes points de classement. Les tables gardent le mois, le jour de la semaine et l’heure entière, qui suffisent aux analyses. Il reste possible de rapprocher le détail de mes parties d’un autre historique. Ces résultats ne permettent pas d’évaluer les autres joueurs.

## Sources et crédits

Données de jeu issues des API Riot Games Match-v5 et League-v4. Médianes de vision par rang issues de [Fogbreak](https://fogbreak.eu/numbers-by-rank/vision-score/) (CC BY 4.0). Noms des objets issus de [Data Dragon](https://developer.riotgames.com/docs/lol#data-dragon). Fond de carte de la Faille de l’invocateur © Riot Games. Les graphiques statistiques sont produits dans R avec ggplot2. Les données et ressources de Riot restent soumises aux [conditions de Riot Games](https://developer.riotgames.com/terms).

lol-match-analysis isn't endorsed by Riot Games and doesn't reflect the views or opinions of Riot Games or anyone officially involved in producing or managing Riot Games properties. Riot Games, and all associated properties are trademarks or registered trademarks of Riot Games, Inc.

lol-match-analysis was created under Riot Games' [Legal Jibber Jabber](https://www.riotgames.com/en/legal) policy using assets owned by Riot Games. Riot Games does not endorse or sponsor this project.
