Mon parcours sur League of Legends
================
Étude statistique en R · 783 parties · 7 axes · 21 figures ggplot2
22 décembre 2026

- [Ce que j’ai appris](#ce-que-jai-appris)
  - [Six résultats à retenir](#six-résultats-à-retenir)
  - [Repères de lecture](#repères-de-lecture)
- [Quelles parties ai-je retenues ?](#quelles-parties-ai-je-retenues-)
- [Axe 1. Mon parcours en quatre
  phases](#axe-1-mon-parcours-en-quatre-phases)
  - [Combien de parties ai-je jouées chaque mois
    ?](#combien-de-parties-ai-je-jouées-chaque-mois-)
  - [Quelles mesures varient entre les phases
    ?](#quelles-mesures-varient-entre-les-phases-)
  - [Quel est le niveau des neuf autres comptes
    ?](#quel-est-le-niveau-des-neuf-autres-comptes-)
  - [Que reste-t-il de l’écart de vision après la mise à jour 26.1
    ?](#que-reste-t-il-de-lécart-de-vision-après-la-mise-à-jour-261-)
  - [Expérience du champion ou parties jouées
    ?](#expérience-du-champion-ou-parties-jouées-)
- [Axe 2. Est-ce que je gagne moins souvent après deux défaites
  ?](#axe-2-est-ce-que-je-gagne-moins-souvent-après-deux-défaites-)
- [Axe 3. Comment reconnaître mes victoires dans les bilans de fin de
  partie
  ?](#axe-3-comment-reconnaître-mes-victoires-dans-les-bilans-de-fin-de-partie-)
  - [L’or par minute selon le mode de
    jeu](#lor-par-minute-selon-le-mode-de-jeu)
  - [Quel lien entre vision et victoire
    ?](#quel-lien-entre-vision-et-victoire-)
  - [Comment le modèle se comporte-t-il sur des parties ultérieures
    ?](#comment-le-modèle-se-comporte-t-il-sur-des-parties-ultérieures-)
- [Axe 4. Début de partie, combats et contrôle de la
  carte](#axe-4-début-de-partie-combats-et-contrôle-de-la-carte)
  - [Comment mes trois scores évoluent-ils
    ?](#comment-mes-trois-scores-évoluent-ils-)
  - [Vision et objectifs](#vision-et-objectifs)
  - [Est-ce que je gagne plus souvent après un début actif
    ?](#est-ce-que-je-gagne-plus-souvent-après-un-début-actif-)
  - [Évolution de sept indicateurs entre les phases 1 et
    4](#évolution-de-sept-indicateurs-entre-les-phases-1-et-4)
- [Axe 5. Quel est le rang visible des autres joueurs en Solo/Duo
  ?](#axe-5-quel-est-le-rang-visible-des-autres-joueurs-en-soloduo-)
- [Axe 6. Mes cinq champions les plus
  joués](#axe-6-mes-cinq-champions-les-plus-joués)
  - [Taux de victoire selon le champion et la durée
    finale](#taux-de-victoire-selon-le-champion-et-la-durée-finale)
  - [Quel profil se dégage pour chaque champion
    ?](#quel-profil-se-dégage-pour-chaque-champion-)
- [Axe 7. Mes choix d’équipement et les
  chronologies](#axe-7-mes-choix-déquipement-et-les-chronologies)
  - [À quelle fréquence est-ce que je termine avec le Brouilleur
    oraculaire
    ?](#à-quelle-fréquence-est-ce-que-je-termine-avec-le-brouilleur-oraculaire-)
  - [Quels objets figurent dans mes inventaires de fin de partie
    ?](#quels-objets-figurent-dans-mes-inventaires-de-fin-de-partie-)
  - [Quand ai-je pris le Brouilleur et où se déroulent les combats
    ?](#quand-ai-je-pris-le-brouilleur-et-où-se-déroulent-les-combats-)
  - [Où se concentrent les combats ?](#où-se-concentrent-les-combats-)
- [Ce que je retiens](#ce-que-je-retiens)

# Ce que j’ai appris

<div class="case-box">

En Support, dans la file *Normal Draft*, je suis passée de **1,29 à 1,84
point de vision par minute** entre les phases 1 et 4. Entre-temps, Riot
a modifié les règles de vision. Pour suivre mes habitudes de jeu, j’ai
aussi compté les balises que je pose.

J’ai recueilli **783 parties** sur deux comptes avec l’API Match-v5 de
Riot. J’en ai retenu **723 PvP** (joueur contre joueur), réparties sur
**244 sessions** et quatre phases. J’ai aussi étudié **198
chronologies** de parties en Support et **3 428 événements** de combat.

</div>

Les calculs et les graphiques sont détaillés dans le [code R
Markdown](../analysis/lol_analysis.Rmd).

## Six résultats à retenir

1.  **Vision.** Sur 338 parties en Support et en Normal Draft, j’estime
    l’écart entre les phases 4 et 1 à +0,52 point par minute à compte
    égal. Avec un indicateur pour la mise à jour 26.1, l’écart est de
    +0,17 (intervalle de confiance à 95 % de −0,11 à +0,45). Pour 30
    minutes de jeu, je pose respectivement **3,13 et 4,42 balises de
    plus** selon le modèle.
2.  **Sélection des parties.** Le numéro de file m’a permis de repérer
    **32 parties contre l’IA** que Riot avait rangées dans la catégorie
    Swiftplay du champ `gameMode`. J’en ai gagné 31.
3.  **Séries de défaites.** À partir de la troisième partie d’une
    session, j’ai gagné 34 fois sur 68 après au moins deux défaites de
    suite et 113 fois sur 233 sinon. Je ne détecte pas de baisse nette.
4.  **Classification des victoires.** Avec les bilans de fin de partie,
    mon modèle atteint une **AUC de 0,862**, une **pente de calibration
    de 0,97** et un **score de Brier de 0,151** sur les 159 parties de
    la phase 4.
5.  **Champions.** Mes cinq champions les plus joués représentent 632
    parties sur 723. Avec Ahri, j’ai gagné 15 fois sur 23 avant 32
    minutes et 3 fois sur 20 à partir de 32 minutes. J’ai choisi cette
    comparaison après avoir examiné les résultats.
6.  **Équipement.** En Support, j’ai terminé 52,9 % de mes parties avec
    le Brouilleur oraculaire en phase 1. En Normal Draft, cette
    proportion atteignait déjà 83 %. La répartition des files compte
    dans la comparaison.

## Repères de lecture

| Terme | Sens dans cette étude |
|----|----|
| Faille de l’Invocateur | Carte où deux équipes de cinq s’affrontent sur trois voies et dans la jungle. |
| File de jeu | Je distingue le mode accéléré *Swiftplay* et trois files classiques, *Normal Draft*, *Ranked Solo/Duo* et *Ranked Flex*. Les deux dernières sont classées. |
| Support | C’est mon rôle dans 83,5 % des parties PvP. Je protège mes alliés et je surveille la carte à l’aide de balises. |
| KDA et CS | Pour le KDA, je divise mes éliminations et mes aides cumulées par mon nombre de morts, ou par 1 si je ne suis pas morte. Le CS compte les sbires et les monstres tués. |
| Vision | Le score de vision tient compte entre autres des balises posées et détruites. Une balise révèle les alentours. |
| Rapport de cotes (OR) | Si ma probabilité de victoire vaut *p*, ma cote vaut *p* / (1 − *p*). Un rapport de 1 indique des cotes égales. |
| Incertitude | Les intervalles de confiance (IC) sont à 95 %. Les intervalles de Wilson et les tests simples traitent chaque partie séparément. Pour les régressions, je regroupe les erreurs-types par session (CR1). |

# Quelles parties ai-je retenues ?

Je garde les files 400, 420, 440 et 480. J’écarte les parties de moins
de cinq minutes ou signalées comme abandonnées très tôt, ainsi que les
parties contre l’ordinateur et celles du mode ARAM. Je compare ensuite
les files selon la phase.

<img src="../reports/figures/fig00_audit_confounders-1.png" style="display: block; margin: auto;" />

**À gauche**, les pourcentages indiquent la part de victoires. En phase
1, j’ai gagné 130 des 280 parties retenues (46,4 %). Si j’incluais les
28 parties contre l’IA de cette phase, le taux passerait à 51,0 %.

**À droite**, le Swiftplay représente 61 % de mes parties en phase 1. En
phase 4, j’ai joué 157 parties sur 159 en Draft ou en classées. Selon la
question, je fixe la file ou je l’intègre au modèle. Pour la
classification, je distingue les parties classiques du Swiftplay.

------------------------------------------------------------------------

# Axe 1. Mon parcours en quatre phases

## Combien de parties ai-je jouées chaque mois ?

Je démarre une nouvelle phase quand **plus de 30 jours** séparent deux
débuts de partie parmi les 783 parties recueillies. Pour les sessions,
je me limite aux 723 parties PvP retenues. Une nouvelle session commence
quand plus de trois heures séparent deux débuts de partie successifs.

Je reprends les phases et sessions calculées avant l’anonymisation. Les
données publiques conservent le mois et l’ordre des parties. Je
n’utilise aucune date reconstituée pour calculer des durées.

<img src="../reports/figures/fig01_timeline_phases-1.png" style="display: block; margin: auto;" />

<div class="guide-box">

Chaque barre compte les parties d’un mois. Sa couleur indique la phase.
Une pause de plus de 30 jours peut s’étendre sur deux mois sans laisser
de mois entièrement vide.

</div>

| Phase | N | Période | Victoires (%) | IC 95 % (Wilson) | % Draft | N Flex | KDA méd. | Vision/min méd. | Dégâts/min méd. |
|:---|---:|:---|---:|:---|:---|---:|---:|---:|---:|
| Phase 1 | 280 | 2025-02 à 2025-07 | 46,4 | \[40,7 à 52,3\] | 39 % | 0 | 2,40 | 0,65 | 203 |
| Phase 2 | 247 | 2025-08 à 2026-04 | 52,6 | \[46,4 à 58,8\] | 53 % | 6 | 3,67 | 1,25 | 284 |
| Phase 3 | 37 | 2026-05 à 2026-07 | 59,5 | \[43,5 à 73,7\] | 84 % | 4 | 2,17 | 1,89 | 432 |
| Phase 4 | 159 | 2026-08 à 2026-11 | 50,9 | \[43,2 à 58,6\] | 74 % | 26 | 4,00 | 1,72 | 356 |

Synthèse descriptive des 4 phases de jeu PvP.

| Fenêtre testée | N (reprises) | Victoires à la reprise | Victoires ensuite | Fisher p |
|:---|---:|:---|:---|---:|
| 5 premières parties / reprise | 15 | 46,7 % | 52,8 % | 0,794 |
| 10 premières parties / reprise | 30 | 70 % | 51,3 % | 0,058 |
| 15 premières parties / reprise | 45 | 64,4 % | 51,3 % | 0,115 |
| 20 premières parties / reprise | 60 | 65 % | 50,7 % | 0,051 |

Taux de victoire après les trois pauses de plus de 30 jours.

<div class="limit-box">

**Après une pause**, j’ai gagné 7 des 15 premières parties si je retiens
cinq parties par reprise (46,7 %), et 21 sur 30 si j’en retiens dix
(70,0 %). Avec trois reprises seulement et des résultats aussi sensibles
au nombre de parties retenues, je ne peux pas conclure à une baisse de
niveau.

</div>

## Quelles mesures varient entre les phases ?

Je compare les distributions avec le test de Kruskal-Wallis, puis les
phases deux à deux avec le test de Dunn. Pour chaque indicateur,
j’applique la correction de Holm aux comparaisons entre phases.

<img src="../reports/figures/fig02_violin_phases-1.png" style="display: block; margin: auto;" />

<div class="guide-box">

Plus le tracé est large, plus les parties se concentrent autour de cette
valeur. La boîte blanche contient la moitié centrale des observations.
Le trait noir indique la médiane. Pour le graphique seulement, je
plafonne le KDA à 15.

</div>

| Métrique | Méd. P1 | Méd. P2 | Méd. P3 | Méd. P4 | Kruskal-Wallis H | p (global) | Dunn-Holm P1 contre P4 |
|:---|---:|---:|---:|---:|---:|:---|:---|
| Vision / min | 0,65 | 1,25 | 1,89 | 1,72 | 205,6 | 2,61e-44 | 1,19e-35 |
| KDA | 2,40 | 3,67 | 2,17 | 4,00 | 29,9 | 1,47e-06 | 4,96e-04 |
| Dégâts / min | 202,60 | 283,70 | 432,10 | 355,70 | 65,1 | 4,72e-14 | 2,36e-12 |
| CS / min | 0,66 | 0,72 | 1,03 | 1,71 | 74,6 | 4,52e-16 | 1,11e-15 |
| Niveau des autres comptes | 137,05 | 168,30 | 212,60 | 178,60 | 45,9 | 5,97e-10 | 5,40e-07 |

Tests de Kruskal-Wallis et comparaisons par paires de Dunn (correction
de Holm) entre Phase 1 et Phase 4.

Entre les phases 1 et 4, les cinq médianes augmentent. La médiane du
score de vision passe de 0,65 à 1,72 point par minute et celle des
dégâts de 203 à 356 par minute. Les différences de distribution sont
nettes (Dunn-Holm, *p* \< 0,001). Le taux de victoire varie moins
nettement entre les phases (χ², *p* = 0,323). Ces comparaisons mélangent
plusieurs rôles et files.

## Quel est le niveau des neuf autres comptes ?

Le niveau d’un compte reflète l’expérience accumulée dans le jeu. Il se
distingue du rang en partie classée. Je compare les phases 4 et 1 avec
quatre régressions linéaires. Je tiens d’abord compte du mode et du
rôle, puis de la file précise et du rôle. J’ajoute ensuite le compte
utilisé. Enfin, je me limite au Normal Draft.

<img src="../reports/figures/fig03_lobby_sensitivity-1.png" style="display: block; margin: auto;" />

<div class="guide-box">

À gauche, je trace une courbe lissée par phase, dans l’ordre des
parties. À droite, chaque ligne donne l’écart estimé entre les phases 4
et 1. Si l’intervalle traverse zéro, les résultats restent compatibles
avec un écart nul.

</div>

J’ai joué 26 parties en Ranked Flex en phase 4 et aucune en phase 1. À
phase, rôle et compte comparables, le niveau moyen des autres comptes
est supérieur de 274 niveaux en Flex par rapport au Draft. L’écart entre
les phases 4 et 1 passe de +90,3 niveaux avec le mode à +49,0 avec la
file exacte, puis à +39,3 avec le compte. En Normal Draft seul, l’écart
de +20,8 reste incertain.

## Que reste-t-il de l’écart de vision après la mise à jour 26.1 ?

Depuis la [mise à jour
26.1](https://www.leagueoflegends.com/fr-fr/news/game-updates/patch-26-1-notes/),
certaines balises révèlent une zone plus large et rapportent davantage
de points de vision. J’utilise l’indicateur public `apres_maj`, qui vaut
vrai à partir du **8 janvier 2026** inclus. La version effective de
chaque partie est inconnue.

| Mesure | Ajustée sur | Phase 4 − phase 1 | IC 95 % (CR1) | p |
|:---|:---|:---|:---|:---|
| Score de vision / min | compte | +0,52 | \[0,39 à 0,65\] | 1,04e-12 |
| Score de vision / min | compte et durée | +0,44 | \[0,32 à 0,56\] | 1,56e-11 |
| Score de vision / min | compte et mise à jour | +0,17 | \[-0,11 à 0,45\] | 0,2321 |
| Balises posées / 30 min | compte | +3,13 | \[1,61 à 4,64\] | 7,28e-05 |
| Balises posées / 30 min | compte et mise à jour | +4,42 | \[1,42 à 7,42\] | 0,0042 |
| Balises détruites / 30 min | compte | +1,24 | \[0,44 à 2,04\] | 0,0025 |
| Balises détruites / 30 min | compte et mise à jour | -0,32 | \[-1,79 à 1,16\] | 0,6717 |

Support Normal Draft, n = 338 parties, 142 sessions.

Seule la phase 2 comprend des parties des deux côtés de la mise à jour,
71 avant et 47 après. Le modèle suppose un décalage constant à partir de
cette date. Tout autre changement simultané, y compris dans mes
habitudes, se confond avec la mise à jour. Je ne peux donc pas lui
attribuer la différence entre +0,52 et +0,17.

Je suis passée de **17,4 à 20,8 balises posées pour 30 minutes**. Je
ramène le nombre de poses à 30 minutes dans chaque partie avant de
calculer la moyenne. À compte égal, l’écart est de +3,13 (IC de 1,61 à
4,64). Avec la mise à jour, il atteint +4,42 (IC de 1,42 à 7,42). La
recharge des balises a aussi changé. Leur fréquence de pose ne suffit
pas à juger la qualité de mes placements.

## Expérience du champion ou parties jouées ?

J’ai joué cinq champions au moins 30 fois chacun en Support, soit 547
parties. Je compte les parties jouées avec chaque champion dans ce rôle.
Je compare le score de vision pour chaque doublement de ce nombre. Le
premier modèle tient compte du champion, du compte, de la phase, de la
file et de la durée. Le second ajoute la position de la partie parmi
toutes mes parties PvP de la phase.

<img src="../reports/figures/fig04_champion_vs_general-1.png" style="display: block; margin: auto;" />

<div class="guide-box">

À gauche, je compare les moyennes observées. À droite, les deux
premières estimations portent sur un doublement du nombre de parties
avec le champion. La troisième porte sur 100 parties de plus dans la
phase, tous champions confondus.

</div>

L’écart estimé par doublement passe de +0,110 à +0,008 point de vision
par minute quand je tiens compte de ma position dans la phase. Avec
l’indicateur de mise à jour en plus, il vaut +0,005. Ces deux formes
d’expérience s’accumulent en même temps. Mes données distinguent mal
leurs contributions.

------------------------------------------------------------------------

# Axe 2. Est-ce que je gagne moins souvent après deux défaites ?

Je commence à la troisième partie d’une session, la première où je peux
déjà avoir perdu deux fois de suite. Ma régression logistique tient
compte de la position dans la session, de la file, de la phase, du rôle
et du compte.

En complément, je compare les taux de victoire après un ou deux
résultats consécutifs sur tout l’historique. Ces suites se chevauchent
et peuvent traverser les limites des sessions. Je compare aussi le
nombre de séries observées au nombre attendu si les résultats étaient
indépendants.

<img src="../reports/figures/fig05_tilt_markov-1.png" style="display: block; margin: auto;" />

<div class="guide-box">

Les barres montrent les taux bruts, les traits noirs les intervalles de
Wilson et les pointillés la moyenne générale. À droite, les barres
incluent aussi les débuts de session. Seule l’estimation ajustée en
sous-titre commence à la troisième partie.

</div>

| Méthode | Estimation | p-valeur |
|:---|:---|:---|
| Après une victoire ou une défaite | 51,9 % contre 48,6 % | 0,4132 |
| Après chacune des quatre suites de deux résultats | Deux défaites 50,3 % · Deux victoires 56,1 % | 0,2796 |
| Fisher, au moins deux défaites en session (n = 68) | 50,0 % contre 50,2 % | 1,0000 |
| Test des séries de Wald-Wolfowitz | 350 séries obs. contre 362,5 att. (Z = -0,93, r1 = +0,033) | 0,3524 |
| Logit CR1 (toutes parties, ajusté file/phase/rôle/compte) | OR = 0,89 \[0,54 à 1,46\] | 0,6373 |
| Logit CR1 restreint aux parties de rang ≥ 3 (n = 301) | OR = 1,13 \[0,68 à 1,88\] | 0,6239 |

Synthèse des tests d’association entre séries de défaites et issue de la
partie suivante.

Je vérifie aussi si le choix du seuil de trois heures change la
conclusion. Je recalcule les sessions et les deux résultats précédents à
chaque seuil. Dans les données publiques, un intervalle absent indique
la première partie ou un écart de plus de douze heures.

| Seuil | Parties | Rapport de cotes | IC à 95 %       |
|:------|--------:|-----------------:|:----------------|
| 2 h   |     247 |             1,29 | \[0,74 à 2,26\] |
| 3 h   |     301 |             1,13 | \[0,68 à 1,88\] |
| 4 h   |     329 |             1,22 | \[0,76 à 1,95\] |

Avec le seuil de trois heures, à partir de la troisième partie, j’ai
gagné 34 parties sur 68 (50,0 %) après au moins deux défaites de suite,
contre 113 sur 233 (48,5 %) dans les autres cas. Le rapport de cotes
ajusté vaut 1,13. L’écart de score de vision par minute, ajusté sur la
file, la phase, le rôle et le compte, vaut -0,091.

<div class="limit-box">

**Limite.** Aux trois seuils, l’intervalle du rapport de cotes reste
compatible avec une baisse comme avec une hausse. Sur les 124 fois où ma
série a atteint ou dépassé deux défaites, j’ai rejoué 68 fois dans la
même session. Quand je me suis arrêtée, je ne peux pas savoir si
j’aurais gagné ensuite.

</div>

------------------------------------------------------------------------

# Axe 3. Comment reconnaître mes victoires dans les bilans de fin de partie ?

## L’or par minute selon le mode de jeu

En Swiftplay, ma médiane est de 528,8 pièces d’or par minute, contre
278,7 pour le Draft et les parties classées réunis. Le Swiftplay
représente 35 % de mes victoires et 41 % de mes défaites. Je compare les
médianes de chaque groupe et celles de l’ensemble des parties.

Les régressions logistiques répondent à une autre question. Elles
estiment le rapport de cotes de victoire pour dix pièces d’or de plus
par minute.

<img src="../reports/figures/fig06_simpson_gold-1.png" style="display: block; margin: auto;" />

<div class="guide-box">

Toutes parties confondues, la médiane de l’or par minute est légèrement
plus basse en victoire (−6,45 pièces). Elle est plus élevée en victoire
dans chaque groupe (+28,45 en Draft et en classées, +43,70 en
Swiftplay). La moyenne globale est aussi plus élevée en victoire
(+12,60).

</div>

## Quel lien entre vision et victoire ?

Je compare neuf indicateurs sur les 723 parties, un à un, avec le test
de Wilcoxon. Je corrige les valeurs de *p* pour tenir compte des
comparaisons multiples avec les méthodes de Benjamini-Hochberg (BH) et
de Holm. Je me limite ensuite à mes 604 parties en Support. J’estime le
rapport de cotes pour une hausse d’un écart-type du score de vision par
minute à file, phase, compte et durée comparables.

| Métrique | Méd. Victoires | Méd. Défaites | p brut | p ajusté (BH) | p ajusté (Holm) |
|:---|---:|---:|:---|:---|:---|
| KDA | 6,000 | 1,740 | 1,44e-60 | 1,30e-59 | 1,30e-59 |
| Morts / min | 0,078 | 0,168 | 1,17e-45 | 5,28e-45 | 9,38e-45 |
| CS / min | 0,780 | 0,985 | 9,50e-04 | 0,0028 | 0,0066 |
| Balises posées / min | 0,555 | 0,492 | 0,0030 | 0,0067 | 0,0178 |
| Or / min (brut) | 329,600 | 336,050 | 0,0155 | 0,0279 | 0,0774 |
| Vision / min | 1,239 | 1,115 | 0,0390 | 0,0585 | 0,1561 |
| Balises détruites / min | 0,055 | 0,044 | 0,1698 | 0,2183 | 0,5093 |
| Participation aux éliminations | 0,452 | 0,435 | 0,3716 | 0,4181 | 0,7432 |
| Dégâts / min | 255,400 | 269,000 | 0,5153 | 0,5153 | 0,7432 |

Comparaison univariée Victoires contre Défaites avec correction des
tests multiples (N = 723).

<img src="../reports/figures/fig07_vision_support-1.png" style="display: block; margin: auto;" />

Sur les 723 parties, je pose davantage de balises par minute en victoire
(*p* corrigé par Holm de 0,018). En Support, l’écart entre les médianes
équivaut à environ 1,3 balise pour 30 minutes. Dans le quart le plus
élevé de mes scores de vision, j’ai gagné 58,3 % de mes parties.
L’association ajustée reste incertaine.

## Comment le modèle se comporte-t-il sur des parties ultérieures ?

Le modèle A utilise la vision, la durée, le mode et le rôle. Le modèle B
ajoute le logarithme de 1 + KDA, les dégâts, les sbires et monstres tués
et l’or, ces trois derniers indicateurs étant mesurés par minute. Les
deux utilisent le bilan final. Je ne peux donc pas prévoir le résultat
en cours de partie avec ce modèle.

Je procède à deux vérifications.

1.  Je répartis les 244 sessions en dix groupes. Chaque groupe sert une
    fois de test. Je conserve la phase dans les modèles. Cette
    validation peut utiliser des parties futures pour classer des
    parties passées.
2.  J’entraîne les modèles sans la phase sur les 564 parties des phases
    1 à 3. Je les évalue sur les 159 parties suivantes, sans session
    commune. À chaque étape, je centre et réduis les variables
    numériques avec les moyennes et écarts-types de l’entraînement.

<img src="../reports/figures/fig08_forest_roc-1.png" style="display: block; margin: auto;" />

<img src="../reports/figures/fig09_temporal_calibration-1.png" style="display: block; margin: auto;" />

<div class="guide-box">

Le premier graphique montre les rapports de cotes sur les 723 parties,
puis les courbes ROC en validation croisée. L’AUC indique la fréquence à
laquelle le modèle attribue un score supérieur à une victoire dans une
paire victoire-défaite, en comptant les égalités pour moitié. Le modèle
avec phase obtient une AUC de 0,856. Le site utilise un autre tirage des
groupes et omet la phase (0,851).

</div>

Sur la **phase 4**, l’AUC du modèle B atteint **0,862**. Au seuil de 50
%, je classe correctement 120 parties sur 159 avec le KDA seul et 125
avec le modèle B. Celui-ci ajoute cinq statistiques, le mode et le rôle.
Seules deux parties de test sont en Swiftplay, contre 272 à
l’entraînement.

Sur le deuxième graphique, la diagonale représente l’accord entre les
probabilités estimées et les fréquences observées. La **pente de
calibration de 0,97** (IC de 0,60 à 1,34) reste imprécise. Le modèle
estime en moyenne 54,5 % de victoires pour 50,9 % observées. Le **score
de Brier**, moyenne des erreurs de probabilité au carré, passe de 0,253
avec le modèle A à **0,151** avec le modèle B. Une valeur plus basse
indique une erreur plus faible.

------------------------------------------------------------------------

# Axe 4. Début de partie, combats et contrôle de la carte

Je compare les indicateurs au sein de chaque rôle et je limite les
valeurs extrêmes à trois écarts-types. Je construis ensuite trois scores
et je les centre et réduis sur l’ensemble des parties. Ces scores
reflètent mes choix de pondération. Par exemple, le contrôle de la carte
accorde deux cinquièmes du poids à la vision et trois cinquièmes aux
objectifs (dragons, barons et tourelles).

## Comment mes trois scores évoluent-ils ?

<img src="../reports/figures/fig10_ingame_progression-1.png" style="display: block; margin: auto;" />

## Vision et objectifs

<img src="../reports/figures/fig11_macro_decomposition-1.png" style="display: block; margin: auto;" />

Le score de vision augmente au fil des parties, toutes files confondues.
Pour les objectifs, je ne distingue pas de tendance monotone nette (ρ =
−0,005). À droite, quatre lignes correspondent à un écart-type de plus
pour chaque score. Une autre ligne compare les phases 4 et 1. Cet écart
reste incertain (OR de 0,93, IC de 0,45 à 1,92).

Le rapport de cotes pour la vision passe de 0,71 à 1,24 quand j’ajoute
la durée finale au modèle. Cette durée dépend elle-même du déroulement
de la partie. Le sens de l’association est donc fragile.

## Est-ce que je gagne plus souvent après un début actif ?

Sur les 701 parties d’au moins 15 minutes, je compte mes éliminations et
aides précoces selon l’indicateur de Riot. Le fichier ne précise pas la
durée exacte de cette période. J’estime l’interaction entre ce nombre et
la durée finale à phase, compte, rôle et file comparables. Le seuil de
quatre actions, la médiane, sert uniquement au graphique.

<img src="../reports/figures/fig12_snowball_duration-1.png" style="display: block; margin: auto;" />

<div class="guide-box">

Les rubans représentent les intervalles de Wilson. Chaque tranche inclut
sa borne inférieure et exclut sa borne supérieure.

</div>

De 15 à moins de 20 minutes, j’ai gagné 52 parties sur 69 (75 %) après
au moins quatre actions précoces, contre 18 sur 52 (35 %) en dessous de
ce seuil. À partir de 35 minutes, j’ai gagné 51 % des parties dans les
deux groupes. Je ne peux pas en déduire qu’il faut écourter la partie.

## Évolution de sept indicateurs entre les phases 1 et 4

<img src="../reports/figures/fig13_dumbbell_p1_p4-1.png" style="display: block; margin: auto;" />

------------------------------------------------------------------------

# Axe 5. Quel est le rang visible des autres joueurs en Solo/Duo ?

Sur mon compte principal, j’ai pu retrouver le rang des neuf autres
joueurs pour 13 parties classées en Solo/Duo. Mon rang visible au moment
du relevé était **Bronze III**. Les rangs proviennent de League-v4 et
ont été relevés après les parties. Ils ne donnent accès ni au classement
caché ni au rang de chacun le jour de la rencontre.

Je considère un coéquipier comme récurrent si je l’ai retrouvé dans au
moins deux parties classées. Cela ne permet pas de confirmer si j’avais
choisi de jouer avec cette personne. Pour chaque groupe, je calcule la
moyenne des rangs moyens des neuf autres comptes et je ne présente que
la division correspondante.

| Phase   | Coéquipier récurrent | Parties | Division moyenne |
|:--------|:---------------------|--------:|:-----------------|
| Phase 3 | Sans                 |       2 | Bronze IV        |
| Phase 4 | Sans                 |       6 | Bronze II        |
| Phase 4 | Avec                 |       5 | Argent II        |

<img src="../reports/figures/fig14_rangs_solo-1.png" style="display: block; margin: auto;" />

En phase 4, la moyenne correspond à la division **Bronze II** dans les
six parties sans coéquipier récurrent et à **Argent II** dans les cinq
autres. Les groupes sont petits et les rencontres avec les mêmes
personnes peuvent se ressembler. Je ne peux pas isoler le rôle du jeu en
duo.

------------------------------------------------------------------------

# Axe 6. Mes cinq champions les plus joués

J’ai joué Milio, Mel, Nami, Brand et Ahri au moins 30 fois chacun.
Ensemble, ils représentent 87,4 % de mes parties PvP. Pour les comparer,
je calcule leurs taux de victoire observés, puis des taux ajustés.

Pour chaque champion, j’estime la probabilité de victoire dans chacun
des 632 contextes observés en gardant la phase, la file, le rôle et le
compte. Je fais la moyenne de ces probabilités. Cette méthode suppose
que le modèle s’applique aussi aux contextes où je n’ai jamais joué ce
champion.

| Champion | N | Support | Victoires (%) | Ajusté (%) | KDA | Vision/min | Dégâts/min | Soins et boucliers/min | Temps de mort (%) |
|:---|---:|:---|---:|---:|---:|---:|---:|---:|---:|
| Milio | 211 | 100 % | 54,5 | 52,8 | 5,00 | 1,40 | 154 | 490 | 3,5 |
| Mel | 158 | 77 % | 52,5 | 48,4 | 3,00 | 1,47 | 506 | 20 | 5,8 |
| Nami | 131 | 100 % | 53,4 | 58,2 | 3,67 | 0,80 | 232 | 381 | 5,9 |
| Brand | 89 | 57 % | 50,6 | 57,4 | 1,86 | 0,28 | 472 | 10 | 8,5 |
| Ahri | 43 | 74 % | 41,9 | 36,9 | 3,00 | 1,60 | 448 | 16 | 4,3 |

Mes cinq champions principaux (632 parties, 87,4 % du total). Les cinq
dernières colonnes donnent les médianes.

## Taux de victoire selon le champion et la durée finale

<img src="../reports/figures/fig15_champion_winrate_scaling-1.png" style="display: block; margin: auto;" />

<div class="guide-box">

Les intervalles de Wilson portent uniquement sur les taux observés. Le
test du χ² compare ces taux bruts. À droite, la taille du point indique
le nombre de parties. La tranche intermédiaire inclut 25 minutes et
exclut 32 minutes.

</div>

## Quel profil se dégage pour chaque champion ?

<img src="../reports/figures/fig16_champion_strengths_heatmap-1.png" style="display: block; margin: auto;" />

<div class="guide-box">

La couleur indique la position par rapport à la moyenne des cinq
champions. Les chiffres indiquent les valeurs observées. Je calcule la
moyenne pour le taux de victoire, les actions précoces et les contrôles
avec un allié. Pour les autres mesures, je prends la médiane.

</div>

- **Milio** (211 parties). J’ai gagné 54,5 % des parties. C’est avec lui
  que je passe le plus de temps en vie (96,5 %).
- **Mel** (158 parties). Ma médiane de dégâts infligés par minute est la
  plus élevée des cinq (506).
- **Nami** (131 parties). Je participe en moyenne à 4,6 éliminations en
  début de partie. Son taux de victoire ajusté atteint 58,2 %.
- **Brand** (89 parties). Mes dégâts atteignent 472 par minute en
  médiane. Je passe 8,5 % du temps de jeu à attendre de revenir en vie.
- **Ahri** (43 parties). Avant 32 minutes, j’ai gagné 15 parties sur 23,
  puis 3 sur 20 à partir de cette durée. J’ai choisi cette comparaison
  après avoir regardé plusieurs champions. Le test de Fisher (*p* =
  0,0016) ignore les liens entre les parties d’une même session. Je
  reste prudente sur ce résultat.

<div class="limit-box">

**Limites.** La comparaison globale des taux bruts reste incertaine (*p*
= 0,65). J’ai joué Ahri uniquement en phase 4. Pour 482 des 632
contextes où je simule son taux de victoire, je n’ai jamais joué cette
combinaison de phase, de file, de rôle et de compte avec elle.

</div>

------------------------------------------------------------------------

# Axe 7. Mes choix d’équipement et les chronologies

Je relie les six emplacements d’objets et la relique de fin de partie au
dictionnaire de Riot Data Dragon. Je regroupe les variantes de Swiftplay
sous le même nom. L’inventaire final dépend notamment de la durée et des
ressources accumulées. Une association avec la victoire peut donc
refléter une avance déjà acquise.

## À quelle fréquence est-ce que je termine avec le Brouilleur oraculaire ?

<img src="../reports/figures/fig17_trinket_evolution-1.png" style="display: block; margin: auto;" />

<div class="guide-box">

Le Brouilleur oraculaire révèle et désactive des balises adverses. Je
l’avais en fin de partie dans 52,9 % de mes parties en Support en phase
1 et dans 85 à 100 % des parties des phases suivantes. En Normal Draft
seul, cette proportion passe de 83 % en phase 1 à 85 % en phase 4.

</div>

À phase, file, compte et durée comparables, mon score de vision est
supérieur de 0,34 point par minute quand je termine avec le Brouilleur.
Je détruis aussi environ deux balises de plus pour 30 minutes. Comme je
choisis ma relique en cours de jeu, je ne peux pas attribuer ces écarts
à l’objet seul.

## Quels objets figurent dans mes inventaires de fin de partie ?

<img src="../reports/figures/fig18_itemization_builds-1.png" style="display: block; margin: auto;" />

<div class="guide-box">

À gauche, je retiens jusqu’à trois objets complets par champion, chacun
présent dans au moins 15 inventaires finaux. Les pourcentages entre
parenthèses indiquent la fréquence de l’objet et les intervalles portent
sur le taux de victoire.

</div>

**Avec Nami**, j’ai gagné 60,4 % des 106 parties terminées avec Rêve
éveillé et 21,7 % des 23 parties terminées avec Zaz’Zak. Le rapport de
cotes ajusté vaut 4,91 à expérience sur Nami, phase, mode et durée
comparables. Sur mes 23 parties avec Zaz’Zak, 18 datent de la phase 1.
Le faible effectif et le contexte du choix de l’objet limitent la
comparaison.

**Avec Milio**, j’ai gagné 90 % des parties terminées avec les bottes de
niveau 3 Lucidité pourpre. Les 31 cas précèdent la version 26.1. Les
conditions d’accès à ces bottes ont changé depuis. Je ne peux pas
déduire du taux observé ce que j’aurais gagné avec d’autres bottes.

## Quand ai-je pris le Brouilleur et où se déroulent les combats ?

J’ai tiré jusqu’à 55 parties en Support par phase, soit **198
chronologies**. J’ai retenu les 33 parties de la phase 3 et 55 de
chacune des trois autres phases. Les phases les plus courtes pèsent donc
davantage dans cet échantillon que dans l’historique complet.

<img src="../reports/figures/fig19_oracle_timing-1.png" style="display: block; margin: auto;" />

<div class="guide-box">

Je retrouve 163 premiers achats du Brouilleur. Les 35 autres parties se
terminent toutes sans cet objet. Après deux des 163 achats, il ne figure
plus dans mon inventaire final. La ligne pointillée marque la douzième
minute.

</div>

Les médianes des premiers achats sont de 11,1, 9,5, 8,0 et 9,1 minutes
dans l’ordre des phases. Le test de Kruskal-Wallis compare les quatre
distributions sans correction par session. Il ne démontre ni une baisse
régulière ni une différence précise entre les phases 1 et 4. À mode
égal, j’estime l’écart moyen entre ces deux phases à −3,1 minutes. Un
achat plus précoce est associé à davantage de balises détruites par
minute (ρ = −0,311).

**Source du nombre de poses.** Pour mes 53 chronologies avec Milio, la
somme des poses dans les événements dépasse systématiquement celle du
bilan final. Je m’en tiens donc aux bilans finaux pour tous les
champions.

## Où se concentrent les combats ?

<img src="../reports/figures/fig20_spatial_rift_map-1.png" style="display: block; margin: auto;" />

<div class="guide-box">

J’ai localisé **3 428 événements dans 195 parties**. Chaque point situe
la victime, y compris lorsque j’ai participé à une élimination. Je
ramène la base alliée en bas à gauche par symétrie pour le camp rouge.
Les couleurs indiquent les concentrations de points par rapport au
maximum de chaque panneau.

</div>

La carte regroupe 791 morts et 2 637 éliminations ou aides, toutes
minutes de jeu confondues. Une partie riche en combats pèse davantage.
Les données cartographiques ne contiennent pas de positions de balises
exploitables.

------------------------------------------------------------------------

# Ce que je retiens

Mon score de vision a augmenté pendant une période où le jeu et mes
habitudes ont changé. En Support et en Normal Draft, je pose en moyenne
**trois à quatre balises de plus pour 30 minutes** en phase 4 qu’en
phase 1, selon le modèle. Pour savoir si je les place mieux, il me
faudrait aussi connaître leur emplacement et ce qu’elles révèlent.

Les bilans de fin de partie permettent de reconnaître une grande partie
de mes victoires. Le KDA seul en dit déjà beaucoup. Les conclusions sur
mes choix de champion ou d’équipement sont plus fragiles. Pour les
vérifier, je voudrais fixer les comparaisons à l’avance et les reprendre
sur de nouvelles parties.
