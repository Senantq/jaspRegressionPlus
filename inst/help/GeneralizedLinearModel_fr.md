## Regression Plus — guide utilisateur en français

Ce guide couvre les fonctionnalités étendues de l'analyse **Modèle linéaire généralisé**. Les intitulés anglais entre guillemets correspondent aux contrôles de l'interface actuelle.

### 1. Définir le modèle de moyenne

Choisissez la variable dépendante, les variables explicatives, la famille de distribution et la fonction de lien. Le modèle gaussien avec lien identité convient à certaines réponses quantitatives continues. Une loi Gamma avec lien logarithmique constitue une option pour une réponse strictement positive dont la variance croît avec le carré de la moyenne. La loi de Poisson permet de modéliser des comptages. La loi de Bernoulli concerne deux issues ; la loi binomiale agrégée utilise une proportion de succès et un nombre d'essais. Ces choix restent des hypothèses de travail à examiner au regard des données et du plan expérimental.

Le prédicteur linéaire s'écrit `eta = X beta`, auquel s'ajoute éventuellement un offset. La moyenne conditionnelle vaut `mu = g^{-1}(eta)`. Dans **Model**, spécifiez les effets principaux et les interactions justifiées. Un coefficient exprime une variation sur l'échelle du lien, à valeurs constantes des autres colonnes de la matrice de plan. Son exponentielle donne un rapport de moyennes ajustées avec un lien log ou un rapport de cotes avec un lien logit, pour la comparaison correspondante. En présence d'interactions, interprétez les effets conditionnels à l'aide des moyennes estimées, des contrastes ou des pentes.

### 2. Inférence robuste pour données groupées

Dans **Statistics > Inference**, sélectionnez la covariance des coefficients. La covariance conventionnelle dépend des hypothèses du modèle, notamment de l'indépendance des observations. Les estimateurs HC0 à HC4 corrigent certaines formes d'hétéroscédasticité lorsque les unités d'observation restent indépendantes. Ils ne corrigent pas, à eux seuls, la dépendance intra-groupe.

Pour des mesures répétées ou des facteurs de groupement croisés, choisissez **Cluster-robust (one or more dimensions)**. Glissez les identifiants dans **Cluster identifiers (1 to 4)**. Par exemple, sélectionnez `participant` et `stimulus` comme facteurs de groupement, puis spécifiez `tâche`, `émotion` et leur interaction dans le modèle de moyenne. Les identifiants de cluster restent distincts des prédicteurs. Une classe numérotée 1 dans deux écoles différentes doit recevoir deux identifiants uniques. Un identifiant combinant participant et stimulus ne remplace pas une correction à deux dimensions.

Le module utilise `sandwich::vcovCL(type = "HC1", cadjust = TRUE, fix = FALSE, multi0 = FALSE)`. Avec deux dimensions A et B, il additionne les contributions de A et B, puis soustrait celle des intersections A–B. Il aligne les identifiants sur les observations complètes effectivement utilisées pour ajuster le GLM. HC1 et la correction du nombre de clusters visent à réduire certains biais en échantillon fini. Les tests de Wald z et du khi-deux reposent sur des approximations asymptotiques ; ils n'appliquent pas de correction spécifique des degrés de liberté pour les petits échantillons. Le module limite le nombre de dimensions à quatre, car le nombre d'intersections augmente exponentiellement.

Consultez le tableau des effectifs de clusters. Le module signale les dimensions comportant moins de 30 clusters. Ce seuil est une convention d'alerte et ne garantit pas la validité des tests au-delà de 30. Des groupes très déséquilibrés ou dominants peuvent également compromettre l'inférence. Une covariance indéfinie ou des variances non positives interrompent l'inférence robuste ; aucune correction spectrale silencieuse n'est appliquée.

Les tests de Wald conjoints testent la nullité des coefficients des colonnes associées à chaque terme, conditionnellement aux autres colonnes du modèle. Leur interprétation dépend du codage des facteurs et des interactions. Les blocs de covariance singuliers ne font pas l'objet d'un test. Il ne s'agit pas de tests séquentiels du rapport de vraisemblance.

La covariance robuste intervient dans les erreurs standards, les intervalles de Wald, les moyennes marginales estimées, les contrastes, les pentes et les effets marginaux moyens lorsque ces sorties sont disponibles. Elle ne modifie pas les moyennes ajustées ni la vraisemblance du GLM. La présence d'identifiants manquants peut toutefois modifier les observations retenues. Dans ce nouveau mode, les p-values des tests emboîtés et des tests d'ajustement de comptages fondés sur l'indépendance sont masquées. Les autres diagnostics distributionnels, les intervalles normatifs et les critères de vraisemblance demeurent fondés sur le modèle. Utilisez le sélecteur indépendant des clusters pour les nouvelles analyses ; l'ancien mode à un seul facteur reste disponible pour la compatibilité des analyses sauvegardées.

Un GLM à covariance robuste constitue une alternative à certains modèles mixtes difficiles à ajuster. Il vise la moyenne spécifiée sans effets aléatoires. Il ne corrige ni un biais de spécification de la moyenne, ni l'omission d'une variable importante. Avec un lien non linéaire, ses coefficients peuvent différer des coefficients conditionnels d'un GLMM. Il ne permet pas d'estimer les variances ni les pentes aléatoires individuelles.

### 3. Vérifier les conditions d'application

Commencez par le résumé analytique des diagnostics. Vérifiez la convergence, le support de la réponse, le rang du modèle, la colinéarité et les motifs résiduels. Le résidu quantile correspond au quantile de la loi normale centrée réduite associé à la transformation intégrale de probabilité conditionnelle (PIT). Pour les réponses discrètes, le PIT est randomisé dans la masse de probabilité de la valeur observée. Le graphique Q-Q compare ces résidus à une référence normale approximative après ajustement. Une enveloppe simulée apporte une référence supplémentaire pour la même définition des résidus. Le bootstrap paramétrique classique demande de réajuster des modèles et peut donc être coûteux.

Examinez les résidus en fonction des valeurs ajustées et des prédicteurs pour rechercher des écarts systématiques de moyenne et de dispersion. Une observation atypique n'est pas nécessairement influente. Les VIF/GVIF décrivent la colinéarité ; leurs seuils restent des conventions. Lorsque l'ordre des observations a un sens scientifique, les corrélations résiduelles retardées permettent une exploration de la dépendance séquentielle. Le retard compte des positions parmi les observations retenues, non des unités de temps. Une corrélation proche de zéro ne démontre pas l'indépendance. La covariance robuste des coefficients ne rend pas les enveloppes et tests simulés sous indépendance valides pour des données groupées.

### 4. Étalonnage et dispersion

Pour un score observé `y` et un profil `x`, la distribution conditionnelle estimée fournit un centile. Pour une réponse continue, il s'agit de `F(y | x)`. Pour une réponse discrète, le mi-centile vaut `F(y- | x) + 0,5 P(Y = y | x)`. Le score normal équivalent est `Phi^{-1}(p)`. On obtient ensuite le score standard `M + SD * z`. Par exemple, M = 50 et SD = 10 correspond à une échelle T ; M = 100 et SD = 15 à une échelle analogue à celle du QI. Ces transformations ne valident pas à elles seules des normes cliniques.

Pour les familles continues prises en charge, la section **Model > Dispersion model** permet d'estimer séparément une dispersion dépendante de prédicteurs. Sélectionnez les prédicteurs justifiés par les données et le modèle théorique. Indiquez si les résultats normatifs doivent utiliser cet ajustement. Le tableau ordinaire des coefficients continue de décrire le GLM classique. Un intervalle autour d'un centile ajusté quantifie l'incertitude d'estimation selon la méthode retenue ; il ne s'agit pas d'un intervalle de prédiction individuel. La covariance robuste des coefficients ne valide pas la distribution normative.

L'export des formules permet de documenter l'équation, le lien, le codage des prédicteurs et la dispersion estimée. Conservez les mêmes unités et niveaux lors de l'application à de nouvelles observations. Une extrapolation au-delà de la population de référence exige de la prudence.

### 5. Effets marginaux et validation prédictive

Les moyennes marginales estimées reposent sur une grille de référence. Les effets marginaux moyens standardisent les effets sur des profils sélectionnés. Avec un lien non linéaire, la transformation inverse d'une moyenne du prédicteur linéaire diffère généralement de la moyenne des prédictions sur l'échelle de réponse. Précisez l'échelle, les pondérations, les contrastes et la correction des comparaisons multiples. Un intervalle de confiance autour d'une moyenne ne représente pas la variabilité individuelle.

Utilisez **Predictive validation** pour évaluer la prédiction hors échantillon. Une séparation aléatoire des lignes risque d'introduire une fuite d'information quand un participant ou un stimulus apparaît dans l'entraînement et la validation. La validation groupée permet de retenir des groupes entiers. Retenir des participants teste la généralisation à de nouveaux participants ; retenir des stimuli teste la généralisation à de nouveaux stimuli. Aucun de ces choix ne garantit à lui seul une généralisation simultanée aux deux. L'interface actuelle de validation groupée prend en charge une dimension à la fois. Rapportez les plis, la graine et les métriques prédictives. L'AIC et le BIC comparent des vraisemblances de travail ; ils ne deviennent pas des critères robustes au groupement.

### 6. Exemple de rédaction

« Nous avons ajusté un GLM Gamma avec un lien logarithmique pour modéliser la réponse en fonction de la tâche, de l'émotion et de leur interaction. Nous avons estimé une covariance sandwich HC1 avec deux dimensions de groupement (participant et stimulus). Nous avons utilisé des tests de Wald asymptotiques et rapporté les estimations, les intervalles de confiance à 95 %, les effectifs de clusters et le codage des facteurs. » Justifiez le modèle de moyenne et les exclusions. Décrivez le modèle comme un GLM, pas comme un GLMM.

### Références sur la covariance robuste

- Cameron, A. C., Gelbach, J. B., & Miller, D. L. (2011). Robust inference with multiway clustering. *Journal of Business & Economic Statistics*, 29(2), 238–249. https://doi.org/10.1198/jbes.2010.07136
- Zeileis, A., Köll, S., & Graham, N. (2020). Various versatile variances: An object-oriented implementation of clustered covariances in R. *Journal of Statistical Software*, 95(1). https://doi.org/10.18637/jss.v095.i01
- Documentation de sandwich : https://sandwich.r-forge.r-project.org/reference/vcovCL.html
