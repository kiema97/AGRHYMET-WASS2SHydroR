# Indices SST dans WASS2SHydroR

Deux fonctions exportées : `wass2s_download_sst_indices()` pour télécharger et
calculer, `wass2s_sst_indices()` pour calculer à partir de données déjà en mémoire.
La dépendance optionnelle `ncdf4` est déjà déclarée dans le package.

```r
# Après installation de la version modifiée du package, redémarrer R.
library(WASS2SHydroR)

# Vérifier les URL sans téléchargement ni création de dossier.
requests <- wass2s_download_sst_indices(
  init_month = 9, forecast_year = 2026, lead_months = 1:3,
  models = c("CanSIP", "NASA"), dry_run = TRUE
)

# Septembre + échéances 1, 2, 3 = octobre, novembre, décembre.
result <- wass2s_download_sst_indices(
  init_month = 9, forecast_year = 2026, lead_months = 1:3,
  models = c("CanSIP", "NASA"),
  out_dir = "data/sstdat"
)
result$indices
result$files

# Recalcul depuis le cache, sans téléchargement si les requêtes sont identiques.
# Les sorties sont remplacées seulement avec overwrite = TRUE.
result <- wass2s_download_sst_indices(
  init_month = 9, forecast_year = 2026, lead_months = 1:3,
  models = c("CanSIP", "NASA"), out_dir = "data/sstdat",
  overwrite = TRUE
)
```

La fonction produit `sstONDWPGCanSIP.nc`, `sstONDWPGNASA.nc`, etc. Les champs SST
bruts sont conservés dans `cache/`, avec l'URL exacte de chaque requête.
Utiliser un dossier distinct pour chaque initialisation/campagne afin de garder
les sorties antérieures. `refresh = TRUE` retélécharge les champs ; il faut aussi
`overwrite = TRUE` si les fichiers d'indices existent.

Les paramètres `lead_months` représentent des décalages entiers depuis le mois
d'initialisation (0 = mois courant). Les coordonnées IRI correspondantes valent
`lead_months + 0.5`. Une saison chevauchant décembre reste étiquetée par l'année
d'initialisation, selon la date d'initialisation des SST.

## Méthode et limites

- Standardisation temporelle à chaque maille, écart-type d'échantillon, puis
  moyenne spatiale sans pondération en latitude : méthode de standardisation regionale decrite dans l'aide.
- Par défaut, référence = années disponibles du modèle jusqu'à `forecast_year`,
  y compris l'année de prévision. Les références peuvent donc varier par modèle.
  Pour une référence historique fixe, préciser par exemple
  `reference_years = 1993:2016` ; chaque année doit être présente.
- Domaines par défaut pour l'Afrique de l'Ouest : `n34`, `ni4`, `atl3`, `ngg`,
  `tna`, `tsa`, `med`, `tio`. Les limites exactes figurent dans l'aide de
  `wass2s_sst_indices()`. Les domaines traversant 0° sont pris en charge.
- Les indices sont sans dimension, après standardisation de chaque maille :
  ils ne correspondent pas aux indices publiés d'anomalie en °C.
- Les boîtes sont rectangulaires. Les cellules terrestres sont exclues si la SST
  source les marque manquantes ; aucun masque de bassin supplémentaire n'est appliqué.
- WVG et DMI ne sont plus produits par défaut. Fournir `wnp`, `wep`, `wsp`
  réactive WVG ; fournir `iodw`, `iode` réactive DMI.
- Après ce changement de domaines, utiliser `overwrite = TRUE` pour recalculer
  les indices. `force_download = FALSE` conserve la réutilisation des requêtes
  sources identiques ; étendre la couverture à 45°N peut nécessiter une nouvelle requête.
- Les années absentes des archives sont signalées, sans interpolation.
  Les URL reprises du script original comportent notamment des discontinuités
  entre hindcasts et forecasts pour plusieurs modèles C3S.
- Les URL et versions des modeles sont definies dans le registre des sources. L'argument
  `sources` permet de remplacer les deux URL d'un modèle si IRI change ses
  archives. La disponibilité de tous les modèles n'est pas garantie.
- Les moyennes saisonnières et d'ensemble sont demandées au serveur IRI.
  La fonction de calcul seule attend un tableau `[longitude, latitude, année]`
  déjà agrégé, avec des coordonnées et des années explicites.
- Le code ne calcule ni régression des pluies, ni retrait de tendance, ni cartes.

Les tests automatisés utilisent des données synthétiques et des NetCDF locaux,
sans dépendre d'Internet : indices, valeurs manquantes, référence fixe,
longitudes négatives, calendriers, ordre des dimensions, cache et exports.
