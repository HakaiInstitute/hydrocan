# Combiner des données de plusieurs sources

## Aperçu

`hydrocan` est un ensemble de fonctions R qui permettent de lire des
données de débit et de niveau d’eau provenant de fournisseurs de données
canadiens. Chaque fournisseur publie ses données dans son propre format,
avec ses propres fuseaux horaires et codes de qualité. `hydrocan`
renvoie les données de chaque fournisseur avec les mêmes colonnes, de
sorte que les résultats de différents fournisseurs peuvent être combinés
directement.

`hydrocan` couvre les réseaux de surveillance provinciaux, ceux des
services publics et ceux des organismes de recherche. Il ne couvre pas
le réseau fédéral des Relevés hydrologiques du Canada (RHC, ou WSC en
anglais), qui est accessible avec
[`tidyhydat`](https://docs.ropensci.org/tidyhydat/).

Cette vignette présente un flux de travail courant : constituer un
tableau unique de toutes les données de débit disponibles pour une zone
d’étude, en utilisant `hydrocan` et `tidyhydat` ensemble. La zone
d’étude choisie en exemple est la rivière Tsolum, près de Courtenay
(C.-B.). La vignette aborde :

1.  Répertorier et citer les sources de données
2.  la recherche de stations dans une zone d’étude
3.  la lecture des données de débit
4.  l’ajout de données des RHC à partir de `tidyhydat`
5.  la vérification et la représentation graphique des données combinées

Cette vignette est un guide général. Les arguments et les résultats de
chaque fonction sont documentés en détail dans sa page d’aide; voir
<https://hakaiinstitute.github.io/hydrocan/reference/index.html>.

## Installation

Installez `hydrocan` à partir du CRAN, ou la version de développement à
partir du r-universe de l’Institut Hakai :

``` r

install.packages("hydrocan")

install.packages("hydrocan", repos = "https://hakaiinstitute.r-universe.dev")
```

Cette vignette utilise également `dplyr`, `ggplot2` et `tidyhydat` :

``` r

library(hydrocan)
library(dplyr)
library(ggplot2)
```

### Télécharger HYDAT

`tidyhydat` lit les données des RHC à partir d’une copie locale de la
[base de données
HYDAT](https://www.canada.ca/fr/environnement-changement-climatique/services/eau-apercu/volume/surveillance/releves/produits-donnees-services/archives-nationales-hydat.html).
Téléchargez-la une seule fois avec la fonction suivante. `tidyhydat`
enregistre la base de données et la retrouve lors des sessions R
ultérieures. HYDAT est volumineuse, le téléchargement prend donc
plusieurs minutes :

``` r

tidyhydat::download_hydat()
```

HYDAT est mise à jour plusieurs fois par année. Pour vérifier quelle
version vous avez :

``` r

tidyhydat::hy_version()
```

`hydrocan` lui-même n’a pas besoin de HYDAT; seule la section de cette
vignette portant sur les RHC en a besoin.

## Sources de données

[`hc_list_sources()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_list_sources.md)
dresse la liste des sources de données disponibles et des types de
données que chacune publie :

``` r

hc_list_sources()
#> # A tibble: 4 × 11
#>   name         description                                       has_flows has_daily_flows has_levels has_daily_levels has_stations license license_url terms_url docs_url
#>   <chr>        <chr>                                             <lgl>     <lgl>           <lgl>      <lgl>            <lgl>        <chr>   <chr>       <chr>     <chr>   
#> 1 hydroquebec  Hydro-Quebec open data (Opendatasoft platform). … TRUE      TRUE            FALSE      FALSE            TRUE         CC BY-… https://cr… https://… https:/…
#> 2 bc_aquarius  BC Government Aquarius hydrometric network. Sub-… TRUE      TRUE            TRUE       TRUE             TRUE         CC BY … https://cr… https://… https:/…
#> 3 cehq         Centre d'expertise hydrique du Quebec (CEHQ). Pr… FALSE     TRUE            FALSE      TRUE             TRUE         CC BY … https://cr… https://… https:/…
#> 4 hakai_erddap Hakai Institute watershed stream stations (provi… TRUE      FALSE           TRUE       FALSE            TRUE         CC BY … https://cr… https://… https:/…
```

Les colonnes `has_*` indiquent quelles fonctions de lecture renvoient
des données pour une source :
[`hc_read_flows()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_read_flows.md)
et
[`hc_read_daily_flows()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_read_daily_flows.md)
pour le débit, et
[`hc_read_levels()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_read_levels.md)
et
[`hc_read_daily_levels()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_read_daily_levels.md)
pour le niveau d’eau. La colonne `description` contient un bref résumé
de chaque source (en anglais).

Chaque fournisseur publie ses données sous sa propre licence. Consultez
les colonnes `license` et `terms_url` avant de réutiliser des données,
et utilisez
[`hc_citation()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_citation.md)
pour citer une source :

``` r

hc_citation("bc_aquarius")
#> To cite 'bc_aquarius' data in publications use:
#> 
#>   Government of British Columbia (2026). "Hydrometric Stations." Accessed via the hydrocan R package License: CC BY 4.0,
#>   <https://bcmoe-prod.aquaticinformatics.net/Data/GetFile/GettingStartedGuide>.
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Misc{,
#>     title = {Hydrometric Stations},
#>     year = {2026},
#>     note = {Accessed via the hydrocan R package License: CC BY 4.0},
#>     author = {{Government of British Columbia}},
#>     url = {https://bcmoe-prod.aquaticinformatics.net/Data/GetFile/GettingStartedGuide},
#>   }
```

## Trouver des stations

[`hc_read_stations()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_read_stations.md)
renvoie les métadonnées de toutes les stations de toutes les sources, ou
d’une seule source si vous précisez `source`. Pour trouver des stations
par nom ou par emplacement, filtrez le résultat avec `dplyr`.

``` r

stations <- hc_read_stations()
```

### Par nom

Si vous connaissez la rivière, cherchez dans les noms des stations. Par
exemple, [`grepl()`](https://rdrr.io/r/base/grep.html) avec
`ignore.case = TRUE` repère une partie d’un nom sans tenir compte des
majuscules et minuscules :

``` r

stations |>
  filter(grepl("tsolum", station_name, ignore.case = TRUE)) |>
  select(station_id, station_name, provider_name)
#> # A tibble: 3 × 3
#>   station_id station_name                                provider_name
#>   <chr>      <chr>                                       <chr>        
#> 1 08HA0038   Tsolum River at Fitzgerald Rd bridge        bc_aquarius  
#> 2 08HB0012   Tsolum River near end of Michaels Dr        bc_aquarius  
#> 3 08HB0037   Headquarters Creek Upstream of Tsolum River bc_aquarius
```

Une recherche par nom manque les affluents dont le nom ne mentionne pas
la rivière, comme les ruisseaux Morrison et Portuguese.

### Par zone

Pour trouver toutes les stations d’une zone d’étude, filtrez sur
`latitude` et `longitude`. Cette méthode fonctionne de la même façon
pour tous les fournisseurs :

``` r

tsolum_area <- stations |>
  filter(
    between(latitude, 49.65, 49.85),
    between(longitude, -125.15, -124.95)
  )

tsolum_area |>
  select(station_id, station_name, provider_name)
#> # A tibble: 6 × 3
#>   station_id station_name                                provider_name
#>   <chr>      <chr>                                       <chr>        
#> 1 08HA0038   Tsolum River at Fitzgerald Rd bridge        bc_aquarius  
#> 2 08HB0012   Tsolum River near end of Michaels Dr        bc_aquarius  
#> 3 08HB0018   Morrison Creek near the Mouth               bc_aquarius  
#> 4 08HB0030   Portuguese Creek at Headquarters Rd         bc_aquarius  
#> 5 08HB0034   Morrison Creek at Arden Road                bc_aquarius  
#> 6 08HB0037   Headquarters Creek Upstream of Tsolum River bc_aquarius
```

Cette recherche trouve aussi les stations des ruisseaux Morrison et
Portuguese.

### Par période d’enregistrement

`period_start` et `period_end` indiquent la période pour laquelle chaque
station dispose de données. Pour conserver les stations dont
l’enregistrement couvre toute l’année 2024 :

``` r

tsolum_area |>
  filter(
    period_start <= as.Date("2024-01-01"),
    is.na(period_end) | period_end >= as.Date("2024-12-31")
  ) |>
  select(station_id, station_name, period_start, period_end)
#> # A tibble: 3 × 4
#>   station_id station_name                         period_start period_end
#>   <chr>      <chr>                                <date>       <date>    
#> 1 08HA0038   Tsolum River at Fitzgerald Rd bridge 2022-07-13   2026-06-04
#> 2 08HB0012   Tsolum River near end of Michaels Dr 2012-09-13   2026-05-15
#> 3 08HB0034   Morrison Creek at Arden Road         2023-09-20   2026-04-09
```

`is.na(period_end)` conserve les stations sans date de fin, ce que
certains fournisseurs utilisent pour les stations toujours en service.
Ces dates proviennent des métadonnées de chaque fournisseur et décrivent
l’ensemble de l’enregistrement, et non chacun de ses jours; vérifiez
donc ce qu’une requête renvoie réellement.

### Choisir les stations

La combinaison des filtres par zone et par période donne les trois
stations hydrométriques du gouvernement de la Colombie-Britannique
utilisées dans la suite de cette vignette, deux sur la rivière Tsolum et
une sur le ruisseau Morrison :

``` r

tsolum_ids <- tsolum_area |>
  filter(
    period_start <= as.Date("2024-01-01"),
    is.na(period_end) | period_end >= as.Date("2024-12-31")
  ) |>
  pull(station_id)

tsolum_ids
#> [1] "08HA0038" "08HB0012" "08HB0034"
```

## Lire les données de débit

[`hc_read_daily_flows()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_read_daily_flows.md)
lit le débit journalier d’une ou de plusieurs stations. La fonction
accepte les arguments suivants :

- `station_id` : un vecteur de caractères contenant des identifiants de
  station, tels que renvoyés par
  [`hc_read_stations()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_read_stations.md).
- `start_date` et `end_date` : la période à lire, sous forme de Dates ou
  de chaînes de caractères au format `"AAAA-MM-JJ"`. Par défaut,
  `end_date` correspond à la date du jour.
- `source` : facultatif. `hydrocan` détermine à quelle source appartient
  chaque identifiant de station, de sorte que des stations de différents
  fournisseurs peuvent être lues en un seul appel. Précisez `source`
  pour éviter cette recherche lorsque vous connaissez déjà le
  fournisseur.

``` r

bc_daily <- hc_read_daily_flows(
  station_id = tsolum_ids,
  start_date = "2024-01-01",
  end_date = "2024-12-31"
)

bc_daily
#> ── hydrocan ──────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────
#>   Observations: 1,098
#>   Source: bc_aquarius
#>   Parameter: water_discharge
#>   Date range: 2024-01-01 to 2024-12-31
#>   Stations: 3 returned
#> ✔ All stations returned.
#> ──────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────
#> # A tibble: 1,098 × 8
#>    station_id date       value parameter       unit  provider_name quality_code qf_desc
#>  * <chr>      <date>     <dbl> <chr>           <chr> <chr>         <chr>        <chr>  
#>  1 08HA0038   2024-01-01   NaN water_discharge m3/s  bc_aquarius   <NA>         <NA>   
#>  2 08HA0038   2024-01-02   NaN water_discharge m3/s  bc_aquarius   <NA>         <NA>   
#>  3 08HA0038   2024-01-03   NaN water_discharge m3/s  bc_aquarius   <NA>         <NA>   
#>  4 08HA0038   2024-01-04   NaN water_discharge m3/s  bc_aquarius   <NA>         <NA>   
#>  5 08HA0038   2024-01-05   NaN water_discharge m3/s  bc_aquarius   <NA>         <NA>   
#>  6 08HA0038   2024-01-06   NaN water_discharge m3/s  bc_aquarius   <NA>         <NA>   
#>  7 08HA0038   2024-01-07   NaN water_discharge m3/s  bc_aquarius   <NA>         <NA>   
#>  8 08HA0038   2024-01-08   NaN water_discharge m3/s  bc_aquarius   <NA>         <NA>   
#>  9 08HA0038   2024-01-09   NaN water_discharge m3/s  bc_aquarius   <NA>         <NA>   
#> 10 08HA0038   2024-01-10   NaN water_discharge m3/s  bc_aquarius   <NA>         <NA>   
#> # ℹ 1,088 more rows
```

L’en-tête résume ce qui a été renvoyé, y compris les stations demandées
pour lesquelles il n’y a aucune donnée. En dessous se trouve un tibble
comportant les mêmes colonnes pour tous les fournisseurs :

- `station_id` : l’identifiant de la station attribué par le
  fournisseur.
- `date` : le jour (classe Date). Les fonctions infrajournalières
  renvoient plutôt une colonne `timestamp`, toujours en UTC.
- `value` : la mesure.
- `parameter` : ce qui a été mesuré, p. ex. `"water_discharge"` pour le
  débit.
- `unit` : normalisée pour tous les fournisseurs, `"m3/s"` pour le débit
  et `"m"` pour le niveau d’eau.
- `provider_name` : la source d’où provient la ligne.
- `quality_code` : le code de qualité ou de statut brut du fournisseur.
- `qf_desc` : une description de `quality_code`, lorsque le fournisseur
  en documente une.

[`hc_read_flows()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_read_flows.md)
lit les données infrajournalières à l’intervalle d’enregistrement natif
de chaque station. Pour la source `bc_aquarius`, la colonne
`quality_code` des données infrajournalières correspond au niveau
d’approbation de chaque valeur :

``` r

bc_subdaily <- hc_read_flows(
  station_id = tsolum_ids,
  start_date = "2024-01-01",
  end_date = "2024-12-31"
) |>
  tibble::as_tibble()

bc_subdaily |>
  count(station_id, quality_code, qf_desc)
#> # A tibble: 3 × 4
#>   station_id quality_code qf_desc       n
#>   <chr>      <chr>        <chr>     <int>
#> 1 08HA0038   950          REVIEWED  86146
#> 2 08HB0012   900          IN REVIEW 22681
#> 3 08HB0034   1200         APPROVED  26963
```

Les niveaux d’approbation sont WORKING (800, en cours de traitement), IN
REVIEW (900, en révision), REVIEWED (950, révisé) et APPROVED (1200,
approuvé). Les données récentes sont habituellement au niveau WORKING et
peuvent changer après leur téléchargement. Les valeurs journalières de
`bc_aquarius` n’ont pas de codes de qualité.

## Ajouter les données des RHC

`tidyhydat` lit les données des RHC à partir de votre copie locale de
HYDAT (voir [Télécharger HYDAT](#telecharger-hydat)). Il dispose de sa
propre recherche par nom de station :

``` r

tidyhydat::search_stn_name("tsolum")
#> # A tibble: 3 × 5
#>   STATION_NUMBER STATION_NAME                          PROV_TERR_STATE_LOC LATITUDE LONGITUDE
#>   <chr>          <chr>                                 <chr>                  <dbl>     <dbl>
#> 1 08HB011        TSOLUM RIVER NEAR COURTENAY           BC                      49.7     -125.
#> 2 08HB089        TSOLUM RIVER BELOW MUREX CREEK        BC                      49.8     -125.
#> 3 08HB090        HEADQUARTERS CREEK ABOVE TSOLUM RIVER BC                      49.8     -125.
```

La station 08HB011 des RHC, Tsolum River near Courtenay (C.-B.), se
trouve en aval des stations du gouvernement de la Colombie-Britannique.
`tidyhydat` utilise ses propres noms de colonnes; renommez-les donc pour
qu’ils correspondent à ceux de `hydrocan`. Les symboles de données des
RHC deviennent les codes de qualité. La table `hy_data_symbols` fournit
aussi une description en français dans la colonne `SYMBOL_FR`, que l’on
peut utiliser à la place de `SYMBOL_EN` :

``` r

wsc_daily <- tidyhydat::hy_daily_flows(
  station_number = "08HB011",
  start_date = "2024-01-01",
  end_date = "2024-12-31"
) |>
  left_join(
    tidyhydat::hy_data_symbols |> select(SYMBOL_ID, SYMBOL_FR),
    by = join_by(Symbol == SYMBOL_ID)
  ) |>
  select(
    station_id = STATION_NUMBER,
    date = Date,
    value = Value,
    quality_code = Symbol,
    qf_desc = SYMBOL_FR
  ) |>
  mutate(
    parameter = "water_discharge",
    unit = "m3/s",
    provider_name = "wsc",
    .after = value
  )
```

## Constituer le tableau combiné

Puisque les colonnes correspondent,
[`bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
combine les deux sources. Les noms des stations provenant de
[`hc_read_stations()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_read_stations.md)
et de
[`tidyhydat::hy_stations()`](https://docs.ropensci.org/tidyhydat/reference/hy_stations.html)
sont ajoutés pour l’étiquetage :

``` r

station_names <- bind_rows(
  stations |> select(station_id, station_name),
  tidyhydat::hy_stations("08HB011") |>
    select(station_id = STATION_NUMBER, station_name = STATION_NAME)
)

tsolum_flows <- bind_rows(bc_daily, wsc_daily) |>
  tibble::as_tibble() |>
  left_join(station_names, by = join_by(station_id))

tsolum_flows |>
  count(provider_name, station_id, station_name)
#> # A tibble: 4 × 4
#>   provider_name station_id station_name                             n
#>   <chr>         <chr>      <chr>                                <int>
#> 1 bc_aquarius   08HA0038   Tsolum River at Fitzgerald Rd bridge   366
#> 2 bc_aquarius   08HB0012   Tsolum River near end of Michaels Dr   366
#> 3 bc_aquarius   08HB0034   Morrison Creek at Arden Road           366
#> 4 wsc           08HB011    TSOLUM RIVER NEAR COURTENAY            366
```

## Vérifier les données combinées

Vérifiez l’exhaustivité des données avant de les utiliser. Une lacune à
une station touche toute comparaison qui l’inclut :

``` r

days_in_period <- as.numeric(as.Date("2024-12-31") - as.Date("2024-01-01")) + 1

tsolum_flows |>
  summarise(
    n_days = sum(!is.na(value)),
    pct_complete = round(100 * n_days / days_in_period),
    .by = c(provider_name, station_id, station_name)
  )
#> # A tibble: 4 × 5
#>   provider_name station_id station_name                         n_days pct_complete
#>   <chr>         <chr>      <chr>                                 <int>        <dbl>
#> 1 bc_aquarius   08HA0038   Tsolum River at Fitzgerald Rd bridge    217           59
#> 2 bc_aquarius   08HB0012   Tsolum River near end of Michaels Dr    365          100
#> 3 bc_aquarius   08HB0034   Morrison Creek at Arden Road            280           77
#> 4 wsc           08HB011    TSOLUM RIVER NEAR COURTENAY             366          100
```

Un hydrogramme de chaque station montre les lacunes et le moment des
événements :

``` r

tsolum_flows |>
  mutate(label = paste0(station_name, " (", station_id, ")")) |>
  ggplot(aes(x = date, y = value, colour = provider_name)) +
  geom_line(linewidth = 0.5, na.rm = TRUE) +
  facet_wrap(vars(label), ncol = 2, scales = "free_y") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b") +
  scale_colour_manual(values = c(bc_aquarius = "#2a78d6", wsc = "#1baf7a")) +
  labs(x = "Date", y = "Débit (m3/s)", colour = "Fournisseur") +
  theme_minimal() +
  theme(legend.position = "top")
```

![Débit journalier en 2024 pour quatre stations du bassin versant de la
rivière Tsolum, un panneau par station, coloré selon le
fournisseur.](combining-sources-fr-hydrographs-1.png)

plot of chunk hydrographs

Chaque panneau a son propre axe des y; le graphique compare donc le
moment des événements, et non leur ampleur. Les interruptions dans les
lignes correspondent aux jours manquants.

## Mises en garde

Un format commun facilite la combinaison des données. Il ne rend pas
pour autant équivalentes les données de différents fournisseurs.
`hydrocan` documente la façon dont il demande et met en forme les
données de chaque source, mais la façon dont chaque fournisseur
recueille, traite et signale ses données relève du fournisseur. Il
incombe à l’utilisateur de confirmer ces détails dans la documentation
de chaque fournisseur avant d’analyser des données combinées. Vérifiez
en particulier :

- **La résolution.** Les données infrajournalières sont fournies à
  l’intervalle d’enregistrement natif de chaque station, qui diffère
  d’une station à l’autre et peut changer au cours d’un enregistrement.
  `hydrocan` ne les rééchantillonne pas; confirmez donc l’intervalle des
  données lues avant de les comparer ou de les agréger. Conservez les
  données infrajournalières et journalières dans des tableaux distincts.
- **Les limites de la journée.** Les fournisseurs peuvent définir une «
  journée » différemment. Vérifiez dans la documentation du fournisseur
  comment les valeurs journalières sont calculées; la colonne `docs_url`
  de
  [`hc_list_sources()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_list_sources.md)
  renvoie le lien vers cette documentation pour chaque source de
  `hydrocan`.
- **Les fuseaux horaires.** Les horodatages infrajournaliers de
  `hydrocan` sont toujours en UTC.
- **Les données provisoires.** Les données récentes sont habituellement
  provisoires et peuvent être révisées. La façon dont elles sont
  signalées varie selon le fournisseur.

## Prochaines étapes

- La documentation de référence (en anglais) de
  [`hc_read_flows()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_read_flows.html),
  [`hc_read_daily_flows()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_read_daily_flows.html),
  [`hc_read_levels()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_read_levels.html),
  [`hc_read_daily_levels()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_read_daily_levels.html),
  [`hc_read_stations()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_read_stations.html)
  et
  [`hc_list_sources()`](https://hakaiinstitute.github.io/hydrocan/reference/hc_list_sources.html).
- [`vignette("hydrocan-adapters")`](https://hakaiinstitute.github.io/hydrocan/articles/hydrocan-adapters.md)
  (en anglais) explique comment les sources sont ajoutées, y compris
  comment écrire un adaptateur pour une nouvelle source.
- [`tidyhydat`](https://docs.ropensci.org/tidyhydat/) pour le réseau
  fédéral des RHC.
