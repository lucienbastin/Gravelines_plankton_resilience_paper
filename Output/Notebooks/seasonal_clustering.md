# Identify seasonal clusters in the plankton timeseries
Lucien Bastin
2026-11-30

- [Libraries and data](#libraries-and-data)
  - [Libraries](#libraries)
  - [Functions](#functions)
  - [Data](#data)
- [Prepare data](#prepare-data)
- [Compute links matrix](#compute-links-matrix)
- [Perform clustering](#perform-clustering)
- [Seasonal PCA](#seasonal-pca)
- [Session info](#session-info)

# Libraries and data

## Libraries

``` r
library(adespatial)
library(conflicted)
library(dendextend)
library(dplyr)
library(ggplot2)
library(ggrepel)
library(here)
library(hues)
library(lubridate)
library(vegan)
```

``` r
conflicted::conflict_scout()
```

    3 conflicts

    • `filter()`: dplyr and stats

    • `lag()`: dplyr and stats

    • `shuffle()`: permute and dendextend

``` r
conflicted::conflicts_prefer(dplyr::filter())
```

## Functions

``` r
source(here("R/extract_pca_data.R"))
```

## Data

``` r
zooplankton_data <- read.csv(here("Data/Temp/zoo_regularized.csv"))
```

# Prepare data

Changes in zooplankton seasonality are subtle and difficult to see on
the original zooplankton abundances. A log-transformation allows to
better visualize these changes.

To be more precise, the majority of the zooplankton seasonal signal is
represented by a few taxa (such as *Temora*) which show very important
abundance variability during the year. This signal is very constant
throughout the timeseries, and makes it difficult to see changes in
seasonality, which is what we are interested in.

``` r
zooplankton_data_log <- zooplankton_data |>
  mutate(across(-date, log1p)) |>
  select(-date) |>
  decostand("hellinger") |>
  mutate(date = zooplankton_data$date, .before = everything())
```

# Compute links matrix

A homemade links matrix will allow the computation of seasonal clusters.
As in regular time-constrained clustering, each observation (month in
our case) can only be grouped with the ones right next to it (so the
clusters are continuous through time).

However, we can also add connections between the same months on two
consecutive years. This allows for the creation of clusters that
correspond to a “season” (such as january and february from 2000 to
2010).

``` r
dates_links <- zooplankton_data |>
  mutate(origin = row_number(), target = lead(origin, 1)) |>
  select(origin, target) |>
  na.omit()

months_links <- zooplankton_data |>
  mutate(date_n = row_number()) |>
  group_by(month = month(date)) |>
  arrange(month) |>
  mutate(origin = date_n, target = lead(date_n, 1)) |>
  ungroup() |>
  na.omit() |>
  select(origin, target)

links <- rbind(dates_links, months_links)
```

# Perform clustering

``` r
clust <- constr.hclust(dist(zooplankton_data_log), links = links)
plot(clust, labels = FALSE, hang = -1)
```

![](seasonal_clustering_files/figure-commonmark/unnamed-chunk-8-1.png)

It looks like six clusters could be an okay choice.

``` r
clustering <- cutree(clust, k = 6)
```

Rename the clusters to be more informative.

``` r
seasonal_clusters_names <- tribble(
  ~cluster, ~cluster_name,
  1, "Winter 1",
  2, "Spring 1",
  3, "Summer 1",
  4, "Spring 2",
  5, "Winter 2",
  6, "Summer 2"
)
```

``` r
seasonal_clusters <- as.data.frame(clustering) |>
  left_join(seasonal_clusters_names, by = join_by(clustering == cluster))
```

Associate each cluster to a color for plots.

``` r
zooplankton_season_pal <- c(
  "Winter 1" = "#1F77B4",
  "Winter 2" = "#17BECF",
  "Spring 1" = "#2CA02C",
  "Spring 2" = "#BCBD22",
  "Summer 1" = "#FF7F0E",
  "Summer 2" = "#D62728"
)
```

Now we can plot the dendrogram of the seasonal clustering to see the
hierarchy between the six clusters.

``` r
dend <- as.dendrogram(clust)
zoo_dend_clusters <- cutree(clust, k = 6)[order.dendrogram(dend)]

seasons_in_dendrogram_order <- unique(seasonal_clusters$cluster_name)[unique(
  zoo_dend_clusters
)]

zoo_season_dendro <- dend |>
  color_branches(
    clusters = zoo_dend_clusters,
    col = zooplankton_season_pal[seasons_in_dendrogram_order]
  ) |>
  as.ggdend() |>
  ggplot() +
  scale_y_continuous(expand = c(0, 0)) +
  labs(y = "Height") +
  theme_classic() +
  theme(
    axis.line.x = element_blank(),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.title.x = element_blank()
  )

zoo_season_dendro
```

![](seasonal_clustering_files/figure-commonmark/unnamed-chunk-13-1.png)

Now we can see how the seasonal clusters are organized between the
years.

``` r
zoo_cluster_plot <- ggplot(
  zooplankton_data_log,
  aes(
    x = year(date),
    y = month(date, label = TRUE),
    fill = seasonal_clusters$cluster_name,
    color = seasonal_clusters$cluster_name
  )
) +
  geom_tile() +
  scale_x_continuous(
    expand = c(0, 0),
    breaks = unique(year(zooplankton_data_log$date))[c(TRUE, FALSE)]
  ) +
  scale_y_discrete(expand = c(0, 0)) +
  scale_fill_manual(values = zooplankton_season_pal) +
  scale_color_manual(values = zooplankton_season_pal) +
  labs(x = "Year", y = "Month", fill = "Seasonal cluster") +
  guides(color = "none") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 60, vjust = 0.5))

zoo_cluster_plot
```

![](seasonal_clustering_files/figure-commonmark/unnamed-chunk-14-1.png)

# Seasonal PCA

To understand what makes the clusters different from eachother, we can
perform a simple PCA. In order to maximize the difference between the
clusters, we can do this PCA on the centroids of each cluster, and
project the individual observations on the axes afterwards.

``` r
project_points_on_PCA <- function(points, clusters, pca) {
  newpoints_scaled <- points |>
    mutate(across(
      everything(),
      ~ . - colMeans(clusters)[cur_column()]
    ))

  newpoints_projected <- as.data.frame(as.matrix(newpoints_scaled) %*% pca$CA$v)
}
```

Compute the mean relative abundances for each seasonal cluster (the
ceontroids).

``` r
seasonal_clusters_centroids <- zooplankton_data_log |>
  group_by(cluster = seasonal_clusters$clustering) |>
  summarize(across(-date, mean)) |>
  select(-cluster)
```

``` r
head(seasonal_clusters_centroids)
```

| Acartiidae | Ascidiacea | Bivalvia_larva | Branchiopoda | Bryozoan_larva | Calanus | Centropages | Chaetognatha | Cirriped_larva | Clausidiidae | Copepoda | Corycaeidae | Cyclopinoides | Cyclopoida | Decapod_larva | Doliolum | Echinoderm_larva | Eurytemora | Euterpina | Fish_larva | Fritillaria | Gasteropod_larva | Harpacticus | Isias | Jellyfish | Labidocera | Large_Ctenophora | Longipedia | Monstrilloida | Oikopleura | Oithona | Oncaeidae | Ostracoda | Paracalanus | Parapontella | Platycopia | Pleurobrachia | Polychaete_larva | Pseudocalanus | Pseudodiaptomus | Siphonostomatoida | Stephos | Temora |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 0.3445564 | 0.0173668 | 0.1142039 | 0.0024719 | 0.1715163 | 0.0459857 | 0.2486750 | 0.1864253 | 0.1875024 | 0.1622408 | 0.0352735 | 0.1388541 | 0.0712036 | 0.0576689 | 0.0852691 | 0.0000000 | 0.0318406 | 0.00000 | 0.3372966 | 0.0000000 | 0.0000000 | 0.1556547 | 0.0000000 | 0.0000000 | 0.0278644 | 0.0031219 | 0.0114664 | 0.0000000 | 0.0031222 | 0.2029062 | 0.0105046 | 0.0000000 | 0.0000000 | 0.2572587 | 0.0000000 | 0.0000000 | 0.0622085 | 0.2133859 | 0.2623012 | 0.0000000 | 0.0402841 | 0.0084799 | 0.3420326 |
| 0.3405720 | 0.0064585 | 0.0644440 | 0.0402785 | 0.1244885 | 0.0425248 | 0.3120805 | 0.0444922 | 0.2689024 | 0.0409212 | 0.0455773 | 0.0220511 | 0.0492960 | 0.0316410 | 0.1532776 | 0.0000000 | 0.0620173 | 0.00000 | 0.1592380 | 0.0189439 | 0.0122489 | 0.0625250 | 0.0000000 | 0.0114700 | 0.0756296 | 0.0058716 | 0.0275868 | 0.0030839 | 0.0013052 | 0.2511853 | 0.0015925 | 0.0039952 | 0.0103894 | 0.2165033 | 0.0114746 | 0.0000000 | 0.0875393 | 0.2525346 | 0.2839617 | 0.0032770 | 0.0068858 | 0.0017149 | 0.3972742 |
| 0.3178183 | 0.0445597 | 0.1324731 | 0.0534795 | 0.1296454 | 0.0809940 | 0.2631723 | 0.1858116 | 0.2473957 | 0.1835187 | 0.1517892 | 0.0456501 | 0.0919230 | 0.0451372 | 0.1618498 | 0.0036729 | 0.1258048 | 0.00000 | 0.2762908 | 0.0030122 | 0.0063976 | 0.1750278 | 0.0000000 | 0.0390470 | 0.1483189 | 0.0203485 | 0.0171628 | 0.0000000 | 0.0053331 | 0.2509271 | 0.0487113 | 0.0077118 | 0.0077582 | 0.1997288 | 0.0000000 | 0.0000000 | 0.0433915 | 0.2159632 | 0.1562770 | 0.0000000 | 0.0106054 | 0.0000000 | 0.3040836 |
| 0.3164014 | 0.0118089 | 0.0724197 | 0.0366125 | 0.1604884 | 0.0428622 | 0.2932393 | 0.0347706 | 0.3008472 | 0.0081151 | 0.1318513 | 0.0244168 | 0.0000000 | 0.0365027 | 0.1789979 | 0.0000000 | 0.0849834 | 0.00243 | 0.1945571 | 0.0617770 | 0.0969845 | 0.0933334 | 0.0014887 | 0.0136530 | 0.1049302 | 0.0011234 | 0.0017032 | 0.0066616 | 0.0008901 | 0.2856850 | 0.0152112 | 0.0400945 | 0.0158809 | 0.2644187 | 0.0052569 | 0.0031972 | 0.0446041 | 0.2435695 | 0.1796234 | 0.0403242 | 0.0071742 | 0.0061597 | 0.3524538 |
| 0.3353828 | 0.0092537 | 0.1189013 | 0.0000000 | 0.1882622 | 0.0460189 | 0.2987636 | 0.1948058 | 0.1632454 | 0.1497801 | 0.0661062 | 0.1466354 | 0.0000000 | 0.0340160 | 0.0800363 | 0.0000000 | 0.0386683 | 0.00000 | 0.3308404 | 0.0136198 | 0.0050104 | 0.1591861 | 0.0000000 | 0.0000000 | 0.0688645 | 0.0000000 | 0.0132792 | 0.0071414 | 0.0000000 | 0.2621526 | 0.0540557 | 0.0171857 | 0.0243777 | 0.2951327 | 0.0000000 | 0.0000000 | 0.0264199 | 0.1646349 | 0.2167370 | 0.1345399 | 0.0169149 | 0.0037952 | 0.3287664 |
| 0.3064609 | 0.0787412 | 0.1488031 | 0.0909770 | 0.2005069 | 0.0336752 | 0.2577832 | 0.1587117 | 0.2612894 | 0.0707829 | 0.1217207 | 0.0543349 | 0.0000000 | 0.0203089 | 0.1985296 | 0.0000000 | 0.1192717 | 0.00000 | 0.2779039 | 0.0263252 | 0.0339857 | 0.1896313 | 0.0021295 | 0.0314627 | 0.1315039 | 0.0601268 | 0.0016817 | 0.0000000 | 0.0074075 | 0.2543001 | 0.0811055 | 0.0162824 | 0.0130653 | 0.2433699 | 0.0000000 | 0.0000000 | 0.0214329 | 0.2408833 | 0.0713945 | 0.1419859 | 0.0046751 | 0.0000000 | 0.2727043 |

Now we can perform PCA on these centroids :

``` r
zoo_seasonal_pca <- seasonal_clusters_centroids |>
  rda()
```

``` r
pca_data <- zoo_seasonal_pca |>
  extract_pca_data()

centroids <- pca_data$sites_scores |>
  mutate(sites = as.numeric(sites)) |>
  left_join(seasonal_clusters_names, by = join_by(sites == cluster))
```

Project the observations on the PCA axes obtained from the centroids.

``` r
projected_points <- project_points_on_PCA(
  zooplankton_data_log[-1],
  seasonal_clusters_centroids,
  zoo_seasonal_pca
) |>
  mutate(cluster = seasonal_clusters$cluster_name)
```

Finally, plot the results :

``` r
plot_seasonal_PCA <- function(
  projected_points,
  centroids,
  pca_data,
  tresh = 0
) {
  ggplot() +
    geom_point(
      data = projected_points,
      aes(x = PC1, y = PC2, color = cluster),
      alpha = 0.3,
      show.legend = FALSE
    ) +
    geom_point(
      data = centroids,
      aes(
        x = PC1,
        y = PC2,
        fill = cluster_name
      ),
      color = "black",
      shape = 24,
      size = 4
    ) +
    stat_ellipse(
      data = projected_points,
      aes(
        x = PC1,
        y = PC2,
        color = cluster
      ),
      show.legend = FALSE
    ) +
    geom_segment(
      data = pca_data$species_scores |> filter(sqrt(PC1**2 + PC2**2) > tresh),
      aes(x = 0, xend = PC1 * 2, y = 0, yend = PC2 * 2),
      arrow = arrow(length = unit(.15, 'cm'))
    ) +
    geom_label_repel(
      data = pca_data$species_scores |> filter(sqrt(PC1**2 + PC2**2) > tresh),
      aes(x = PC1 * 2, y = PC2 * 2, label = species),
      max.overlaps = 10,
      size = 3
    ) +
    scale_fill_manual(values = zooplankton_season_pal) +
    scale_color_manual(values = zooplankton_season_pal) +
    scale_shape_manual(values = c(21, 22, 24)) +
    labs(
      x = paste0("PC1 (", pca_data$percent_var[1], " %)"),
      y = paste0("PC2 (", pca_data$percent_var[2], " %)"),
      fill = "Seasonal cluster"
    ) +
    coord_fixed() +
    theme_bw() +
    theme(
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank()
    )
}
```

``` r
zoo_pca_season <- plot_seasonal_PCA(
  projected_points,
  centroids,
  pca_data,
  0.07
)
```

``` r
zoo_pca_season
```

![](seasonal_clustering_files/figure-commonmark/unnamed-chunk-23-1.png)

# Session info

``` r
sessionInfo()
```

    R version 4.6.2 (2026-10-29)
    Platform: x86_64-pc-linux-gnu
    Running under: Ubuntu 26.04.1 LTS

    Matrix products: default
    BLAS:   /usr/lib/x86_64-linux-gnu/blas/libblas.so.3.12.1 
    LAPACK: /usr/lib/x86_64-linux-gnu/lapack/liblapack.so.3.12.1;  LAPACK version 3.12.0

    locale:
     [1] LC_CTYPE=en_US.UTF-8       LC_NUMERIC=C              
     [3] LC_TIME=en_US.UTF-8        LC_COLLATE=en_US.UTF-8    
     [5] LC_MONETARY=en_US.UTF-8    LC_MESSAGES=en_US.UTF-8   
     [7] LC_PAPER=en_US.UTF-8       LC_NAME=C                 
     [9] LC_ADDRESS=C               LC_TELEPHONE=C            
    [11] LC_MEASUREMENT=en_US.UTF-8 LC_IDENTIFICATION=C       

    time zone: Europe/Paris
    tzcode source: system (glibc)

    attached base packages:
    [1] stats     graphics  grDevices datasets  utils     methods   base     

    other attached packages:
     [1] tibble_3.3.1      vegan_2.7-6       permute_0.9-10    lubridate_1.9.5  
     [5] hues_0.2.0        here_1.0.2        ggrepel_0.9.8     ggplot2_4.0.3    
     [9] dplyr_1.2.1       dendextend_1.19.1 conflicted_1.2.0  adespatial_0.3-30

    loaded via a namespace (and not attached):
     [1] DBI_1.3.0           deldir_2.0-4        gridExtra_2.3.1    
     [4] s2_1.1.13           rlang_1.3.0         magrittr_2.0.5     
     [7] ade4_1.7-24         otel_0.2.0          e1071_1.7-17       
    [10] compiler_4.6.2      mgcv_1.9-5          png_0.1-9          
    [13] vctrs_0.7.3         reshape2_1.4.5      stringr_1.6.0      
    [16] pkgconfig_2.0.3     wk_0.9.5            crayon_1.5.3       
    [19] fastmap_1.2.0       labeling_0.4.3      promises_1.5.0     
    [22] rmarkdown_2.32      purrr_1.2.2         xfun_0.62          
    [25] cachem_1.1.0        seqinr_4.2-44       jsonlite_2.0.0     
    [28] progress_1.2.3      later_1.4.8         adegenet_2.1.11    
    [31] uuid_1.2-2          jpeg_0.1-11         parallel_4.6.2     
    [34] prettyunits_1.2.0   cluster_2.1.8.2     R6_2.6.1           
    [37] stringi_1.8.9       RColorBrewer_1.1-3  boot_1.3-32        
    [40] Rcpp_1.1.2          knitr_1.52          adephylo_1.1-17    
    [43] httpuv_1.6.17       Matrix_1.7-5        adegraphics_1.0-22 
    [46] splines_4.6.2       igraph_2.3.4        timechange_0.4.0   
    [49] tidyselect_1.2.1    yaml_2.3.12         viridis_0.6.5      
    [52] phylobase_0.8.12    lattice_0.22-9      plyr_1.8.9         
    [55] shiny_1.14.0        withr_3.0.3         S7_0.2.2           
    [58] evaluate_1.0.5      sf_1.1-3            units_1.0-1        
    [61] spData_2.3.5        proxy_0.4-29        xml2_1.6.0         
    [64] pillar_1.11.1       KernSmooth_2.23-26  renv_1.3.1         
    [67] generics_0.1.4      rprojroot_2.1.1     sp_2.2-4           
    [70] hms_1.1.4           scales_1.4.0        xtable_1.8-8       
    [73] rncl_0.8.10         class_7.3-23        glue_1.8.1         
    [76] tools_4.6.2         interp_1.1-6        XML_3.99-0.25      
    [79] grid_4.6.2          spdep_1.4-2         tidyr_1.3.2        
    [82] ape_5.8-1           RNeXML_2.4.11       latticeExtra_0.6-31
    [85] colorspace_2.1-4    nlme_3.1-169        cli_3.6.6          
    [88] viridisLite_0.4.3   gtable_0.3.6        digest_0.6.39      
    [91] classInt_0.4-11     farver_2.1.2        memoise_2.0.1      
    [94] htmltools_0.5.9     lifecycle_1.0.5     httr_1.4.9         
    [97] mime_0.13           MASS_7.3-65        

Document rendered using Quarto version 1.11.9.
