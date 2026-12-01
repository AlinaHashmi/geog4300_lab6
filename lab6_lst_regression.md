Geog6300: Lab 6
================

## Regression

``` r
#install.packages(c("car","lmtest"))
library(sf)
library(tidyverse)
library(tmap)
library(car)
```

**Overview:** This lab focuses on regression techniques. You’ll be
analyzing the association of various land cover, vegetation, climate,
and terrain characteristics with summer land surface temperature (LST)
in tracts across California, Oregon, and Washington. The goal is to
understand which characteristics of places are associated with urban
heat, and how well a linear regression model can explain it.

### Data and research questions

Let’s import the dataset.

``` r
lab6_data<-st_read("data/lab6_gee_lstdata.gpkg") 
```

    ## Reading layer `lab6_gee_lstdata' from data source 
    ##   `/Users/alinahashmi/Documents/GitHub/geog4300_lab6/data/lab6_gee_lstdata.gpkg' 
    ##   using driver `GPKG'
    ## Simple feature collection with 11837 features and 20 fields
    ## Geometry type: MULTIPOLYGON
    ## Dimension:     XY
    ## Bounding box:  xmin: -2356114 ymin: -364417.2 xmax: -1545551 ymax: 1565791
    ## Projected CRS: USA_Contiguous_Albers_Equal_Area_Conic

The variables in the dataset are:

- GISJOIN: Unique tract identifier from NHGIS (2024)
- lst_c: Land surface temperature (C), the median of clear-sky Landsat
  8/9 observations from June-August 2021. This is the thermal “skin”
  temperature of the surface at the satellite overpass (late morning),
  not air temperature.
- ndvi: Normalized difference vegetation index from Landsat (June-August
  2021 median). Values range from -1 to 1, with higher values indicating
  more vegetation.
- ndbi: Normalized difference built-up index from Landsat (June-August
  2021 median). Higher values indicate more built-up or bare surfaces.
- ndwi: Normalized difference water index from Landsat (June-August 2021
  median). Higher values indicate more water or moisture.
- impervious_pct: Percent of the 30 m pixel covered by impervious
  surface (data from the 2021 National Land Cover Database)
- tree_cover_pct: Percent tree canopy cover (data from MODIS Vegetation
  Continuous Fields, 250 m resolution)
- prism_tmean_c: Mean air temperature (C) from June-August 2021 (data
  from PRISM, 4 km resolution)
- prism_ppt_mm: Total precipitation (mm) from June-August 2021 (data
  from PRISM, 4 km resolution)
- elevation: Elevation in meters (data from the Shuttle Radar Topography
  Mission/NASA)
- slope: Terrain slope in degrees, derived from the elevation data
- nlcd_class/nlcd_label: Land cover class code and label (data from the
  2021 National Land Cover Database)
- developed: 1 if the land cover class at the centroid is one of the
  NLCD developed classes (21-24), 0 otherwise

Our primary research question is how the vegetation, land cover,
climate, and terrain variables in our dataset are predictive of land
surface temperature. Note that the variables come from different sources
at different spatial resolutions, and that the sample is dominated by
developed areas (a large majority of tracts are in developed land cover
classes), so our results speak most directly to urban and suburban heat.

### Part 1: Analysis of summer 2021 data

We will start by exploring the distribution of our variables.

**Question 1** *Create histograms for LST, NDVI, impervious surface,
tree cover, precipitation, slope, and elevation. Based on these graphs,
assess the normality of these variables.*

``` r
lab6_data_nogeom <- lab6_data %>%
  st_drop_geometry()

hist_data <- lab6_data_nogeom %>%
  select(
    lst_c, ndvi, impervious_pct, tree_cover_pct,prism_ppt_mm, slope, elevation
  ) %>%
  pivot_longer(
    c(lst_c, ndvi, impervious_pct, tree_cover_pct, prism_ppt_mm, slope, elevation),
    names_to = "variable",
    values_to = "value"
  )

ggplot(hist_data, aes(x = value)) +
  geom_histogram(bins = 30) +
  facet_wrap(~ variable, scales = "free", ncol = 3)
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

The variables that have a normal distribution are LST and NDVI. For LST,
this means that tracts of land in California, Oregon, and Washington had
average land surface temperatures for the summer from June-August 2021
rather than having extremely hot or extremely cold temperatures during
these months. Similarly, these tracts of land also had an average amount
of vegetation according to the variable NDVI. On the other hand, the
variables elevation, precipitation, slope, and tree cover were all
skewed right. We can conclude that these tracts of land are mostly flat
with low elevations and gentle slopes, little precipitation during
June-August 2021, and low tree canopy coverage. The variable impervious
surface, however, has a relatively normal distribution apart from a
large spike at the beginning of the graph. This could be rural or
forested lands as the entire tract of land is impervious.

**Question 2** *Use tmap to map these same variables using “fisher” as
the classification method/style. For an extra challenge, use
`tmap_arrange` to plot all maps in a single figure.*

``` r
lstc_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "lst_c", style = "fisher", palette = "-RdYlBu", col_alpha = 0)
```

    ## 

    ## ── tmap v3 code detected ───────────────────────────────────────────────────────

    ## [v3->v4] `tm_polygons()`: instead of `style = "fisher"`, use fill.scale =
    ## `tm_scale_intervals()`.
    ## ℹ Migrate the argument(s) 'style', 'palette' (rename to 'values') to
    ##   'tm_scale_intervals(<HERE>)'

``` r
ndvi_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "ndvi", style = "fisher", palette = "Greens", col_alpha = 0)

impervious_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "impervious_pct", style = "fisher", palette = "Oranges", col_alpha = 0)

treecover_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "tree_cover_pct", style = "fisher", palette = "Greens", col_alpha = 0)

precip_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "prism_ppt_mm", style = "fisher", palette = "Blues", col_alpha = 0)

slope_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "slope", style = "fisher", palette = "Oranges", col_alpha = 0)

elevation_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "elevation", style = "fisher", palette = "Oranges", col_alpha = 0)

tmap_arrange(lstc_map, ndvi_map, impervious_map, treecover_map, precip_map, slope_map, elevation_map,
             ncol = 3, nrow = 3)
```

    ## Multiple palettes called "rd_yl_bu" found: "brewer.rd_yl_bu", "matplotlib.rd_yl_bu". The first one, "brewer.rd_yl_bu", is returned.
    ## [cols4all] color palettes: use palettes from the R package cols4all. Run
    ## `cols4all::c4a_gui()` to explore them. The old palette name "-RdYlBu" is named
    ## "rd_yl_bu" (in long format "brewer.rd_yl_bu")[cols4all] color palettes: use palettes from the R package cols4all. Run
    ## `cols4all::c4a_gui()` to explore them. The old palette name "Greens" is named
    ## "brewer.greens"Multiple palettes called "greens" found: "brewer.greens", "matplotlib.greens". The first one, "brewer.greens", is returned.
    ## [cols4all] color palettes: use palettes from the R package cols4all. Run
    ## `cols4all::c4a_gui()` to explore them. The old palette name "Oranges" is named
    ## "brewer.oranges"Multiple palettes called "oranges" found: "brewer.oranges", "matplotlib.oranges". The first one, "brewer.oranges", is returned.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.[cols4all] color palettes: use palettes from the R package cols4all. Run
    ## `cols4all::c4a_gui()` to explore them. The old palette name "Greens" is named
    ## "brewer.greens"Multiple palettes called "greens" found: "brewer.greens", "matplotlib.greens". The first one, "brewer.greens", is returned.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.[cols4all] color palettes: use palettes from the R package cols4all. Run
    ## `cols4all::c4a_gui()` to explore them. The old palette name "Blues" is named
    ## "brewer.blues"Multiple palettes called "blues" found: "brewer.blues", "matplotlib.blues". The first one, "brewer.blues", is returned.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.[cols4all] color palettes: use palettes from the R package cols4all. Run
    ## `cols4all::c4a_gui()` to explore them. The old palette name "Oranges" is named
    ## "brewer.oranges"Multiple palettes called "oranges" found: "brewer.oranges", "matplotlib.oranges". The first one, "brewer.oranges", is returned.
    ## [cols4all] color palettes: use palettes from the R package cols4all. Run
    ## `cols4all::c4a_gui()` to explore them. The old palette name "Oranges" is named
    ## "brewer.oranges"Multiple palettes called "oranges" found: "brewer.oranges", "matplotlib.oranges". The first one, "brewer.oranges", is returned.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

**Question 3** *Based on the maps from question 2, summarise major
patterns you see in the spatial distribution of these data from any of
your variables of interest. How do they appear to be associated with the
LST variable?*

One major pattern seen in these graphs is that the coast has lower land
surface temperatures which is likely due to its proximity to water. As
we move more inland, the land surface temperatures become warmer. Tracts
of land with greater vegetation and tree canopy coverage have an inverse
relationship with land surface temperature. Areas with the highest
amount of vegetation and tree canopy are the exact location where land
cover temperatures are the lowest. Southern California tends to be more
arid, which is reflected by the precipitation graph and may cause the
land surface temperature to be warmer in this area. Slope and elevation
also have an affect on land surface temperature as areas with a greater
elevation tend to have lower temperatures. Impervious surfaces, however,
has a positive relationship with LST as areas with more impervious
surfaces have a greater surface temperature.

**Question 4** *Create univariate models for each of the variables
listed in question 1, with LST as the dependent variable. Print the
summary of each model. Write a summary of those results that indicates
the direction, magnitude, and significance for each model coefficient.*

``` r
ndvi_model <- lm(lst_c ~ ndvi, data = lab6_data_nogeom)
summary(ndvi_model)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ ndvi, data = lab6_data_nogeom)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -27.058  -2.685  -0.034   2.657  19.114 
    ## 
    ## Coefficients:
    ##              Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)  51.58466    0.09442   546.3   <2e-16 ***
    ## ndvi        -25.01029    0.24042  -104.0   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 4.56 on 11835 degrees of freedom
    ## Multiple R-squared:  0.4776, Adjusted R-squared:  0.4776 
    ## F-statistic: 1.082e+04 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
imperviouspct_model <- lm(lst_c ~ impervious_pct, data = lab6_data_nogeom)
summary(imperviouspct_model)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ impervious_pct, data = lab6_data_nogeom)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -30.4223  -3.6406   0.1517   3.1178  25.4533 
    ## 
    ## Coefficients:
    ##                 Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)    40.371928   0.113320  356.27   <2e-16 ***
    ## impervious_pct  0.053475   0.002178   24.55   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 6.155 on 11835 degrees of freedom
    ## Multiple R-squared:  0.04848,    Adjusted R-squared:  0.0484 
    ## F-statistic:   603 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
treecover_model <- lm(lst_c ~ tree_cover_pct, data = lab6_data_nogeom)
summary(treecover_model)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ tree_cover_pct, data = lab6_data_nogeom)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -31.750  -2.396  -0.131   2.266  20.641 
    ## 
    ## Coefficients:
    ##                 Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)    47.444158   0.051786   916.2   <2e-16 ***
    ## tree_cover_pct -0.376627   0.002905  -129.7   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 4.056 on 11835 degrees of freedom
    ## Multiple R-squared:  0.5869, Adjusted R-squared:  0.5868 
    ## F-statistic: 1.681e+04 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
prism_model <- lm(lst_c ~ prism_ppt_mm, data = lab6_data_nogeom)
summary(prism_model)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ prism_ppt_mm, data = lab6_data_nogeom)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -29.0867  -3.0951   0.0335   2.8056  21.8801 
    ## 
    ## Coefficients:
    ##               Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)  44.809290   0.056561   792.2   <2e-16 ***
    ## prism_ppt_mm -0.149021   0.002117   -70.4   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 5.297 on 11835 degrees of freedom
    ## Multiple R-squared:  0.2952, Adjusted R-squared:  0.2951 
    ## F-statistic:  4956 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
slope_model <- lm(lst_c ~ slope, data = lab6_data_nogeom)
summary(slope_model)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ slope, data = lab6_data_nogeom)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -32.499  -3.349   0.062   3.197  27.387 
    ## 
    ## Coefficients:
    ##             Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept) 45.30398    0.08062  561.96   <2e-16 ***
    ## slope       -0.56538    0.01341  -42.16   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 5.883 on 11835 degrees of freedom
    ## Multiple R-squared:  0.1306, Adjusted R-squared:  0.1305 
    ## F-statistic:  1778 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
elevation_model <- lm(lst_c ~ elevation, data = lab6_data_nogeom)
summary(elevation_model)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ elevation, data = lab6_data_nogeom)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -32.063  -3.293   0.674   3.685  21.434 
    ## 
    ## Coefficients:
    ##              Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept) 4.222e+01  6.933e-02  608.94   <2e-16 ***
    ## elevation   3.035e-03  2.074e-04   14.63   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 6.253 on 11835 degrees of freedom
    ## Multiple R-squared:  0.01777,    Adjusted R-squared:  0.01769 
    ## F-statistic: 214.1 on 1 and 11835 DF,  p-value: < 2.2e-16

NDVI: The direction of the coefficient is negative with a magnitude of
-25.01. It is statistically significant as the p-value is \<2e-16. This
means that for every unit increase in vegetation, the land surface
temperature decreases by 25.01 degrees celsius. This model explains 47%
of the findings as the R^2 is 0.4776.

Impervious surfaces: The direction of the coefficient is positive with a
magnitude of 0.053. It is statistically significant as the p-value is
\<2e-16. This means that for every 1% increase in impervious surfaces,
the land surface temperature increases by 0.053 degrees celsius. This
model explains 4.8% of the findings as the R^2 is 0.048.

Tree canopy cover: The direction of the coefficient is negative with a
magnitude of 0.377. It is statistically significant as the p-value is
\<2e-16. This means that for every 1% increase in tree canopy coverage,
the land surface temperature decreases by 0.377 degrees celsius. This
model explains 58% of the findings as the R^2 is 0.5869.

Precipitation: The direction of the coefficient is negative with a
magnitude of 0.149. It is statistically significant as the p-value is
\<2e-16. This means that for for every 1 mm increase in precipitation,
the land surface temperature decreases by 0.149 degrees celsius. This
model explains 29% of the findings as the R^2 is 0.2952.

Slope: The direction of the coefficient is negative with a magnitude of
0.565. It is statistically significant as the p-value is \<2e-16. This
means that for every 1 degree increase in slope, the land surface
temperature decreases by 0.565 degrees celsius. This model explains 13%
of the findings as the R^2 is 0.1306.

Elevation: The direction of the coefficient is positive with a magnitude
of 3.035e-03. It is statistically significant as the p-value is \<2e-16.
This means that for every 1 meter increase in elevation, the land
surface temperature increases by 3.035e-03 degrees celsius. This model
explains 1.7% of the findings as the R^2 is 0.01777.

**Question 5** *Create a multivariate regression model with the
variables of interest, choosing EITHER NDVI or tree cover (but not
both), since both measure vegetation. You may also choose to leave out
any variables that were insignificant in Q4. Use the univariate models
as your guide. Print the summary of the model.*

``` r
model_multivariate <- lm(lst_c ~ tree_cover_pct + impervious_pct + prism_ppt_mm + slope + elevation, 
                         data = lab6_data_nogeom)
summary(model_multivariate)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ tree_cover_pct + impervious_pct + prism_ppt_mm + 
    ##     slope + elevation, data = lab6_data_nogeom)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -31.2911  -2.0494   0.0531   2.0254  17.7059 
    ## 
    ## Coefficients:
    ##                  Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)    48.2184271  0.1186240 406.481   <2e-16 ***
    ## tree_cover_pct -0.3714310  0.0043268 -85.845   <2e-16 ***
    ## impervious_pct -0.0181026  0.0016392 -11.044   <2e-16 ***
    ## prism_ppt_mm   -0.0035077  0.0021240  -1.651   0.0987 .  
    ## slope          -0.2232057  0.0102784 -21.716   <2e-16 ***
    ## elevation       0.0054605  0.0001398  39.067   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 3.718 on 11831 degrees of freedom
    ## Multiple R-squared:  0.6528, Adjusted R-squared:  0.6527 
    ## F-statistic:  4450 on 5 and 11831 DF,  p-value: < 2.2e-16

**Question 6** *Summarize the results of the multivariate model. What
are the direction, magnitude, and significance of each coefficient? How
did it change from the univariate models you created in Q4 (if at all)?
What do the R2 and F-statistic values tell you about overall model fit?*

Tree canopy coverage: The direction of the coefficient is negative with
a magnitude of 0.371. It is still statistically significant with a
p-value of \<2e-16. This is similar to the coefficient in Q4 which was
0.377 and had the same p-value.

Impervious surfaces: The direction of the coefficient is negative with a
magnitude of 0.018. It is still statistically significant with a p-value
of \<2e-16. The direction and magnitude both have changed compared to Q4
with the direction being positive and the magnitude being 0.053. This
means that the original finding could have been attributed to another
variable or that another variable also had an affect.

Precipitation: The direction of the coefficient is negative with a
magnitude of 0.0035. It is no longer statistically significant with a
p-value of 0.0987 compared to Q4 which had a p-value of \<2e-16. The
coefficient’s magnitude has also decreased from 0.149.

Slope: The direction of the coefficient is negative with a magnitude of
0.223. It is still statistically significant with a p-value of \<2e-16.
However, the magnitude has decreased from Q4 which was previously 0.565.
Areas with steeper slopes tended to have more tree canopy coverage which
is why the magnitude decreased.

Elevation: The direction of the coefficient is positive with a magnitude
of 0.005. It is still statistically significant with a p-value of
\<2e-16. The magnitude increased from Q4, which was previously
3.035e-03.

An R^2 of 0.6528 tells us that model explains 65% of our findings.
Additionally, a F-statistic of 4450 means that it is very statistically
significant.

**Question 7** *Use a histogram and a map to assess the normality of
residuals and any spatial autocorrelation. Summarise any notable
patterns that you see.*

``` r
lab6_data <- lab6_data %>%
  mutate(residuals = resid(model_multivariate))
  
ggplot(lab6_data, aes(x = residuals)) +
  geom_histogram()
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

``` r
tm_shape(lab6_data) +
  tm_polygons(fill = "residuals", style = "fisher", palette = "-RdYlBu", col_alpha = 0) 
```

    ## 
    ## ── tmap v3 code detected ───────────────────────────────────────────────────────
    ## [v3->v4] `tm_polygons()`: instead of `style = "fisher"`, use fill.scale =
    ## `tm_scale_intervals()`.
    ## ℹ Migrate the argument(s) 'style', 'palette' (rename to 'values') to
    ##   'tm_scale_intervals(<HERE>)'Multiple palettes called "rd_yl_bu" found: "brewer.rd_yl_bu", "matplotlib.rd_yl_bu". The first one, "brewer.rd_yl_bu", is returned.
    ## [`tm_scale_intervals()`] Variable(s) "fill" contains positive and negative
    ## values, so midpoint is set to 0. Set midpoint = NA to show the full range of
    ## visual values.[cols4all] color palettes: use palettes from the R package cols4all. Run
    ## `cols4all::c4a_gui()` to explore them. The old palette name "-RdYlBu" is named
    ## "rd_yl_bu" (in long format "brewer.rd_yl_bu")

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-2.png)<!-- -->

According to the histogram, the distribution is relatively normal;
however, there is a tail at both ends of the graph. Areas along the
coast are warmer than predicted by the model while areas more inland are
cooler than predicted. Additionally, areas where larger cities are
located tend to be warmer than what was predicted by the model.

**Question 8** *Assess any issues with multicollinearity or
heteroskedastity in this model using the techniques shown in class. Run
the appropriate tests and explain what their results show you.*

``` r
vif(model_multivariate)
```

    ## tree_cover_pct impervious_pct   prism_ppt_mm          slope      elevation 
    ##       2.639726       1.552308       2.043566       1.470900       1.284603

The values for the variables are all under 2.7, which are considered to
be low as any value greater than 4 or 5 signifies multicollinearity.
This means that there is not an issue with multicollinearity and the
variables do not have a strong linear relationship with each other.

**Question 9** *How would you summarise the results of this model in a
sentence or two? In addition, looking at the full model and your
diagnostics, do you feel this is a model that provides meaningful
results? Explain your answer. As part of your answer, consider that NDVI
(or tree cover), impervious surface, and LST are all derived from
satellite data, and that neighboring tracts tend to have similar values.
How might each of these affect how you interpret the model?*

After running the multivariate model, tree canopy coverage and slope are
the two variables that have the most affect on cooling land surface
temperatures while precipitation has slightly less of an affect on land
surface temperatures compared to the other variables. On the other hand,
elevation has a slight positive correlation with land surface
temperatures and tends to increase surface temperatures as elevations
increase.

I believe this model provides somewhat meaningful results. According to
the R^2 values, which is a measure of goodness of fit, 65% of the
findings can be explained by the model. This is an average value for R^2
meaning that this model is not the greatest fit but is still adequate.
Since tree canopy coverage was derived from satellite data, there could
be some issue gathering land surface temperature as the tree canopy
would be captured instead. It might also be difficult to accurately
capture the land surface temperature of impervious surfaces through
satellite data.

**Disclosure of assistance:** *Besides class materials, what other
sources of assistance did you use while completing this lab? These can
include input from classmates, relevant material identified through web
searches (e.g., Stack Overflow), or assistance from ChatGPT or other AI
tools. How did these sources support your own learning in completing
this lab?*

I used <https://r-tmap.github.io/tmap/reference/tmap_arrange.html> to
help me better understand how to write the code for tmap_arrange.
Additionally, I used Google’s AI Overview to figure out how to change
the color scheme and borders for the map. I also used the AI Overview to
understand facet wrapping for histograms. These sources helped me better
understand how I can better visualize data in R.

**Lab reflection:** *How do you feel about the work you did on this lab?
Was it easy, moderate, or hard? What were the biggest things you learned
by completing it?*

I feel very good about the work I did on this lab. I definitely took the
time to understand the outputs for the models to write thorough
explanations. This lab was much more difficult than previous labs and
the analysis was a lot more tedious. I got a better understanding of
what the coefficients, R^2 values, and p-values represent and feel more
confident interpreting model summaries.

**Challenge question**

So far we have treated land cover only through continuous variables. Add
the land cover class (`nlcd_label`) to your multivariate model from
Question 5 as a categorical variable. Use `relevel()` or `fct_relevel()`
to choose a meaningful reference category (for example, Developed,
medium). Interpret the coefficients for the land cover categories
relative to your reference category, and explain how the coefficients
for the continuous variables changed after adding land cover. Also chart
and map the residuals of the new model to assess whether it improves on
the model from Question 5. Finally, write a short section that
summarises what, if anything, this model tells you.
