# Plant competition lab app

An R Shiny app I built for undergraduates in BPSC 146 to explore their own greenhouse experiment data without writing code.

![The app's Scatter tab: students pick variables, groupings and a fit line, and label the plot for their lab report](images/app-screenshot.png)

Students grew *Amsinckia*, *Bromus* and chia in pots at different frequencies and under different watering treatments (for example, xeric), then weighed the dry biomass. The app lets them test their hypotheses about competition and frequency dependence:

- **Scatter:** plot any two variables, color or facet by species, competitor or treatment, and add a linear fit with its p-value.
- **Boxplot:** compare groups, such as rare vs. common or treatment vs. competitor, and choose which pots to include.
- **Stats:** fit a linear model with one or two predictors (and their interaction) and see the ANOVA table.

Students set their own plot titles and axis labels, so the figures can go straight into their lab reports.

## Run it

```r
install.packages(c("shiny", "dplyr", "ggplot2", "ggpmisc"))
shiny::runApp()
```

Run this from the repository folder. The app reads `comp.csv`, the class data set (one row per species per pot: treatment, pot, replicate, number of plants, dry weight, competitor and frequency).

## Notes

Written in 2019 and previously hosted on shinyapps.io. It uses the ggplot2 and ggpmisc versions of that time, so newer package versions may show deprecation warnings.

Teresa Bohner
