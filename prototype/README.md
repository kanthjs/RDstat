# RDstat web app (Shinylive)

Four screens: two groups (t test, Wilcoxon, trimmed means), comparison of treatments (CRD, RCBD, split plot, combined over sites, repeated measures; mean comparison, one table for several traits, plots, assumption checks), correlation (Pearson / Spearman / Kendall, heatmap and scatter plots) and linear regression (multiple, quadratic, cubic; diagnostics, prediction). Each has copy and Excel/plot download. It runs in the browser via webR; the analyses follow IRRI STAR (Gomez & Gomez, 1984) and use base R, agricolae, lmtest and mctest; STAR's own code runs only for the optional Classic STAR report tab.

Build and test:

```
Rscript scripts/build_app.R                 # copies the app's analysis code (engine/R/star_*.R) into prototype/app/star
Rscript prototype/tests/test_server.R       # headless test of the server logic on native R
Rscript prototype/tests/test_multi_trait.R  # the "All traits" table against single analyses
Rscript scripts/export_site.R prototype/site # Shinylive export, with the loading screen in prototype/loading_screen.html
```

Serve `prototype/site` over http with a normal browser (it needs a service worker; the Claude desktop browser pane refuses to register one).
Deploy: `.github/workflows/pages.yml` builds and publishes to GitHub Pages (repo settings -> Pages -> Source: GitHub Actions).

Code layout: `app/app.R` holds the theme, home/info pages, `ui` and the `server` skeleton; `app/src/` holds the helpers, UI building blocks, screens and example definitions (`helpers.R`, `ui_*.R`, `designs.R`) and one `server_*.R` file per screen (ANOVA, t-test, correlation, regression, feedback). `app.R` sources them in order, the server files with `local = TRUE` so they share `input`, `output` and `session`. Ids keep the screen prefix (`tt_`, `corr_`, ...) instead of Shiny module namespaces, so no package is needed and Shinylive bundles the folder as is.
