> 
  > # ============================================================
> # FORBRUGERMÅLINGER – HOVED + RB1 + RB2
  > # POISSON FIXED EFFECTS – MED INDKOMSTKONTROL
  > # Ingen filer gemmes
  > # ============================================================
> 
  > library(dplyr)
> library(fixest)
> 
  > # ------------------------------------------------------------
> # 1. VÆLG CSV-FIL
  > # ------------------------------------------------------------
> 
  > fil <- file.choose()
  > 
    > data <- read.csv(
      +     fil,
      +     sep = ";",
      +     dec = ".",
      +     fileEncoding = "UTF-8-BOM",
      +     stringsAsFactors = FALSE,
      +     check.names = FALSE
      + )
    > 
      > cat("Rækker i oprindeligt panel:", nrow(data), "\n")
    Rækker i oprindeligt panel: 20384 
    > cat("Antal diagnoser:", n_distinct(data$diagnose_id), "\n")
    Antal diagnoser: 16 
    > 
      > # ------------------------------------------------------------
    > # 2. DAN REGRESSIONSPANELER
      > # ------------------------------------------------------------
    > 
      > lav_panel <- function(data, min6, min11, minproever) {
        +     
          +     suffix <- if (minproever == 1) {
            +         "min1proeve"
            +     } else {
              +         "min3proeve"
              +     }
          +     
            +     nitrat6 <- paste0(
              +         "nitrat_6aar_hane_kun_postnummer_",
              +         suffix, "_mg_l"
              +     )
            +     
              +     nitrat11 <- paste0(
                +         "nitrat_11aar_hane_kun_postnummer_",
                +         suffix, "_mg_l"
                +     )
              +     
                +     aar6 <- paste0(
                  +         "antal_maaleaar_6aar_hane_kun_postnummer_",
                  +         suffix
                  +     )
                +     
                  +     aar11 <- paste0(
                    +         "antal_maaleaar_11aar_hane_kun_postnummer_",
                    +         suffix
                    +     )
                  +     
                    +     # Børn 5-9 år
                    +     p5 <- data %>%
                      +         transmute(
                        +             kommunekode,
                        +             aar,
                        +             diagnose_id,
                        +             diagnose,
                        +             alder = "5-9",
                        +             indlagte = indlagte_5_9,
                        +             befolkning = befolkning_5_9,
                        +             nitrat = .data[[nitrat6]],
                        +             antal_maaleaar = .data[[aar6]],
                        +             indkomst = indkomst_6aar_gns_reel_2015_kr
                        +         ) %>%
                      +         filter(antal_maaleaar >= min6)
                    +     
                      +     # Børn 10-14 år
                      +     p10 <- data %>%
                        +         transmute(
                          +             kommunekode,
                          +             aar,
                          +             diagnose_id,
                          +             diagnose,
                          +             alder = "10-14",
                          +             indlagte = indlagte_10_14,
                          +             befolkning = befolkning_10_14,
                          +             nitrat = .data[[nitrat11]],
                          +             antal_maaleaar = .data[[aar11]],
                          +             indkomst = indkomst_11aar_gns_reel_2015_kr
                          +         ) %>%
                        +         filter(antal_maaleaar >= min11)
                      +     
                        +     bind_rows(p5, p10) %>%
                        +         filter(
                          +             aar >= 2006,
                          +             aar <= 2018,
                          +             is.finite(nitrat),
                          +             is.finite(indkomst),
                          +             is.finite(indlagte),
                          +             is.finite(befolkning),
                          +             befolkning > 0
                          +         ) %>%
                        +         mutate(
                          +             indkomst_1000 = indkomst / 1000
                          +         )
                      + }
    > 
      > # ------------------------------------------------------------
    > # 3. OPRET DE TRE PANELER
      > # ------------------------------------------------------------
    > 
      > # HOVED: 3/6 og 6/11 år, minimum 1 måling
      > panel_HOVED <- lav_panel(data, 3, 6, 1)
    > 
      > # RB1: 1/6 og 1/11 år, minimum 1 måling
      > panel_RB1 <- lav_panel(data, 1, 1, 1)
    > 
      > # RB2: 1/6 og 1/11 år, minimum 3 målinger
      > panel_RB2 <- lav_panel(data, 1, 1, 3)
    > 
      > # ------------------------------------------------------------
    > # 4. PANEL-OVERSIGT
      > # ------------------------------------------------------------
    > 
      > panel_oversigt <- bind_rows(
        +     HOVED = panel_HOVED,
        +     RB1 = panel_RB1,
        +     RB2 = panel_RB2,
        +     .id = "specifikation"
        + ) %>%
      +     group_by(specifikation, alder) %>%
      +     summarise(
        +         observationer = n(),
        +         kommune_aar = n_distinct(kommunekode, aar),
        +         kommuner = n_distinct(kommunekode),
        +         diagnoser = n_distinct(diagnose_id),
        +         .groups = "drop"
        +     )
    > 
      > print(panel_oversigt)
    # A tibble: 6 × 6
    specifikation alder observationer kommune_aar kommuner diagnoser
    <chr>         <chr>         <int>       <int>    <int>     <int>
      1 HOVED         10-14          7904         494       59        16
    2 HOVED         5-9           11008         688       69        16
    3 RB1           10-14         14016         876       76        16
    4 RB1           5-9           13536         846       76        16
    5 RB2           10-14         11600         725       67        16
    6 RB2           5-9           11216         701       67        16
    > 
      > if (nrow(panel_oversigt) == 0) {
        +     stop("Panelerne er tomme. Kontroller data.")
        + }
    > 
      > # ------------------------------------------------------------
    > # 5. POISSON REGRESSIONER MED INDKOMST
      > # ------------------------------------------------------------
    > 
      > koer_modeller <- function(panel, navn) {
        +     
          +     grupper <- split(
            +         panel,
            +         interaction(
              +             panel$alder,
              +             panel$diagnose_id,
              +             drop = TRUE
              +         )
            +     )
          +     
            +     bind_rows(lapply(grupper, function(d) {
              +         
                +         tryCatch({
                  +             
                    +             model <- fepois(
                      +                 indlagte ~ nitrat + indkomst_1000 +
                        +                     offset(log(befolkning)) |
                        +                     kommunekode + aar,
                      +                 data = d,
                      +                 vcov = ~ kommunekode,
                      +                 notes = FALSE
                      +             )
                    +             
                      +             ct <- summary(model)$coeftable
                      +             
                        +             if (!"nitrat" %in% rownames(ct)) {
                          +                 stop("Nitratkoefficienten kunne ikke estimeres")
                          +             }
                      +             
                        +             beta <- ct["nitrat", "Estimate"]
                        +             se <- ct["nitrat", "Std. Error"]
                        +             p <- ct["nitrat", "Pr(>|z|)"]
                        +             
                          +             tibble(
                            +                 specifikation = navn,
                            +                 alder = d$alder[1],
                            +                 diagnose = d$diagnose[1],
                            +                 effekt_pct = (exp(beta) - 1) * 100,
                            +                 CI_nedre = (exp(beta - 1.96 * se) - 1) * 100,
                            +                 CI_oevre = (exp(beta + 1.96 * se) - 1) * 100,
                            +                 p_vaerdi = p,
                            +                 N = nobs(model),
                            +                 status = "OK"
                            +             )
                        +             
                          +         }, error = function(e) {
                            +             
                              +             tibble(
                                +                 specifikation = navn,
                                +                 alder = d$alder[1],
                                +                 diagnose = d$diagnose[1],
                                +                 effekt_pct = NA_real_,
                                +                 CI_nedre = NA_real_,
                                +                 CI_oevre = NA_real_,
                                +                 p_vaerdi = NA_real_,
                                +                 N = NA_integer_,
                                +                 status = conditionMessage(e)
                                +             )
                            +             
                              +         })
              +         
                +     }))
          + }
    > 
      > # ------------------------------------------------------------
    > # 6. KØR HOVED + RB1 + RB2
      > # ------------------------------------------------------------
    > 
      > resultater <- bind_rows(
        +     koer_modeller(panel_HOVED, "HOVED"),
        +     koer_modeller(panel_RB1, "RB1"),
        +     koer_modeller(panel_RB2, "RB2")
        + )
    The variable 'indkomst_1000' has been removed because of collinearity (see $collin.var).
    The variable 'indkomst_1000' has been removed because of collinearity (see $collin.var).
    The variable 'indkomst_1000' has been removed because of collinearity (see $collin.var).
    Warning messages:
      1: Absence of convergence: Maximum number of iterations reached (25). Final deviance: 1.386e-4. 
    2: Absence of convergence: Maximum number of iterations reached (25). Final deviance: 3.606e-7. 
    > 
      > # Alle regressioner, inklusive insignifikante
      > View(resultater)
    > 
      > # ------------------------------------------------------------
    > # 7. SIGNIFIKANTE RESULTATER
      > # ------------------------------------------------------------
    > 
      > signifikante <- resultater %>%
      +     filter(
        +         is.finite(p_vaerdi),
        +         p_vaerdi <= 0.05,
        +         N >= 100
        +     ) %>%
      +     arrange(
        +         factor(specifikation, levels = c("HOVED", "RB1", "RB2")),
        +         alder,
        +         p_vaerdi
        +     ) %>%
      +     mutate(
        +         across(
          +             c(effekt_pct, CI_nedre, CI_oevre),
          +             ~ round(.x, 2)
          +         )
        +     )
    > 
      > View(signifikante)
    > 
      > cat(
        +     "\nAntal signifikante resultater:",
        +     nrow(signifikante), "\n"
        + )
    
    Antal signifikante resultater: 8 
    > 
      > # ------------------------------------------------------------
    > # 8. KONTROLLER EVENTUELLE FEJLEDE REGRESSIONER
      > # ------------------------------------------------------------
    > 
      > fejlede <- resultater %>%
      +     filter(status != "OK")
    > 
      > cat(
        +     "Antal fejlede regressioner:",
        +     nrow(fejlede), "\n"
        + )
    Antal fejlede regressioner: 14 
    > 
      > if (nrow(fejlede) > 0) {
        +     print(fejlede, n = Inf)
        + }
    # A tibble: 14 × 9
    specifikation alder diagnose                                  effekt_pct CI_nedre CI_oevre p_vaerdi     N status           
    <chr>         <chr> <chr>                                          <dbl>    <dbl>    <dbl>    <dbl> <int> <chr>            
      1 HOVED         5-9   Ondartet svulst i tarm, undtagen endetarm         NA       NA       NA       NA    NA "in fepois(indla…
 2 HOVED         10-14 Ondartet svulst i livmoder                        NA       NA       NA       NA    NA "in fepois(indla…
                                                                                                                        3 HOVED         5-9   Ondartet svulst i livmoder                        NA       NA       NA       NA    NA "in fepois(indla…
 4 HOVED         10-14 Ondartet svulst i mandlige kønsorganer            NA       NA       NA       NA    NA "in fepois(indla…
                                                                                                                        5 HOVED         5-9   Ondartet svulst i mandlige kønsorganer            NA       NA       NA       NA    NA "in fepois(indla…
 6 RB1           5-9   Ondartet svulst i tarm, undtagen endetarm         NA       NA       NA       NA    NA "in fepois(indla…
                                                                                                                        7 RB1           5-9   Ondartet svulst i livmoder                        NA       NA       NA       NA    NA "in fepois(indla…
 8 RB1           10-14 Ondartet svulst i mandlige kønsorganer            NA       NA       NA       NA    NA "in fepois(indla…
                                                                                                                        9 RB1           5-9   Ondartet svulst i mandlige kønsorganer            NA       NA       NA       NA    NA "in fepois(indla…
10 RB2           5-9   Ondartet svulst i tarm, undtagen endetarm         NA       NA       NA       NA    NA "in fepois(indla…
                                                                                                                        11 RB2           10-14 Ondartet svulst i livmoder                        NA       NA       NA       NA    NA "in fepois(indla…
12 RB2           5-9   Ondartet svulst i livmoder                        NA       NA       NA       NA    NA "in fepois(indla…
                                                                                                                        13 RB2           10-14 Ondartet svulst i mandlige kønsorganer            NA       NA       NA       NA    NA "in fepois(indla…
14 RB2           5-9   Ondartet svulst i mandlige kønsorganer            NA       NA       NA       NA    NA "in fepois(indla…
                                                                                                                        > 
                                                                                                                          > # Ingen filer gemmes.
                                                                                                                          > 
                                                                                                                          > # Gem de tidligere forbrugerregressioner
                                                                                                                          > 
                                                                                                                          > mappe <- file.path(
                                                                                                                            +     path.expand("~/Desktop"),
                                                                                                                            +     "FORBRUGER - INDKOMST DIVIDERET MED 1000"
                                                                                                                            + )
                                                                                                                        > 
                                                                                                                          > dir.create(mappe, recursive = TRUE, showWarnings = FALSE)                                                                                                         > # Ingen filer gemmes.
                                                                                                                          > 
                                                                                                                          > # Gem de tidligere forbrugerregressioner
                                                                                                                          > 
                                                                                                                          > mappe <- file.path(
                                                                                                                            +     path.expand("~/Desktop"),
                                                                                                                            +     "FORBRUGER - INDKOMST DIVIDERET MED 1000"
                                                                                                                            + )
                                                                                                                        > 
                                                                                                                          > dir.create(mappe, recursive = TRUE, showWarnings = FALSE)
                                                                                                                        > 
                                                                                                                          > # Gem alle resultater
                                                                                                                          > write.csv2(
                                                                                                                            +     resultater,
                                                                                                                            +     file.path(mappe, "ALLE_RESULTATER.csv"),
                                                                                                                            +     row.names = FALSE
                                                                                                                            + )
                                                                                                                        > 
                                                                                                                          > # Gem signifikante resultater
                                                                                                                          > write.csv2(
                                                                                                                            +     signifikante,
                                                                                                                            +     file.path(mappe, "SIGNIFIKANTE_RESULTATER.csv"),
                                                                                                                            +     row.names = FALSE
                                                                                                                            + )
                                                                                                                        > 
                                                                                                                          > # Gem alle tre paneler og R-objekter
                                                                                                                          > save(
                                                                                                                            +     resultater,
                                                                                                                            +     signifikante,
                                                                                                                            +     panel_HOVED,
                                                                                                                            +     panel_RB1,
                                                                                                                            +     panel_RB2,
                                                                                                                            +     file = file.path(mappe, "REGRESSIONSRESULTATER.RData")
                                                                                                                            + )
                                                                                                                        > 
                                                                                                                          > cat("Resultater gemt i:", mappe, "\n")
                                                                                                                        Resultater gemt i: /Users/seb/Desktop/FORBRUGER - INDKOMST DIVIDERET MED 1000 