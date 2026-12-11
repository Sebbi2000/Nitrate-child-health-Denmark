"\nKoerer:",
navn,
"+ WSA + HISTORISK INDKOMST\n"
)
tabel <- lav_tabel_WSA(
  data = data_WSA,
  kvalitetskrav = krav_WSA[[navn]]
)
tabelnavn <- paste0(
  "tabel_",
  navn,
  "_FORBRUGER_WSA_HIST_INDKOMST"
)
assign(
  tabelnavn,
  tabel,
  envir = .GlobalEnv
)
alle_tabelnavne_WSA <- c(
  alle_tabelnavne_WSA,
  tabelnavn
)
}
# ============================================================
# 12. VIS ALLE SEKS REGRESSIONSTABELLER
# ============================================================
# Afrund kun visningen.
# Praecise tal bevares i R.
tal <- c(
  "Beta",
  "SE",
  "IRR",
  "Effekt_pct",
  "KI_nedre",
  "KI_oevre",
  "P_vaerdi",
  "Beta_indkomst",
  "SE_indkomst",
  "P_indkomst",
  "P_BH"
)
for (navn in alle_tabelnavne_WSA) {
  t <- get(
    navn,
    envir = .GlobalEnv
  )
  t[tal] <- lapply(
    t[tal],
    round,
    digits = 5
  )
  View(t, navn)
}
# ============================================================
# 13. SAMLET TABEL MED SIGNIFIKANTE RESULTATER
# ============================================================
# Kun:
# N >= 100
# p <= 0.05
#
# Baade positive og negative sammenhaenge.
#
# P_BH vises, men bruges ikke til filtrering.
signifikante_liste_WSA <- list()
for (navn in names(krav_WSA)) {
  tabelnavn <- paste0(
    "tabel_",
    navn,
    "_FORBRUGER_WSA_HIST_INDKOMST"
  )
  t <- get(
    tabelnavn,
    envir = .GlobalEnv
  )
  d <- t[
    is.finite(t$Beta) &
      is.finite(t$Beta_indkomst) &
      is.finite(t$P_vaerdi) &
      is.finite(t$N_model) &
      t$N_model >= 100 &
      t$P_vaerdi <= 0.05,
    ,
    drop = FALSE
  ]
  if (nrow(d) > 0) {
    d$Model <- navn
    signifikante_liste_WSA[[
      length(signifikante_liste_WSA) + 1
    ]] <- d
  }
}
if (length(signifikante_liste_WSA) > 0) {
  signifikante_WSA <- do.call(
    rbind,
    signifikante_liste_WSA
  )
  signifikante_WSA <- signifikante_WSA[
    order(
      match(
        signifikante_WSA$Alder,
        c("5-9", "10-14")
      ),
      signifikante_WSA$Diagnose,
      match(
        signifikante_WSA$Model,
        names(krav_WSA)
      )
    ),
    ,
    drop = FALSE
  ]
  rownames(signifikante_WSA) <- NULL
  signifikante_vis_WSA <- signifikante_WSA[
    ,
    c(
      "Model",
      "Alder",
      "Diagnose",
      "Diagnosenavn",
      "Effekt_pct",
      "KI_nedre",
      "KI_oevre",
      "P_vaerdi",
      "P_BH",
      "N_model",
      "Beta_indkomst",
      "P_indkomst"
    )
  ]
  numeriske <- names(signifikante_vis_WSA)[
    sapply(signifikante_vis_WSA, is.numeric)
  ]
  numeriske <- setdiff(
    numeriske,
    "N_model"
  )
  signifikante_vis_WSA[numeriske] <- lapply(
    signifikante_vis_WSA[numeriske],
    round,
    digits = 5
  )
  View(
    signifikante_vis_WSA,
    "SIGNIFIKANTE - WSA HISTORISK INDKOMST"
  )
} else {
  cat(
    "\nIngen resultater med N >= 100 og p <= 0.05.\n"
  )
}
# ============================================================
# 14. SAMLET STATUSOVERSIGT
# ============================================================
oversigt_WSA <- data.frame()
for (navn in names(krav_WSA)) {
  t <- get(
    paste0(
      "tabel_",
      navn,
      "_FORBRUGER_WSA_HIST_INDKOMST"
    ),
    envir = .GlobalEnv
  )
  for (alder in c("5-9", "10-14")) {
    d <- t[
      t$Alder == alder,
      ,
      drop = FALSE
    ]
    oversigt_WSA <- rbind(
      oversigt_WSA,
      data.frame(
        Model = navn,
        Alder = alder,
        Estimeret = sum(
          is.finite(d$Beta) &
            is.finite(d$Beta_indkomst)
        ),
        Positiv_signifikant = sum(
          d$Beta > 0 &
            d$P_vaerdi <= 0.05 &
            d$N_model >= 100,
          na.rm = TRUE
        ),
        Negativ_signifikant = sum(
          d$Beta < 0 &
            d$P_vaerdi <= 0.05 &
            d$N_model >= 100,
          na.rm = TRUE
        ),
        BH_signifikant = sum(
          d$P_BH <= 0.05 &
            d$N_model >= 100,
          na.rm = TRUE
        )
      )
    )
  }
}
View(
  oversigt_WSA,
  "OVERSIGT - WSA HISTORISK INDKOMST"
)
# ============================================================
# 15. FAERDIG
# ============================================================
cat("\n========================================\n")
cat("ALLE SEKS WSA-REGRESSIONSTABELLER ER FAERDIGE\n")
cat("========================================\n")
for (navn in alle_tabelnavne_WSA) {
  t <- get(
    navn,
    envir = .GlobalEnv
  )
  cat(
    navn,
    ": ",
    sum(
      is.finite(t$Beta) &
        is.finite(t$Beta_indkomst)
    ),
    "/",
    nrow(t),
    " estimerede regressioner\n",
    sep = ""
  )
}
cat("\nDatagrundlag: Lempelige forbrugermaalinger.\n")
cat("Geografi: Direkte kobling + WSA-reserve.\n")
cat("Indkomst: 6- og 11-aarige gennemsnit.\n")
cat("Realindkomst i 2015-kroner.\n")
cat("Ingen filer er gemt.\n")
# ============================================================
# SUNDHED X NITRAT - VANDVAERK
# 16 diagnoser, 2 aldersgrupper, 6 specifikationer
# ALLE MODELLER MED INDKOMSTKONTROL
# Ingen filer gemmes
# ============================================================
library(fixest)
# 1. INDLAES PANEL
data <- read.csv(
  file.choose(),
  sep = ";",
  dec = ".",
  fileEncoding = "UTF-8-BOM",
  stringsAsFactors = FALSE
)
stopifnot(
  nrow(data) == 20384,
  length(unique(data$diagnose_id)) == 16
)
data$kommunekode <- factor(data$kommunekode)
data$aar <- factor(data$aar)
# 2. ALLE SEKS SPECIFIKATIONER
specs <- data.frame(
  Model = c("HOVED", "RB1", "RB2", "RB3", "RB4", "RB5"),
  Min_proever = c(1, 1, 3, 3, 1, 3),
  Min_aar_6 = c(3, 1, 1, 3, 4, 4),
  Min_aar_11 = c(6, 1, 1, 6, 8, 8)
)
resultater <- list()
k <- 0
# 3. KOER ALLE REGRESSIONER
for (s in seq_len(nrow(specs))) {
  spec <- specs[s, ]
  for (v in c(6, 11)) {
    alder <- if (v == 6) "5-9" else "10-14"
    suffix <- if (v == 6) "5_9" else "10_14"
    min_aar <- if (v == 6) {
      spec$Min_aar_6
    } else {
      spec$Min_aar_11
    }
    prefix <- paste0(
      v, "aar_vandvaerk_samlet_kombineret_min",
      spec$Min_proever, "proeve"
    )
    nitrat_kol <- paste0("nitrat_", prefix, "_mg_l")
    aar_kol <- paste0("antal_maaleaar_", prefix)
    indkomst_kol <- paste0(
      "indkomst_", v, "aar_gns_reel_2015_kr"
    )
    indkomstaar_kol <- paste0(
      "antal_indkomstaar_", v, "aar"
    )
    # Kontroller relevante kolonner
    stopifnot(all(c(
      paste0("indlagte_", suffix),
      paste0("befolkning_", suffix),
      nitrat_kol,
      aar_kol,
      indkomst_kol,
      indkomstaar_kol
    ) %in% names(data)))
    for (id in sort(unique(data$diagnose_id))) {
      d <- data[data$diagnose_id == id, ]
      navn <- d$diagnose[1]
      d$y <- as.numeric(
        d[[paste0("indlagte_", suffix)]]
      )
      d$pop <- as.numeric(
        d[[paste0("befolkning_", suffix)]]
      )
      d$nitrat <- as.numeric(d[[nitrat_kol]])
      d$maaleaar <- as.numeric(d[[aar_kol]])
      d$indkomst <- as.numeric(d[[indkomst_kol]])
      d$indkomstaar <- as.numeric(d[[indkomstaar_kol]])
      # Samme nitratkrav som uden indkomst
      # Indkomst skal daekke alle 6 eller 11 aar
      d <- d[
        is.finite(d$y) &
          d$y >= 0 &
          is.finite(d$pop) &
          d$pop > 0 &
          is.finite(d$nitrat) &
          is.finite(d$maaleaar) &
          d$maaleaar >= min_aar &
          is.finite(d$indkomst) &
          d$indkomst > 0 &
          is.finite(d$indkomstaar) &
          d$indkomstaar == v,
        ,
        drop = FALSE
      ]
      d$log_indkomst <- log(d$indkomst)
      N_kandidater <- nrow(d)
      beta <- se <- p <- NA_real_
      effekt <- nedre <- oevre <- NA_real_
      beta_indkomst <- p_indkomst <- NA_real_
      N_model <- NA_integer_
      status <- "OK"
      # Kontrol af datagrundlag
      if (
        N_kandidater < 100 ||
        sum(d$y) == 0 ||
        length(unique(d$nitrat)) < 2 ||
        length(unique(d$log_indkomst)) < 2 ||
        length(unique(d$kommunekode)) < 2
      ) {
        status <- "Utilstraekkelige data"
      } else {
        fit <- tryCatch(
          suppressWarnings(
            fepois(
              y ~ nitrat + log_indkomst |
                kommunekode + aar,
              data = d,
              offset = ~log(pop),
              vcov = ~kommunekode,
              notes = FALSE,
              warn = FALSE
            )
          ),
          error = function(e) NULL
        )
        if (is.null(fit)) {
          status <- "Estimation mislykkedes"
        } else {
          N_model <- nobs(fit)
          if (
            !is.null(fit$convStatus) &&
            !isTRUE(fit$convStatus)
          ) {
            status <- "Ikke konvergeret"
          } else {
            ct <- tryCatch(
              coeftable(fit, vcov = ~kommunekode),
              error = function(e) NULL
            )
            if (
              is.null(ct) ||
              !all(c(
                "nitrat", "log_indkomst"
              ) %in% rownames(ct))
            ) {
              status <- "Variabel ikke identificeret"
            } else {
              beta <- unname(ct["nitrat", 1])
              se <- unname(ct["nitrat", 2])
              p <- unname(ct["nitrat", 4])
              beta_indkomst <- unname(
                ct["log_indkomst", 1]
              )
              p_indkomst <- unname(
                ct["log_indkomst", 4]
              )
              if (
                !all(is.finite(c(
                  beta, se, p,
                  beta_indkomst, p_indkomst
                ))) ||
                se <= 0 ||
                p < 0 || p > 1 ||
                p_indkomst < 0 || p_indkomst > 1 ||
                N_model < 100
              ) {
                status <- "Ugyldigt estimat"
                p <- NA_real_
              } else {
                # Procentvis effekt pr. 1 mg/L nitrat
                effekt <- 100 * expm1(beta)
                # 95 procent konfidensinterval
                nedre <- 100 * expm1(
                  beta - 1.96 * se
                )
                oevre <- 100 * expm1(
                  beta + 1.96 * se
                )
                if (!all(is.finite(c(
                  effekt, nedre, oevre
                )))) {
                  status <- "Ugyldigt konfidensinterval"
                  p <- NA_real_
                }
              }
            }
          }
        }
      }
      k <- k + 1
      resultater[[k]] <- data.frame(
        Model = spec$Model,
        Kode = id,
        Diagnose = navn,
        Alder = alder,
        Min_maaleaar = min_aar,
        Min_proever = spec$Min_proever,
        Beta = beta,
        SE = se,
        Effekt_pct = effekt,
        KI_nedre = nedre,
        KI_oevre = oevre,
        P_vaerdi = p,
        Beta_indkomst = beta_indkomst,
        P_indkomst = p_indkomst,
        N_model = N_model,
        N_kandidater = N_kandidater,
        Indlaeggelser = sum(d$y),
        Status = status
      )
    }
  }
}
# 4. ALLE RESULTATER
alle_indkomst <- do.call(rbind, resultater)
# 5. SIGNIFIKANTE RESULTATER
signifikante_indkomst <- subset(
  alle_indkomst,
  Status == "OK" &
    is.finite(P_vaerdi) &
    P_vaerdi <= 0.05 &
    N_model >= 100
)
signifikante_indkomst <- signifikante_indkomst[
  order(
    match(signifikante_indkomst$Model, specs$Model),
    match(signifikante_indkomst$Alder, c("5-9", "10-14")),
    signifikante_indkomst$P_vaerdi
  ),
]
# 6. VIS RESULTATER
options(scipen = 999)
cat("\nAntal planlagte regressioner:\n")
print(nrow(alle_indkomst))
cat("\nModelstatus:\n")
print(table(
  alle_indkomst$Model,
  alle_indkomst$Status
))
cat("\nSignifikante resultater pr. model og alder:\n")
print(table(
  factor(signifikante_indkomst$Model, levels = specs$Model),
  factor(signifikante_indkomst$Alder,
         levels = c("5-9", "10-14"))
))
View(alle_indkomst)
View(signifikante_indkomst)
# ============================================================
# GEM RESULTATER MED INDKOMSTKONTROL
# ============================================================
mappe <- file.path(
  path.expand("~/Desktop"),
  "SUNDHED X NITRAT, VANDVÆRK - 16 DIAGNOSER, INDKOMSTKONTROL"
)
dir.create(mappe, recursive = TRUE, showWarnings = FALSE)
# Alle resultater
write.csv2(
  alle_indkomst,
  file.path(mappe, "ALLE_RESULTATER.csv"),
  row.names = FALSE
)
# Signifikante resultater
write.csv2(
  signifikante_indkomst,
  file.path(mappe, "SIGNIFIKANTE_RESULTATER.csv"),
  row.names = FALSE
)
# Separate tabeller for alle seks modeller
for (model in c("HOVED", "RB1", "RB2", "RB3", "RB4", "RB5")) {
  write.csv2(
    subset(alle_indkomst, Model == model),
    file.path(mappe, paste0("RESULTATER_", model, ".csv")),
    row.names = FALSE
  )
}
# Gem R-objekter
save(
  alle_indkomst,
  signifikante_indkomst,
  file = file.path(mappe, "REGRESSIONSRESULTATER.RData")
)
cat("\nResultater med indkomst gemt i:\n", mappe, "\n")

R version 4.5.2 (2025-10-31) -- "[Not] Part in a Rumble"
Copyright (C) 2025 The R Foundation for Statistical Computing
Platform: aarch64-apple-darwin20

R is free software and comes with ABSOLUTELY NO WARRANTY.
You are welcome to redistribute it under certain conditions.
Type 'license()' or 'licence()' for distribution details.

Natural language support but running in an English locale

R is a collaborative project with many contributors.
Type 'contributors()' for more information and
'citation()' on how to cite R or R packages in publications.

Type 'demo()' for some demos, 'help()' for on-line help, or
'help.start()' for an HTML browser interface to help.
Type 'q()' to quit R.

> 
  > # ============================================================
> # SUNDHED X NITRAT - VANDVAERK
  > # 16 diagnoser, 2 aldersgrupper, 6 specifikationer
  > # ALLE MODELLER MED INDKOMSTKONTROL
  > # Ingen filer gemmes
  > # ============================================================
> 
  > library(fixest)
> 
  > # 1. INDLAES PANEL
  > data <- read.csv(
    +     file.choose(),
    +     sep = ";",
    +     dec = ".",
    +     fileEncoding = "UTF-8-BOM",
    +     stringsAsFactors = FALSE
    + )
> 
  > stopifnot(
    +     nrow(data) == 20384,
    +     length(unique(data$diagnose_id)) == 16
    + )
> 
  > data$kommunekode <- factor(data$kommunekode)
> data$aar <- factor(data$aar)
> 
  > # 2. ALLE SEKS SPECIFIKATIONER
  > specs <- data.frame(
    +     Model = c("HOVED", "RB1", "RB2", "RB3", "RB4", "RB5"),
    +     Min_proever = c(1, 1, 3, 3, 1, 3),
    +     Min_aar_6 = c(3, 1, 1, 3, 4, 4),
    +     Min_aar_11 = c(6, 1, 1, 6, 8, 8)
    + )
> 
  > resultater <- list()
> k <- 0
> 
  > # 3. KOER ALLE REGRESSIONER
  > for (s in seq_len(nrow(specs))) {
    +     
      +     spec <- specs[s, ]
      +     
        +     for (v in c(6, 11)) {
          +         
            +         alder <- if (v == 6) "5-9" else "10-14"
            +         suffix <- if (v == 6) "5_9" else "10_14"
            +         
              +         min_aar <- if (v == 6) {
                +             spec$Min_aar_6
                +         } else {
                  +             spec$Min_aar_11
                  +         }
              +         
                +         prefix <- paste0(
                  +             v, "aar_vandvaerk_samlet_kombineret_min",
                  +             spec$Min_proever, "proeve"
                  +         )
                +         
                  +         nitrat_kol <- paste0("nitrat_", prefix, "_mg_l")
                  +         aar_kol <- paste0("antal_maaleaar_", prefix)
                  +         
                    +         indkomst_kol <- paste0(
                      +             "indkomst_", v, "aar_gns_reel_2015_kr"
                      +         )
                    +         
                      +         indkomstaar_kol <- paste0(
                        +             "antal_indkomstaar_", v, "aar"
                        +         )
                      +         
                        +         # Kontroller relevante kolonner
                        +         stopifnot(all(c(
                          +             paste0("indlagte_", suffix),
                          +             paste0("befolkning_", suffix),
                          +             nitrat_kol,
                          +             aar_kol,
                          +             indkomst_kol,
                          +             indkomstaar_kol
                          +         ) %in% names(data)))
                      +         
                        +         for (id in sort(unique(data$diagnose_id))) {
                          +             
                            +             d <- data[data$diagnose_id == id, ]
                            +             
                              +             navn <- d$diagnose[1]
                              +             
                                +             d$y <- as.numeric(
                                  +                 d[[paste0("indlagte_", suffix)]]
                                  +             )
                                +             
                                  +             d$pop <- as.numeric(
                                    +                 d[[paste0("befolkning_", suffix)]]
                                    +             )
                                  +             
                                    +             d$nitrat <- as.numeric(d[[nitrat_kol]])
                                    +             d$maaleaar <- as.numeric(d[[aar_kol]])
                                    +             
                                      +             d$indkomst <- as.numeric(d[[indkomst_kol]])
                                      +             d$indkomstaar <- as.numeric(d[[indkomstaar_kol]])
                                      +             
                                        +             # Samme nitratkrav som uden indkomst
                                        +             # Indkomst skal daekke alle 6 eller 11 aar
                                        +             d <- d[
                                          +                 is.finite(d$y) &
                                            +                     d$y >= 0 &
                                            +                     is.finite(d$pop) &
                                            +                     d$pop > 0 &
                                            +                     is.finite(d$nitrat) &
                                            +                     is.finite(d$maaleaar) &
                                            +                     d$maaleaar >= min_aar &
                                            +                     is.finite(d$indkomst) &
                                            +                     d$indkomst > 0 &
                                            +                     is.finite(d$indkomstaar) &
                                            +                     d$indkomstaar == v,
                                          +                 ,
                                          +                 drop = FALSE
                                          +             ]
                                        +             
                                          +             d$log_indkomst <- log(d$indkomst)
                                          +             
                                            +             N_kandidater <- nrow(d)
                                            +             
                                              +             beta <- se <- p <- NA_real_
                                              +             effekt <- nedre <- oevre <- NA_real_
                                              +             beta_indkomst <- p_indkomst <- NA_real_
                                              +             N_model <- NA_integer_
                                              +             status <- "OK"
                                              +             
                                                +             # Kontrol af datagrundlag
                                                +             if (
                                                  +                 N_kandidater < 100 ||
                                                  +                 sum(d$y) == 0 ||
                                                  +                 length(unique(d$nitrat)) < 2 ||
                                                  +                 length(unique(d$log_indkomst)) < 2 ||
                                                  +                 length(unique(d$kommunekode)) < 2
                                                  +             ) {
                                                  +                 
                                                    +                 status <- "Utilstraekkelige data"
                                                    +                 
                                                      +             } else {
                                                        +                 
                                                          +                 fit <- tryCatch(
                                                            +                     suppressWarnings(
                                                              +                         fepois(
                                                                +                             y ~ nitrat + log_indkomst |
                                                                  +                                 kommunekode + aar,
                                                                +                             data = d,
                                                                +                             offset = ~log(pop),
                                                                +                             vcov = ~kommunekode,
                                                                +                             notes = FALSE,
                                                                +                             warn = FALSE
                                                                +                         )
                                                              +                     ),
                                                            +                     error = function(e) NULL
                                                            +                 )
                                                          +                 
                                                            +                 if (is.null(fit)) {
                                                              +                     
                                                                +                     status <- "Estimation mislykkedes"
                                                                +                     
                                                                  +                 } else {
                                                                    +                     
                                                                      +                     N_model <- nobs(fit)
                                                                      +                     
                                                                        +                     if (
                                                                          +                         !is.null(fit$convStatus) &&
                                                                          +                         !isTRUE(fit$convStatus)
                                                                          +                     ) {
                                                                          +                         
                                                                            +                         status <- "Ikke konvergeret"
                                                                            +                         
                                                                              +                     } else {
                                                                                +                         
                                                                                  +                         ct <- tryCatch(
                                                                                    +                             coeftable(fit, vcov = ~kommunekode),
                                                                                    +                             error = function(e) NULL
                                                                                    +                         )
                                                                                  +                         
                                                                                    +                         if (
                                                                                      +                             is.null(ct) ||
                                                                                      +                             !all(c(
                                                                                        +                                 "nitrat", "log_indkomst"
                                                                                        +                             ) %in% rownames(ct))
                                                                                      +                         ) {
                                                                                      +                             
                                                                                        +                             status <- "Variabel ikke identificeret"
                                                                                        +                             
                                                                                          +                         } else {
                                                                                            +                             
                                                                                              +                             beta <- unname(ct["nitrat", 1])
                                                                                              +                             se <- unname(ct["nitrat", 2])
                                                                                              +                             p <- unname(ct["nitrat", 4])
                                                                                              +                             
                                                                                                +                             beta_indkomst <- unname(
                                                                                                  +                                 ct["log_indkomst", 1]
                                                                                                  +                             )
                                                                                                +                             
                                                                                                  +                             p_indkomst <- unname(
                                                                                                    +                                 ct["log_indkomst", 4]
                                                                                                    +                             )
                                                                                                  +                             
                                                                                                    +                             if (
                                                                                                      +                                 !all(is.finite(c(
                                                                                                        +                                     beta, se, p,
                                                                                                        +                                     beta_indkomst, p_indkomst
                                                                                                        +                                 ))) ||
                                                                                                      +                                 se <= 0 ||
                                                                                                      +                                 p < 0 || p > 1 ||
                                                                                                      +                                 p_indkomst < 0 || p_indkomst > 1 ||
                                                                                                      +                                 N_model < 100
                                                                                                      +                             ) {
                                                                                                      +                                 
                                                                                                        +                                 status <- "Ugyldigt estimat"
                                                                                                        +                                 p <- NA_real_
                                                                                                        +                                 
                                                                                                          +                             } else {
                                                                                                            +                                 
                                                                                                              +                                 # Procentvis effekt pr. 1 mg/L nitrat
                                                                                                              +                                 effekt <- 100 * expm1(beta)
                                                                                                              +                                 
                                                                                                                +                                 # 95 procent konfidensinterval
                                                                                                                +                                 nedre <- 100 * expm1(
                                                                                                                  +                                     beta - 1.96 * se
                                                                                                                  +                                 )
                                                                                                                +                                 
                                                                                                                  +                                 oevre <- 100 * expm1(
                                                                                                                    +                                     beta + 1.96 * se
                                                                                                                    +                                 )
                                                                                                                  +                                 
                                                                                                                    +                                 if (!all(is.finite(c(
                                                                                                                      +                                     effekt, nedre, oevre
                                                                                                                      +                                 )))) {
                                                                                                                      +                                     status <- "Ugyldigt konfidensinterval"
                                                                                                                      +                                     p <- NA_real_
                                                                                                                      +                                 }
                                                                                                                  +                             }
                                                                                                  +                         }
                                                                                  +                     }
                                                                      +                 }
                                                          +             }
                                              +             
                                                +             k <- k + 1
                                                +             
                                                  +             resultater[[k]] <- data.frame(
                                                    +                 Model = spec$Model,
                                                    +                 Kode = id,
                                                    +                 Diagnose = navn,
                                                    +                 Alder = alder,
                                                    +                 Min_maaleaar = min_aar,
                                                    +                 Min_proever = spec$Min_proever,
                                                    +                 Beta = beta,
                                                    +                 SE = se,
                                                    +                 Effekt_pct = effekt,
                                                    +                 KI_nedre = nedre,
                                                    +                 KI_oevre = oevre,
                                                    +                 P_vaerdi = p,
                                                    +                 Beta_indkomst = beta_indkomst,
                                                    +                 P_indkomst = p_indkomst,
                                                    +                 N_model = N_model,
                                                    +                 N_kandidater = N_kandidater,
                                                    +                 Indlaeggelser = sum(d$y),
                                                    +                 Status = status
                                                    +             )
                                                  +         }
                      +     }
      + }
The variable 'log_indkomst' has been removed because of collinearity (see $collin.var).
The variable 'log_indkomst' has been removed because of collinearity (see $collin.var).
The variable 'log_indkomst' has been removed because of collinearity (see $collin.var).
The variable 'log_indkomst' has been removed because of collinearity (see $collin.var).
The variable 'log_indkomst' has been removed because of collinearity (see $collin.var).
The variable 'log_indkomst' has been removed because of collinearity (see $collin.var).
> 
  > # 4. ALLE RESULTATER
  > alle_indkomst <- do.call(rbind, resultater)
> 
  > # 5. SIGNIFIKANTE RESULTATER
  > signifikante_indkomst <- subset(
    +     alle_indkomst,
    +     Status == "OK" &
      +         is.finite(P_vaerdi) &
      +         P_vaerdi <= 0.05 &
      +         N_model >= 100
    + )
> 
  > signifikante_indkomst <- signifikante_indkomst[
    +     order(
      +         match(signifikante_indkomst$Model, specs$Model),
      +         match(signifikante_indkomst$Alder, c("5-9", "10-14")),
      +         signifikante_indkomst$P_vaerdi
      +     ),
    + ]
> 
  > # 6. VIS RESULTATER
  > options(scipen = 999)
> 
  > cat("\nAntal planlagte regressioner:\n")

Antal planlagte regressioner:
  > print(nrow(alle_indkomst))
[1] 192
> 
  > cat("\nModelstatus:\n")

Modelstatus:
  > print(table(
    +     alle_indkomst$Model,
    +     alle_indkomst$Status
    + ))

Estimation mislykkedes Ikke konvergeret OK Ugyldigt estimat Utilstraekkelige data
HOVED                      2                1 22                6                     1
RB1                        2                1 22                6                     1
RB2                        2                1 22                6                     1
RB3                        3                1 21                6                     1
RB4                        2                1 22                6                     1
RB5                        3                1 21                6                     1
> 
  > cat("\nSignifikante resultater pr. model og alder:\n")

Signifikante resultater pr. model og alder:
  > print(table(
    +     factor(signifikante_indkomst$Model, levels = specs$Model),
    +     factor(signifikante_indkomst$Alder,
                 +            levels = c("5-9", "10-14"))
    + ))

5-9 10-14
HOVED   0     2
RB1     0     2
RB2     1     3
RB3     0     3
RB4     0     2
RB5     0     1
> 
  > View(alle_indkomst)
> View(signifikante_indkomst)
> 
  > 
  > # ============================================================
> # GEM RESULTATER MED INDKOMSTKONTROL
  > # ============================================================
> 
  > mappe <- file.path(
    +     path.expand("~/Desktop"),
    +     "SUNDHED X NITRAT, VANDVÆRK - 16 DIAGNOSER, INDKOMSTKONTROL"
    + )
> 
  > dir.create(mappe, recursive = TRUE, showWarnings = FALSE)
> 
  > # Alle resultater
  > write.csv2(
    +     alle_indkomst,
    +     file.path(mappe, "ALLE_RESULTATER.csv"),
    +     row.names = FALSE
    + )
> 
  > # Signifikante resultater
  > write.csv2(
    +     signifikante_indkomst,
    +     file.path(mappe, "SIGNIFIKANTE_RESULTATER.csv"),
    +     row.names = FALSE
    + )
> 
  > # Separate tabeller for alle seks modeller
  > for (model in c("HOVED", "RB1", "RB2", "RB3", "RB4", "RB5")) {
    +     
      +     write.csv2(
        +         subset(alle_indkomst, Model == model),
        +         file.path(mappe, paste0("RESULTATER_", model, ".csv")),
        +         row.names = FALSE
        +     )
    + }
> 
  > # Gem R-objekter
  > save(
    +     alle_indkomst,
    +     signifikante_indkomst,
    +     file = file.path(mappe, "REGRESSIONSRESULTATER.RData")
    + )
> 
  > cat("\nResultater med indkomst gemt i:\n", mappe, "\n")

Resultater med indkomst gemt i:
  /Users/seb/Desktop/SUNDHED X NITRAT, VANDVÆRK - 16 DIAGNOSER, INDKOMSTKONTROL 