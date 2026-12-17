library(igraph)
library(ggplot2)
library(scales)
library(dplyr)

# --- SEGÉDFÜGGVÉNY AZ ÉKEZETHELYES (UTF-8 BOM) CSV MENTÉSHEZ ---
mentes_utf8_csv <- function(df, fajl_utvonal) {
  con <- file(fajl_utvonal, open = "w", encoding = "UTF-8")
  writeLines("\ufeff", con, sep = "") # BOM (Byte Order Mark) beírása
  write.csv(df, con, row.names = FALSE)
  close(con)
}

# ==============================================================================
# 1. HÁLÓZAT GENERÁLÓ MODULOK ÉS MENTÉS (világmodellek)
# ==============================================================================

general_erdos_renyi <- function(csucs_db = 900, kapcsolati_sugar = 0.06) {
  g <- sample_grg(nodes = csucs_db, radius = kapcsolati_sugar, coords = TRUE)
  comp <- components(g)
  g <- induced_subgraph(g, which(comp$membership == which.max(comp$csize)))
  V(g)$x <- V(g)$x * 30
  V(g)$y <- V(g)$y * 30
  E(g)$weight <- sample(1:5, ecount(g), replace = TRUE)
  return(g)
}

general_uthatozat_racs <- function(sorok = 22, oszlopok = 22, torles_arany = 0.08) {
  g <- make_lattice(dimvector = c(sorok, oszlopok))
  V(g)$x <- rep(1:oszlopok, each = sorok)
  V(g)$y <- rep(1:sorok, times = oszlopok)
  torlendo_db <- floor(ecount(g) * torles_arany)
  if(torlendo_db > 0) g <- delete_edges(g, sample(E(g), torlendo_db))
  comp <- components(g)
  g <- induced_subgraph(g, which(comp$membership == which.max(comp$csize)))
  E(g)$weight <- sample(1:2, ecount(g), replace = TRUE)
  
  return(g)
}

betolt_valos_graf <- function(varos_nev) {
  varos_kapitalizalva <- paste0(toupper(substr(varos_nev, 1, 1)), substring(varos_nev, 2))
  edges_file <- sprintf("graphs/%s/%s_w_edges.csv", varos_nev, varos_kapitalizalva)
  nodes_file <- sprintf("graphs/%s/%s_w_nodes.csv", varos_nev, varos_kapitalizalva)
  
  if (!file.exists(edges_file) | !file.exists(nodes_file)) {
    warning(sprintf("Nem találhatók a fájlok: %s vagy %s", edges_file, nodes_file))
    return(NULL)
  }
  
  g <- graph_from_data_frame(d = read.csv(edges_file, sep = ";", encoding = "UTF-8"), 
                             vertices = read.csv(nodes_file, sep = ";", encoding = "UTF-8"), directed = FALSE)
  comp <- components(g)
  g <- induced_subgraph(g, which(comp$membership == which.max(comp$csize)))
  if (!"weight" %in% edge_attr_names(g)) {
    E(g)$weight <- sample(1:5, ecount(g), replace = TRUE)
  }
  return(g)
}

# ==============================================================================
# 2. ADATGENERÁTOROK (kérések, futárok, éttermek)
# ==============================================================================

general_ettermek <- function(g, etterem_db) {
  return(as.numeric(sample(V(g), etterem_db)))
}

general_keresek <- function(g, ettermek, keres_db, max_ido) {
  erkezesi_idok <- sort(sample(0:max_ido, keres_db, replace = TRUE))
  lapply(1:keres_db, function(i) {
    list(id = i, ido = erkezesi_idok[i], 
         from = sample(ettermek, 1), 
         to = as.numeric(sample(V(g), 1)))
  })
}

general_futarok <- function(g, futar_db) {
  tipusok <- data.frame(
    tipus = c("Bicikli", "Motor", "Auto"),
    sebesseg = c(1.0, 1.5, 2.0),
    piheno_limit = c(3, 5, 8),
    piheno_ido = c(10, 15, 20)
  )
  
  futarok <- data.frame(
    id = paste0("Futar_", 1:futar_db),
    pozicio = as.numeric(sample(V(g), futar_db, replace = TRUE)),
    tipus = sample(c("Bicikli", "Motor", "Auto"), futar_db, replace = TRUE, prob = c(0.4, 0.4, 0.2)),
    szabad_ettol = 0,
    muszak_kezdet = sample(0:60, futar_db, replace = TRUE),
    muszak_veg = sample(180:300, futar_db, replace = TRUE),
    kiszallitasok_szama = 0, hasznos_tav = 0, ures_tav = 0, bevetel = 0,
    stringsAsFactors = FALSE
  )
  return(merge(futarok, tipusok, by = "tipus"))
}

# ==============================================================================
# 3. DISZPÉCSER STRATÉGIA MODULOK (Összesen 5 db)
# ==============================================================================

kalkulal_erkezesi_idoket <- function(tavolsagok, futarok, aktualis_ido) {
  ido_utazas <- tavolsagok / futarok$sebesseg
  varakozas <- pmax(0, futarok$szabad_ettol - aktualis_ido)
  return(ido_utazas + varakozas)
}

# 1. Mohó
strategia_moho_legkozelebbi <- function(tav_felvetelig, elerheto_futarok, aktualis_ido) {
  osszes_ido <- kalkulal_erkezesi_idoket(tav_felvetelig, elerheto_futarok, aktualis_ido)
  return(elerheto_futarok$id[which.min(osszes_ido)])
}

# 2. Bevétel-kiegyenlítő
strategia_bevetel_kiegyenlo <- function(tav_felvetelig, elerheto_futarok, aktualis_ido) {
  osszes_ido <- kalkulal_erkezesi_idoket(tav_felvetelig, elerheto_futarok, aktualis_ido)
  szoba_johet <- which(osszes_ido <= 30)
  if (length(szoba_johet) == 0) return(elerheto_futarok$id[which.min(osszes_ido)])
  return(elerheto_futarok$id[szoba_johet][which.min(elerheto_futarok$bevetel[szoba_johet])])
}

# 3. Környezetbarát (bicikli preferált)
strategia_kornyezetbarat <- function(tav_felvetelig, elerheto_futarok, aktualis_ido) {
  osszes_ido <- kalkulal_erkezesi_idoket(tav_felvetelig, elerheto_futarok, aktualis_ido)
  biciklis_idx <- which(elerheto_futarok$tipus == "Bicikli" & osszes_ido <= 25)
  if (length(biciklis_idx) > 0) {
    legjobb_biciklis <- biciklis_idx[which.min(osszes_ido[biciklis_idx])]
    return(elerheto_futarok$id[legjobb_biciklis])
  }
  return(elerheto_futarok$id[which.min(osszes_ido)])
}

# 4. Pihenő-elkerülő
strategia_piheno_elkerulo <- function(tav_felvetelig, elerheto_futarok, aktualis_ido) {
  osszes_ido <- kalkulal_erkezesi_idoket(tav_felvetelig, elerheto_futarok, aktualis_ido)
  hatralevo_fuvarok <- elerheto_futarok$piheno_limit - (elerheto_futarok$kiszallitasok_szama %% elerheto_futarok$piheno_limit)
  biztonsagos_idx <- which(hatralevo_fuvarok > 1 & osszes_ido <= 30)
  if (length(biztonsagos_idx) > 0) {
    legjobb <- biztonsagos_idx[which.min(osszes_ido[biztonsagos_idx])]
    return(elerheto_futarok$id[legjobb])
  }
  return(elerheto_futarok$id[which.min(osszes_ido)])
}

# 5. Munkateher-kiegyenlítő (fuvarok száma alapján)
strategia_munkateher_kiegyenlo <- function(tav_felvetelig, elerheto_futarok, aktualis_ido) {
  osszes_ido <- kalkulal_erkezesi_idoket(tav_felvetelig, elerheto_futarok, aktualis_ido)
  szoba_johet <- which(osszes_ido <= 30)
  if (length(szoba_johet) == 0) return(elerheto_futarok$id[which.min(osszes_ido)])
  kandidatusok <- elerheto_futarok[szoba_johet, ]
  return(kandidatusok$id[which.min(kandidatusok$kiszallitasok_szama)])
}

# ==============================================================================
# 4. A FŐ SZIMULÁCIÓS MOTOR (gyorsított, mátrix-alapú)
# ==============================================================================

futtat_szimulacio <- function(dist_mat, keresek, futarok, strategia_fv, sla_limit = 45, dijszabas = 1000) {
  sla_sikeres <- 0; sla_bukott <- 0
  for (keres in keresek) {
    aktualis_ido <- keres$ido
    aktiv_idx <- which(futarok$muszak_kezdet <= aktualis_ido & futarok$muszak_veg >= aktualis_ido)
    if (length(aktiv_idx) == 0) next 
    
    aktiv_futarok <- futarok[aktiv_idx, ]
    tav_felvetelig <- dist_mat[cbind(aktiv_futarok$pozicio, keres$from)]
    tav_celig <- dist_mat[keres$from, keres$to]
    
    kivalasztott_id <- strategia_fv(tav_felvetelig, aktiv_futarok, aktualis_ido)
    idx <- which(futarok$id == kivalasztott_id)
    
    t_felvetel <- tav_felvetelig[which(aktiv_futarok$id == kivalasztott_id)]
    munkatemp <- futarok$sebesseg[idx]
    
    indulas_ideje <- max(aktualis_ido, futarok$szabad_ettol[idx])
    erkezes_ideje <- indulas_ideje + (t_felvetel / munkatemp) + (tav_celig / munkatemp)
    
    if ((erkezes_ideje - aktualis_ido) <= sla_limit) sla_sikeres <- sla_sikeres + 1 else sla_bukott <- sla_bukott + 1
    
    futarok$ures_tav[idx] <- futarok$ures_tav[idx] + t_felvetel
    futarok$hasznos_tav[idx] <- futarok$hasznos_tav[idx] + tav_celig
    futarok$bevetel[idx] <- futarok$bevetel[idx] + (tav_celig * dijszabas)
    futarok$pozicio[idx] <- keres$to
    futarok$kiszallitasok_szama[idx] <- futarok$kiszallitasok_szama[idx] + 1
    futarok$szabad_ettol[idx] <- erkezes_ideje
    
    if (futarok$kiszallitasok_szama[idx] %% futarok$piheno_limit[idx] == 0) {
      futarok$szabad_ettol[idx] <- futarok$szabad_ettol[idx] + futarok$piheno_ido[idx]
    }
  }
  cat(sprintf("-> SLA sikeres (<= %dp): %d | SLA bukott (> %dp): %d\n", sla_limit, sla_sikeres, sla_limit, sla_bukott))
  attr(futarok, "sla_sikeres") <- sla_sikeres
  attr(futarok, "sla_bukott") <- sla_bukott
  return(futarok)
}

# ==============================================================================
# 5. PARAMÉTERVIZSGÁLAT MODUL
# ==============================================================================

futtat_parametervizsgalat <- function(dist_mat, g, ettermek, varos_nev, sla_limit, mentes_mappa) {
  cat("\n========== PARAMÉTERVIZSGÁLAT INDÍTÁSA ==========\n")
  set.seed(123) 
  keresek <- general_keresek(g, ettermek, keres_db = 500, max_ido = 240)
  futar_letszamok <- seq(10, 60, by = 10)
  eredmenyek <- data.frame(Futar_db = integer(), Sikeres = integer(), Bukott = integer(), Szazalek = numeric())
  
  for (letszam in futar_letszamok) {
    cat(sprintf("Futárok: %d... ", letszam))
    futarok <- general_futarok(g, futar_db = letszam)
    capture.output(eredmeny <- futtat_szimulacio(dist_mat, keresek, futarok, strategia_moho_legkozelebbi, sla_limit))
    sikeres <- attr(eredmeny, "sla_sikeres"); bukott <- attr(eredmeny, "sla_bukott")
    eredmenyek <- rbind(eredmenyek, data.frame(Futar_db = letszam, Sikeres = sikeres, Bukott = bukott, Szazalek = (sikeres/500)*100))
    cat(sprintf("SLA: %.1f%%\n", (sikeres/500)*100))
  }
  
  fajl_utvonal <- file.path(mentes_mappa, sprintf("parametervizsgalat_%s.csv", varos_nev))
  mentes_utf8_csv(eredmenyek, fajl_utvonal)
  return(eredmenyek)
}

# ==============================================================================
# 6. NAPI MŰSZAK-OPTIMALIZÁCIÓ MODUL
# ==============================================================================

futtat_napi_optimalizacio <- function(dist_mat, g, ettermek, varos_nev, sla_limit, mentes_mappa) {
  cat("\n========== NAPI MŰSZAK-OPTIMALIZÁCIÓ ==========\n")
  idoszakok <- data.frame(
    nev = c("08-10 (Reggel)", "10-12 (Délelőtt)", "12-14 (Ebéd)", "14-16 (Délután)", 
            "16-18 (Kora este)", "18-20 (Vacsora)", "20-22 (Késő este)", "22-24 (Éjjel)"),
    min_r = c(40, 100, 350, 100, 150, 400, 150, 30), max_r = c(100, 200, 550, 180, 300, 650, 350, 80),
    kivant_sla = 90
  )
  set.seed(123)
  idoszakok$rendeles_db <- mapply(function(min_val, max_val) sample(min_val:max_val, 1), idoszakok$min_r, idoszakok$max_r)
  idealis_futar_letszam <- numeric(nrow(idoszakok))
  
  for (i in 1:nrow(idoszakok)) {
    keres_db <- idoszakok$rendeles_db[i]
    cat(sprintf("--- Időszak %d/8: %d rendelés ---\n", i, keres_db))
    set.seed(123 + i) 
    keresek <- general_keresek(g, ettermek, keres_db, max_ido = 120)
    letszamok <- seq(10, 150, by = 10); megvan = FALSE
    
    for (letszam in letszamok) {
      futarok <- general_futarok(g, futar_db = letszam); futarok$muszak_kezdet <- 0; futarok$muszak_veg <- 120 
      capture.output(eredmeny <- futtat_szimulacio(dist_mat, keresek, futarok, strategia_moho_legkozelebbi, sla_limit))
      szazalek <- (attr(eredmeny, "sla_sikeres") / keres_db) * 100
      if (szazalek >= idoszakok$kivant_sla[i]) {
        idealis_futar_letszam[i] <- letszam; megvan = TRUE
        cat(sprintf("-> MEGVAN! %d futárral (SLA: %.1f%%)\n", letszam, szazalek)); break 
      }
    }
    if (!megvan) idealis_futar_letszam[i] <- max(letszamok)
  }
  eredmeny_df <- data.frame(Idoszak = idoszakok$nev, Rendeles_db = idoszakok$rendeles_db, Futar_db = idealis_futar_letszam)
  
  fajl_utvonal <- file.path(mentes_mappa, sprintf("napi_optimalizacio_%s.csv", varos_nev))
  mentes_utf8_csv(eredmeny_df, fajl_utvonal)
  return(eredmeny_df)
}

# ==============================================================================
# 7. HÁLÓZATOK ELŐKÉSZÍTÉSE ÉS FŐ FUTTATÓ BLOKK (100x FUTTATÁS)
# ==============================================================================

set.seed(123)

varos            <- "szeged"
sla_celszam      <- 45
etterem_szam     <- 100
eredmeny_dir     <- "eredmenyek_100x"
futtatasok_szama <- 100

if (!dir.exists(eredmeny_dir)) {
  dir.create(eredmeny_dir)
  cat(sprintf("Létrehozva a mentési mappa: %s/\n", eredmeny_dir))
}

# --- HÁLÓZATOK ELŐKÉSZÍTÉSE ---
halozatok <- list()

# 1. Valós város (Szeged) betöltése
g_szeged <- betolt_valos_graf(varos)
if (!is.null(g_szeged)) {
  halozatok[["Szeged"]] <- g_szeged
} else {
  cat("\n[FIGYELEM]: A valós gráf nem található, Szeged kimarad.\n")
}

# 2. Manhattan (Rács) hálózat generálása
cat("\n[INFO]: Manhattan (Rács) hálózat generálása...\n")
halozatok[["Manhattan"]] <- general_uthatozat_racs()

# 3. Geometriai / Erdős-Rényi hálózat generálása (900 csúcs)
cat("\n[INFO]: Erdős-Rényi (Geometriai) hálózat generálása...\n")
halozatok[["Erdos_Renyi"]] <- general_erdos_renyi(csucs_db = 900, kapcsolati_sugar = 0.06)

# Globális gyűjtők az adatoknak és az előkalkulált mátrixoknak
osszesitett_futar_df_lista <- list()
osszesitett_sla_df_lista   <- list()
elokalkulalt_matrixok      <- list()
elokalkulalt_ettermek      <- list()

# --- FŐ CIKLUS HÁLÓZATONKÉNT ---
for (h_nev in names(halozatok)) {
  cat(sprintf("\n============= SZIMULÁCIÓ INDÍTÁSA: %s (%dx futtatás) =============\n", toupper(h_nev), futtatasok_szama))
  
  g_aktualis <- halozatok[[h_nev]]
  cat(sprintf("Gráf előkészítve: %d csúcs, %d él\n", vcount(g_aktualis), ecount(g_aktualis)))
  cat("Távolságmátrix előkalkulációja...\n")
  
  # Előkalkuláció és mentés későbbre (a 9. blokkhoz)
  dist_mat <- distances(g_aktualis, weights = E(g_aktualis)$weight)
  ettermek_varos <- general_ettermek(g_aktualis, etterem_db = etterem_szam)
  elokalkulalt_matrixok[[h_nev]] <- dist_mat
  elokalkulalt_ettermek[[h_nev]] <- ettermek_varos
  
  osszes_eredmeny_lista <- list()
  osszes_sla_lista <- list()
  
  for (run_id in 1:futtatasok_szama) {
    if (run_id %% 10 == 0) cat(sprintf("--- %s: %d. / %d FUTTATÁS KÉSZ...\n", toupper(h_nev), run_id, futtatasok_szama))
    
    set.seed(run_id)
    
    keresek_varos <- general_keresek(g_aktualis, ettermek_varos, keres_db = 500, max_ido = 240)
    futarok_varos <- general_futarok(g_aktualis, futar_db = 60)
    
    capture.output(eredmeny_moho <- futtat_szimulacio(dist_mat, keresek_varos, futarok_varos, strategia_moho_legkozelebbi, sla_celszam))
    capture.output(eredmeny_bevetel <- futtat_szimulacio(dist_mat, keresek_varos, futarok_varos, strategia_bevetel_kiegyenlo, sla_celszam))
    capture.output(eredmeny_zold <- futtat_szimulacio(dist_mat, keresek_varos, futarok_varos, strategia_kornyezetbarat, sla_celszam))
    capture.output(eredmeny_piheno <- futtat_szimulacio(dist_mat, keresek_varos, futarok_varos, strategia_piheno_elkerulo, sla_celszam))
    capture.output(eredmeny_teher <- futtat_szimulacio(dist_mat, keresek_varos, futarok_varos, strategia_munkateher_kiegyenlo, sla_celszam))
    
    df_run <- rbind(
      transform(eredmeny_moho, Strategia = "Mohó", Run_ID = run_id, Halozat = h_nev),
      transform(eredmeny_bevetel, Strategia = "Pénz-Kiegyenlítő", Run_ID = run_id, Halozat = h_nev),
      transform(eredmeny_zold, Strategia = "Környezetbarát", Run_ID = run_id, Halozat = h_nev),
      transform(eredmeny_piheno, Strategia = "Pihenő-Elkerülő", Run_ID = run_id, Halozat = h_nev),
      transform(eredmeny_teher, Strategia = "Teher-Kiegyenlítő", Run_ID = run_id, Halozat = h_nev)
    )
    osszes_eredmeny_lista[[run_id]] <- df_run
    
    sla_run <- data.frame(
      Run_ID = run_id,
      Halozat = h_nev,
      Strategia = c("Mohó", "Pénz-Kiegyenlítő", "Környezetbarát", "Pihenő-Elkerülő", "Teher-Kiegyenlítő"),
      SLA_Sikeres = c(attr(eredmeny_moho, "sla_sikeres"), attr(eredmeny_bevetel, "sla_sikeres"), 
                      attr(eredmeny_zold, "sla_sikeres"), attr(eredmeny_piheno, "sla_sikeres"), 
                      attr(eredmeny_teher, "sla_sikeres")),
      SLA_Bukott = c(attr(eredmeny_moho, "sla_bukott"), attr(eredmeny_bevetel, "sla_bukott"), 
                     attr(eredmeny_zold, "sla_bukott"), attr(eredmeny_piheno, "sla_bukott"), 
                     attr(eredmeny_teher, "sla_bukott"))
    )
    osszes_sla_lista[[run_id]] <- sla_run
  }
  
  df_halozat_futarok <- do.call(rbind, osszes_eredmeny_lista)
  df_halozat_sla <- do.call(rbind, osszes_sla_lista)
  
  mentes_utf8_csv(df_halozat_futarok, file.path(eredmeny_dir, sprintf("futar_adatok_%s_%dx.csv", h_nev, futtatasok_szama)))
  mentes_utf8_csv(df_halozat_sla, file.path(eredmeny_dir, sprintf("sla_adatok_%s_%dx.csv", h_nev, futtatasok_szama)))
  
  osszesitett_futar_df_lista[[h_nev]] <- df_halozat_futarok
  osszesitett_sla_df_lista[[h_nev]] <- df_halozat_sla
}

# --- MINDEN HÁLÓZAT ADATAINAK EGYESÍTÉSE ---
df_vegleges_futarok_teljes <- do.call(rbind, osszesitett_futar_df_lista)
df_vegleges_sla_teljes <- do.call(rbind, osszesitett_sla_df_lista)

mentes_utf8_csv(df_vegleges_futarok_teljes, file.path(eredmeny_dir, "TELJES_futar_adatok_osszes_halozat.csv"))
mentes_utf8_csv(df_vegleges_sla_teljes, file.path(eredmeny_dir, "TELJES_sla_adatok_osszes_halozat.csv"))

cat(sprintf("\n[INFO] Minden szimuláció sikeresen lefutott. Eredmények a '%s' mappában!\n", eredmeny_dir))

# ==============================================================================
# 8. ELEMZÉS ÉS ÁBRÁZOLÁS (hálózatok összehasonlítása) + KÉPEK MENTÉSE
# ==============================================================================

szinek <- c("tomato", "steelblue", "forestgreen", "gold", "orchid")

# --- 1. SLA TELJESÍTMÉNY ÁBRÁZOLÁSA ---
df_sla_atlag <- df_vegleges_sla_teljes %>%
  mutate(SLA_Szazalek = (SLA_Sikeres / (SLA_Sikeres + SLA_Bukott)) * 100) %>%
  group_by(Halozat, Strategia) %>%
  summarise(
    Atlag_SLA_Szazalek = mean(SLA_Szazalek),
    Szoras_SLA = sd(SLA_Szazalek), 
    .groups = 'drop'
  )

plot_sla_kombinalt <- ggplot(df_sla_atlag, aes(x = Strategia, y = Atlag_SLA_Szazalek, fill = Strategia)) +
  geom_col(width = 0.7) +
  geom_errorbar(aes(ymin = Atlag_SLA_Szazalek - Szoras_SLA, ymax = Atlag_SLA_Szazalek + Szoras_SLA), 
                width = 0.2, alpha = 0.5) +
  facet_wrap(~Halozat) + 
  scale_fill_manual(values = szinek) +
  geom_text(aes(label = sprintf("%.1f%%", Atlag_SLA_Szazalek)), vjust = -1.5, size = 3.5) +
  labs(title = "SLA Teljesítmény Összehasonlítása a Hálózatokon (100 futtatás átlaga)",
       subtitle = "60 futárral – A fekete vonalak a 100 futtatás közötti szórást jelzik",
       x = "Stratégia", y = "SLA Teljesítés (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

print(plot_sla_kombinalt)
ggsave(file.path(eredmeny_dir, "plot_1_SLA_osszehasonlitas.png"), plot = plot_sla_kombinalt, width = 10, height = 6, dpi = 300)

# --- 2. BEVÉTELI EGYENLŐTLENSÉG ÁBRÁZOLÁSA (relatív szórás - CV%) ---
df_bevetel_egyenlotlenseg <- df_vegleges_futarok_teljes %>%
  group_by(Halozat, Strategia, Run_ID) %>%
  summarise(
    CV_Szazalek = ifelse(mean(bevetel) > 0, (sd(bevetel) / mean(bevetel)) * 100, 0),
    .groups = 'drop'
  ) %>%
  group_by(Halozat, Strategia) %>%
  summarise(
    Atlag_CV = mean(CV_Szazalek),
    .groups = 'drop'
  )

plot_bevetel_kombinalt <- ggplot(df_bevetel_egyenlotlenseg, aes(x = Strategia, y = Atlag_CV, fill = Strategia)) +
  geom_col(width = 0.7) +
  facet_wrap(~Halozat) + 
  scale_fill_manual(values = szinek) +
  geom_text(aes(label = sprintf("%.1f%%", Atlag_CV)), vjust = -0.5, size = 3.5) +
  labs(title = "Futárok közötti bevételi egyenlőtlenség stratégiánként",
       subtitle = "Relatív szórás (CV%) 100 szimuláció átlagában – Az alacsonyabb érték igazságosabb!",
       x = "Stratégia", y = "Bevételi egyenlőtlenség (CV %)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), 
        legend.position = "none")

print(plot_bevetel_kombinalt)
ggsave(file.path(eredmeny_dir, "plot_2_Bevetel_egyenlotlenseg.png"), plot = plot_bevetel_kombinalt, width = 10, height = 6, dpi = 300)

# --- 3. ÜRESJÁRATOK (URES_TAV) ÁBRÁZOLÁSA (flottaszintű átlag) ---
df_ures_atlag <- df_vegleges_futarok_teljes %>%
  group_by(Halozat, Strategia, Run_ID) %>%
  summarise(Napi_Ures_Atlag = mean(ures_tav), .groups = 'drop') %>%
  group_by(Halozat, Strategia) %>%
  summarise(
    Atlag_Ures_Tav = mean(Napi_Ures_Atlag),
    .groups = 'drop'
  )

plot_ures_kombinalt <- ggplot(df_ures_atlag, aes(x = Strategia, y = Atlag_Ures_Tav, fill = Strategia)) +
  geom_col(width = 0.7) +
  facet_wrap(~Halozat) + 
  scale_fill_manual(values = szinek) +
  geom_text(aes(label = sprintf("%.1f", Atlag_Ures_Tav)), vjust = -0.5, size = 3.5) +
  labs(title = "Futárok átlagos üresjárati távolsága stratégiánként",
       subtitle = "Mennyit utazik a futár üresen a felvételi pontig?",
       x = "Stratégia", y = "Átlagos Üresjárat (Távolságegység)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), 
        legend.position = "none")

print(plot_ures_kombinalt)
ggsave(file.path(eredmeny_dir, "plot_3_Uresjarat_osszehasonlitas.png"), plot = plot_ures_kombinalt, width = 10, height = 6, dpi = 300)

cat(sprintf("\n[INFO] Mind a 3 ábra sikeresen lementve a '%s' mappába PNG formátumban!\n", eredmeny_dir))

# ==============================================================================
# 9. PARAMÉTERVIZSGÁLAT ÉS NAPI MŰSZAK-OPTIMALIZÁCIÓ (kapacitástervezés)
# ==============================================================================
cat("\n========== KAPACITÁSTERVEZÉS ÉS PARAMÉTERVIZSGÁLAT ==========\n")

osszes_napi_opt <- list()
osszes_param_vizsgalat <- list()

for (h_nev in names(halozatok)) {
  cat(sprintf("\n--- %s hálózat vizsgálata ---\n", toupper(h_nev)))
  
  # Elővesszük a 7. blokkban már előkalkulált mátrixot és éttermeket
  g_aktualis     <- halozatok[[h_nev]]
  dist_mat       <- elokalkulalt_matrixok[[h_nev]]
  ettermek_varos <- elokalkulalt_ettermek[[h_nev]]
  
  # 1. Paramétervizsgálat (5. blokk függvénye)
  param_eredmeny <- futtat_parametervizsgalat(dist_mat, g_aktualis, ettermek_varos, h_nev, sla_celszam, eredmeny_dir)
  param_eredmeny$Halozat <- h_nev
  osszes_param_vizsgalat[[h_nev]] <- param_eredmeny
  
  # 2. Napi műszak-optimalizáció (6. blokk függvénye)
  napi_eredmeny <- futtat_napi_optimalizacio(dist_mat, g_aktualis, ettermek_varos, h_nev, sla_celszam, eredmeny_dir)
  napi_eredmeny$Halozat <- h_nev
  osszes_napi_opt[[h_nev]] <- napi_eredmeny
}

# Adatok egyesítése és mentése
df_param_teljes <- do.call(rbind, osszes_param_vizsgalat)
mentes_utf8_csv(df_param_teljes, file.path(eredmeny_dir, "TELJES_parametervizsgalat_halozatonkent.csv"))

df_napi_teljes <- do.call(rbind, osszes_napi_opt)
mentes_utf8_csv(df_napi_teljes, file.path(eredmeny_dir, "TELJES_napi_optimalizacio_halozatonkent.csv"))

# --- 4. ÁBRÁZOLÁS: NAPI FUTÁRIGÉNY ---
df_napi_teljes$Idoszak <- factor(df_napi_teljes$Idoszak, levels = unique(df_napi_teljes$Idoszak))
szinek_halozat <- c("Erdos_Renyi" = "forestgreen", "Manhattan" = "steelblue", "Szeged" = "tomato")

plot_napi_opt <- ggplot(df_napi_teljes, aes(x = Idoszak, y = Futar_db, fill = Halozat)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = Futar_db), position = position_dodge(width = 0.8), vjust = -0.5, size = 3.5) +
  scale_fill_manual(values = szinek_halozat) +
  labs(title = "Szükséges futárlétszám a 90%-os SLA eléréséhez napszakonként",
       subtitle = "Hálózatok összehasonlítása",
       x = "Napszak (Műszak)", y = "Minimálisan szükséges futárok száma", fill = "Hálózat") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")

print(plot_napi_opt)
ggsave(file.path(eredmeny_dir, "plot_4_Dinamikus_Futarigeny.png"), plot = plot_napi_opt, width = 12, height = 7, dpi = 300)

# --- 5. ÁBRÁZOLÁS: PARAMÉTERVIZSGÁLAT ---
plot_param <- ggplot(df_param_teljes, aes(x = Futar_db, y = Szazalek, color = Halozat, group = Halozat)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_color_manual(values = szinek_halozat) +
  labs(title = "SLA teljesülés alakulása a futárlétszám függvényében (Paramétervizsgálat)",
       subtitle = "500 rendelés esetén",
       x = "Futárok száma (db)", y = "SLA Teljesítés (%)", color = "Hálózat") +
  theme_minimal() +
  theme(legend.position = "bottom")

print(plot_param)
ggsave(file.path(eredmeny_dir, "plot_5_Parametervizsgalat.png"), plot = plot_param, width = 10, height = 6, dpi = 300)

cat(sprintf("\n[INFO] Minden vizsgálat lefutott, mind az 5 diagram mentve a '%s' mappába!\n", eredmeny_dir))

# ==============================================================================
# HÁLÓZATI TOPOLÓGIAI ÖSSZEFOGLALÓ TÁBLÁZAT (5.2. fejezethez)
# ==============================================================================
topologia_lista <- lapply(names(halozatok), function(h_nev) {
  g <- halozatok[[h_nev]]
  d_mat <- elokalkulalt_matrixok[[h_nev]]
  
  data.frame(
    Halozat         = h_nev,
    Csucsok_szama   = vcount(g),
    Elek_szama      = ecount(g),
    Atlagos_fokszam = round(mean(degree(g)), 2),
    Atlagos_elsuly  = round(mean(E(g)$weight), 2),
    Atlagos_uthossz = round(mean(d_mat[upper.tri(d_mat)]), 2),
    Atmero          = round(max(d_mat), 2)
  )
})

df_topologia <- do.call(rbind, topologia_lista)
print(df_topologia)
mentes_utf8_csv(df_topologia, file.path(eredmeny_dir, "TABLAZAT_1_Halozat_topologia.csv"))


# ==============================================================================
# 6. fejezet táblázatai
# ==============================================================================


library(dplyr)

eredmeny_dir <- "eredmenyek_100x"

# UTF-8 BOM CSV mentő függvény
mentes_utf8_csv <- function(df, fajlnev) {
  tmp <- tempfile()
  write.csv(df, tmp, row.names = FALSE, fileEncoding = "UTF-8")
  tartalom <- readBin(tmp, what = "raw", n = file.info(tmp)$size)
  unlink(tmp)
  con <- file(fajlnev, open = "wb")
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), tartalom), con)
  close(con)
}

# ==============================================================================
# 0. NYERS ÖSSZESÍTETT ADATOK BEOLVASÁSA
# ==============================================================================
df_sla   <- read.csv(file.path(eredmeny_dir, "TELJES_sla_adatok_osszes_halozat.csv"),
                     fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
df_futar <- read.csv(file.path(eredmeny_dir, "TELJES_futar_adatok_osszes_halozat.csv"),
                     fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
df_param <- read.csv(file.path(eredmeny_dir, "TELJES_parametervizsgalat_halozatonkent.csv"),
                     fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
df_napi  <- read.csv(file.path(eredmeny_dir, "TELJES_napi_optimalizacio_halozatonkent.csv"),
                     fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)

# ==============================================================================
# TABLAZAT 2: SLA STATISZTIKA (6.1. fejezethez)
# ==============================================================================
tablazat_2 <- df_sla %>%
  mutate(SLA_pct = (SLA_Sikeres / (SLA_Sikeres + SLA_Bukott)) * 100) %>%
  group_by(Halozat, Strategia) %>%
  summarise(
    Atlag_SLA_pct = round(mean(SLA_pct), 1),
    Szoras_SLA    = round(sd(SLA_pct), 1),
    Min_SLA_pct   = round(min(SLA_pct), 1),
    Max_SLA_pct   = round(max(SLA_pct), 1),
    Atlag_Sikeres = round(mean(SLA_Sikeres), 1),
    Atlag_Bukott  = round(mean(SLA_Bukott), 1),
    .groups = "drop"
  )

mentes_utf8_csv(tablazat_2, file.path(eredmeny_dir, "TABLAZAT_2_SLA_statisztika.csv"))

# ==============================================================================
# TABLAZAT 3: MÉLTÁNYOSSÁG ÉS BEVÉTEL (6.2. fejezethez)
# ==============================================================================
tablazat_3 <- df_futar %>%
  group_by(Halozat, Strategia, Run_ID) %>%
  summarise(
    Atlag_bev  = mean(bevetel),
    Min_bev    = min(bevetel),
    Max_bev    = max(bevetel),
    Ollo_bev   = max(bevetel) - min(bevetel),
    Bev_CV     = (sd(bevetel) / mean(bevetel)) * 100,
    Atlag_fuv  = mean(kiszallitasok_szama),
    Fuvar_CV   = (sd(kiszallitasok_szama) / mean(kiszallitasok_szama)) * 100,
    .groups = "drop"
  ) %>%
  group_by(Halozat, Strategia) %>%
  summarise(
    Atlag_bevetel_Ft = round(mean(Atlag_bev), 0),
    Min_bevetel_Ft   = round(mean(Min_bev), 0),
    Max_bevetel_Ft   = round(mean(Max_bev), 0),
    Max_Min_ollo_Ft  = round(mean(Ollo_bev), 0),
    Bevetel_CV_pct   = round(mean(Bev_CV), 1),
    Atlag_fuvar_db   = round(mean(Atlag_fuv), 2),
    Fuvar_CV_pct     = round(mean(Fuvar_CV), 1),
    .groups = "drop"
  )

mentes_utf8_csv(tablazat_3, file.path(eredmeny_dir, "TABLAZAT_3_Meltanyossag_es_Bevetel.csv"))

# ==============================================================================
# TABLAZAT 4: ÜRESJÁRATI HATÉKONYSÁG (6.3. fejezethez)
# ==============================================================================
tablazat_4 <- df_futar %>%
  group_by(Halozat, Strategia, Run_ID) %>%
  summarise(
    Atlag_ures_futar    = mean(ures_tav),
    Atlag_hasznos_futar = mean(hasznos_tav),
    Ossz_ures           = sum(ures_tav),
    Ossz_hasznos        = sum(hasznos_tav),
    Ures_arany_pct      = (sum(ures_tav) / (sum(ures_tav) + sum(hasznos_tav))) * 100,
    .groups = "drop"
  ) %>%
  group_by(Halozat, Strategia) %>%
  summarise(
    Atlag_ures_tav_futar    = round(mean(Atlag_ures_futar), 1),
    Atlag_hasznos_tav_futar = round(mean(Atlag_hasznos_futar), 1),
    Flotta_ossz_ures_tav    = round(mean(Ossz_ures), 0),
    Uresjarati_arany_pct    = round(mean(Ures_arany_pct), 1),
    .groups = "drop"
  )

mentes_utf8_csv(tablazat_4, file.path(eredmeny_dir, "TABLAZAT_4_Uresjarat_hatekonysag.csv"))

# ==============================================================================
# TABLAZAT 5: JÁRMŰTÍPUSOK SZERINTI BONTÁS (6.3. fejezethez)
# ==============================================================================
tablazat_5 <- df_futar %>%
  group_by(Halozat, Strategia, Run_ID) %>%
  mutate(Run_ossz_fuvar = sum(kiszallitasok_szama)) %>%
  group_by(Halozat, Strategia, Run_ID, tipus) %>%
  summarise(
    Atlag_fuvar   = mean(kiszallitasok_szama),
    Atlag_bevetel = mean(bevetel),
    Atlag_ures    = mean(ures_tav),
    Reszesedes    = (sum(kiszallitasok_szama) / first(Run_ossz_fuvar)) * 100,
    .groups = "drop"
  ) %>%
  group_by(Halozat, Strategia, tipus) %>%
  summarise(
    Atlag_fuvar_db       = round(mean(Atlag_fuvar), 2),
    Fuvar_reszesedes_pct = round(mean(Reszesedes), 1),
    Atlag_bevetel_Ft     = round(mean(Atlag_bevetel), 0),
    Atlag_ures_tav       = round(mean(Atlag_ures), 1),
    .groups = "drop"
  )

mentes_utf8_csv(tablazat_5, file.path(eredmeny_dir, "TABLAZAT_5_Jarmutipusok_szerint.csv"))

# ==============================================================================
# TABLAZAT 6A: PARAMÉTERVIZSGÁLAT MÁTRIX (6.4. fejezethez)
# ==============================================================================
halozat_nevek <- c("Szeged", "Manhattan", "Erdos_Renyi")
futar_szintek <- sort(unique(df_param$Futar_db))
tablazat_6a   <- data.frame(Futar_db = futar_szintek)

for (h in halozat_nevek) {
  sub_df <- df_param[df_param$Halozat == h, ]
  tablazat_6a[[paste0(h, "_SLA_pct")]] <- sub_df$Szazalek[match(futar_szintek, sub_df$Futar_db)]
}

mentes_utf8_csv(tablazat_6a, file.path(eredmeny_dir, "TABLAZAT_6A_Parametervizsgalat_matrix.csv"))

# ==============================================================================
# TABLAZAT 6B: NAPI FUTÁRIGÉNY MÁTRIX (6.5. fejezethez)
# ==============================================================================
idoszakok   <- unique(df_napi$Idoszak)
tablazat_6b <- data.frame(Idoszak = idoszakok, stringsAsFactors = FALSE)

for (h in halozat_nevek) {
  sub_df <- df_napi[df_napi$Halozat == h, ]
  idx <- match(idoszakok, sub_df$Idoszak)
  tablazat_6b[[paste0(h, "_Rendeles")]] <- sub_df$Rendeles_db[idx]
  tablazat_6b[[paste0(h, "_Futar")]]    <- sub_df$Futar_db[idx]
}

mentes_utf8_csv(tablazat_6b, file.path(eredmeny_dir, "TABLAZAT_6B_Napi_futarigeny_matrix.csv"))

# ==============================================================================
# KONZOLOS ELLENŐRZÉS
# ==============================================================================
cat("\n=== TABLAZAT 2 (SLA) ===\n");          print(as.data.frame(tablazat_2))
cat("\n=== TABLAZAT 3 (MELTANYOSSAG) ===\n"); print(as.data.frame(tablazat_3))
cat("\n=== TABLAZAT 4 (URESJARAT) ===\n");    print(as.data.frame(tablazat_4))
cat("\n=== TABLAZAT 5 (JARMUTIPUSOK) ===\n"); print(as.data.frame(tablazat_5))
cat("\n=== TABLAZAT 6A (PARAMETER) ===\n");   print(tablazat_6a)
cat("\n=== TABLAZAT 6B (NAPI) ===\n");        print(tablazat_6b)
