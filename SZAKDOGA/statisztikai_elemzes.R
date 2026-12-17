library(dplyr)
library(igraph)

eredmeny_dir <- "eredmenyek_100x"

mentes_utf8_csv <- function(df, fajl_utvonal) {
  con <- file(fajl_utvonal, open = "w", encoding = "UTF-8")
  writeLines("\ufeff", con, sep = "")
  write.csv(df, con, row.names = FALSE)
  close(con)
}

cat("\n==============================================================================\n")
cat("1. TÁBLÁZAT (a 3.2. alfejezethez): HÁLÓZATI TOPOLÓGIÁK ALAPADATAI\n")
cat("==============================================================================\n")

# Ha a 'halozatok' lista még a memóriában van a fő futtatásból, kiszámoljuk a gráf-metrikákat
if (exists("halozatok")) {
  halozat_stat <- do.call(rbind, lapply(names(halozatok), function(h_nev) {
    g <- halozatok[[h_nev]]
    d_mat <- distances(g, weights = E(g)$weight)
    veges_tavok <- d_mat[is.finite(d_mat) & d_mat > 0]
    
    data.frame(
      Halozat = h_nev,
      Csucsok_szama = vcount(g),
      Elek_szama = ecount(g),
      Atlagos_fokszam = round(mean(degree(g)), 2),
      Atlagos_uthossz_sulyozott = round(mean(veges_tavok), 2),
      Gradiens_atmero_max_tav = round(max(veges_tavok), 2)
    )
  }))
  print(halozat_stat, row.names = FALSE)
  mentes_utf8_csv(halozat_stat, file.path(eredmeny_dir, "TABLAZAT_1_Halozat_topologia.csv"))
} else {
  cat("[INFO] A 'halozatok' objektum nincs a memóriában. Futtasd a fő szkript után a gráf-metrikákért!\n")
}

# --- ADATOK BEOLVASÁSA A 4. FEJEZET ELEMZÉSEIHEZ ---
futar_file <- file.path(eredmeny_dir, "TELJES_futar_adatok_osszes_halozat.csv")
sla_file   <- file.path(eredmeny_dir, "TELJES_sla_adatok_osszes_halozat.csv")
param_file <- file.path(eredmeny_dir, "TELJES_parametervizsgalat_halozatonkent.csv")
napi_file  <- file.path(eredmeny_dir, "TELJES_napi_optimalizacio_halozatonkent.csv")

df_futar <- read.csv(futar_file, fileEncoding = "UTF-8-BOM")
df_sla   <- read.csv(sla_file, fileEncoding = "UTF-8-BOM")
df_param <- read.csv(param_file, fileEncoding = "UTF-8-BOM")
df_napi  <- read.csv(napi_file, fileEncoding = "UTF-8-BOM")

cat("\n==============================================================================\n")
cat("2. TÁBLÁZAT (a 4.1. alfejezethez): SLA TELJESÍTMÉNY STATISZTIKÁK (100 FUTÁS)\n")
cat("==============================================================================\n")

tablazat_sla <- df_sla %>%
  mutate(SLA_Szazalek = (SLA_Sikeres / (SLA_Sikeres + SLA_Bukott)) * 100) %>%
  group_by(Halozat, Strategia) %>%
  summarise(
    Atlag_SLA_Szazalek = round(mean(SLA_Szazalek), 2),
    Szoras_SD = round(sd(SLA_Szazalek), 2),
    Median_SLA = round(median(SLA_Szazalek), 2),
    Min_SLA = round(min(SLA_Szazalek), 2),
    Max_SLA = round(max(SLA_Szazalek), 2),
    .groups = "drop"
  )

print(as.data.frame(tablazat_sla), row.names = FALSE)
mentes_utf8_csv(tablazat_sla, file.path(eredmeny_dir, "TABLAZAT_2_SLA_statisztika.csv"))

cat("\n==============================================================================\n")
cat("3. TÁBLÁZAT (a 4.2. alfejezethez): BEVÉTELI MÉLTÁNYOSSÁG ÉS MUNKATEHER\n")
cat("   (A CV% = Relatív szórás. Minél kisebb, annál igazságosabb az elosztás!)\n")
cat("==============================================================================\n")

# Először minden egyes futáson (Run_ID) belül megnézzük a 30 futár közötti egyenlőtlenséget, majd ennek vesszük a 100 futásra vett átlagát
tablazat_meltanyossag <- df_futar %>%
  group_by(Halozat, Strategia, Run_ID) %>%
  summarise(
    Run_Bevetel_Atlag = mean(bevetel),
    Run_Bevetel_SD = sd(bevetel),
    Run_Bevetel_CV_Szazalek = ifelse(mean(bevetel) > 0, (sd(bevetel) / mean(bevetel)) * 100, 0),
    Run_Max_Min_Kulonbseg = max(bevetel) - min(bevetel),
    Run_Fuvar_SD = sd(kiszallitasok_szama),
    .groups = "drop"
  ) %>%
  group_by(Halozat, Strategia) %>%
  summarise(
    Atlag_Bevetel_Ft = round(mean(Run_Bevetel_Atlag), 0),
    Futarok_Kozti_Szoras_Ft = round(mean(Run_Bevetel_SD), 0),
    Relativ_Szoras_CV_Szazalek = round(mean(Run_Bevetel_CV_Szazalek), 2),
    Max_Min_Ollo_Ft = round(mean(Run_Max_Min_Kulonbseg), 0),
    Fuvarok_Szama_Szoras = round(mean(Run_Fuvar_SD), 2),
    .groups = "drop"
  )

print(as.data.frame(tablazat_meltanyossag), row.names = FALSE)
mentes_utf8_csv(tablazat_meltanyossag, file.path(eredmeny_dir, "TABLAZAT_3_Meltanyossag_es_Bevetel.csv"))

cat("\n==============================================================================\n")
cat("4. TÁBLÁZAT (a 4.3. alfejezethez): LOGISZTIKAI HATÉKONYSÁG ÉS ÜRESJÁRATOK\n")
cat("==============================================================================\n")

tablazat_uresjarat <- df_futar %>%
  group_by(Halozat, Strategia, Run_ID) %>%
  summarise(
    Ossz_Ures_Tav = sum(ures_tav),
    Ossz_Hasznos_Tav = sum(hasznos_tav),
    Uresjarati_Arany = (sum(ures_tav) / (sum(ures_tav) + sum(hasznos_tav))) * 100,
    .groups = "drop"
  ) %>%
  group_by(Halozat, Strategia) %>%
  summarise(
    Flotta_Ures_Tav_Atlag = round(mean(Ossz_Ures_Tav), 1),
    Flotta_Hasznos_Tav_Atlag = round(mean(Ossz_Hasznos_Tav), 1),
    Uresjarati_Arany_Szazalek = round(mean(Uresjarati_Arany), 2),
    .groups = "drop"
  )

print(as.data.frame(tablazat_uresjarat), row.names = FALSE)
mentes_utf8_csv(tablazat_uresjarat, file.path(eredmeny_dir, "TABLAZAT_4_Uresjarat_hatekonysag.csv"))

cat("\n==============================================================================\n")
cat("5. TÁBLÁZAT (a 4.2-4.3. alfejezethez): JÁRMŰTÍPUSOK TELJESÍTMÉNYE (ZÖLD HATÁS)\n")
cat("==============================================================================\n")

tablazat_jarmu <- df_futar %>%
  group_by(Halozat, Strategia, tipus) %>%
  summarise(
    Atlag_Fuvar_db = round(mean(kiszallitasok_szama), 2),
    Atlag_Bevetel_Ft = round(mean(bevetel), 0),
    Atlag_Ures_Tav = round(mean(ures_tav), 1),
    .groups = "drop"
  )

print(as.data.frame(tablazat_jarmu), row.names = FALSE)
mentes_utf8_csv(tablazat_jarmu, file.path(eredmeny_dir, "TABLAZAT_5_Jarmutipusok_szerint.csv"))

cat("\n==============================================================================\n")
cat("6. TÁBLÁZAT (a 4.4. és 4.5. alfejezethez): KAPACITÁSTERVEZÉS ÖSSZESÍTŐ\n")
cat("==============================================================================\n")

cat("\n--- A) Paramétervizsgálat (SLA % a futárszám függvényében) ---\n")
param_wide <- reshape(df_param[, c("Futar_db", "Halozat", "Szazalek")], 
                      idvar = "Futar_db", timevar = "Halozat", direction = "wide")
print(param_wide, row.names = FALSE)
mentes_utf8_csv(param_wide, file.path(eredmeny_dir, "TABLAZAT_6A_Parametervizsgalat_matrix.csv"))

cat("\n--- B) Napi műszak-optimalizáció (Szükséges futárszám a 90% SLA-hoz) ---\n")
napi_wide <- reshape(df_napi[, c("Idoszak", "Rendeles_db", "Halozat", "Futar_db")], 
                     idvar = c("Idoszak", "Rendeles_db"), timevar = "Halozat", direction = "wide")
print(napi_wide, row.names = FALSE)
mentes_utf8_csv(napi_wide, file.path(eredmeny_dir, "TABLAZAT_6B_Napi_futarigeny_matrix.csv"))

cat(sprintf("\n[SIKER] Minden kész táblázat elmentve az '%s' mappába 'TABLAZAT_...' néven!\n", eredmeny_dir))
