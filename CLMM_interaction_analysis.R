# Gerekli paketler
library(ordinal)
library(emmeans)
library(dplyr)
library(haven)
library(writexl)

# Veriyi iceri aktarma
veri <- read_sav("C:/Users/Acer/Desktop/SA260904013 Ek Analiz/SA260904013_ekanaliz_veri.sav")

# 1. Faktor: Dil modeli (f1) - Referans (Last): "Copilot Smart"
veri$f1 <- factor(
  veri$f1,
  levels = c(1, 2, 3, 4),
  labels = c("GPT-5.6 Luna", "Gemini 3.6 Flash", "Claude Sonnet 5", "Copilot Smart")
)
veri$f1 <- relevel(veri$f1, ref = "Copilot Smart")

# 2. Faktor: Gun (f2) - Referans (Last): "5.gun"
veri$f2 <- factor(
  veri$f2,
  levels = c(1, 2, 3, 4, 5),
  labels = c("1.gun", "2.gun", "3.gun", "4.gun", "5.gun")
)
veri$f2 <- relevel(veri$f2, ref = "5.gun")

# 3. Faktor: Oturum (f3) - Referans (Last): "Aksam"
veri$f3 <- factor(
  veri$f3,
  levels = c(1, 2, 3),
  labels = c("Sabah", "Ogle", "Aksam")
)
veri$f3 <- relevel(veri$f3, ref = "Aksam")

# Rastgele etki kimligi (id)
veri$id <- factor(veri$id)

# OR ve p Degerlerini Hesaplayan Fonksiyon (Esikler Dahil)
clmm_OR_tum <- function(model) {
  s <- coef(summary(model))
  
  sonuc <- data.frame(
    Effect = rownames(s),
    Estimate = s[, "Estimate"],
    SE = s[, "Std. Error"],
    z = s[, "z value"],
    p = 2 * (1 - pnorm(abs(s[, "z value"])))
  )
  
  fixed_names <- names(model$beta)
  sonuc$OR <- NA
  sonuc$CI_low <- NA
  sonuc$CI_high <- NA
  
  beta_rows <- rownames(s) %in% fixed_names
  sonuc$OR[beta_rows] <- exp(sonuc$Estimate[beta_rows])
  sonuc$CI_low[beta_rows] <- exp(sonuc$Estimate[beta_rows] - 1.96 * sonuc$SE[beta_rows])
  sonuc$CI_high[beta_rows] <- exp(sonuc$Estimate[beta_rows] + 1.96 * sonuc$SE[beta_rows])
  
  sonuc <- sonuc %>%
    select(Effect, Estimate, SE, OR, CI_low, CI_high, z, p)
  
  rownames(sonuc) <- NULL
  return(sonuc)
}

# Bagimli degiskenler ve her birine ozel model yapisi
model_listesi <- list(
  "p1" = list(etiket = "Factual_correctness",      formul = p1 ~ (f1 + f2 + f3)^2 + (1 | id)),
  "p2" = list(etiket = "Comprehensiveness",        formul = p2 ~ f1 * f2 * f3 + (1 | id)),
  "p3" = list(etiket = "Quality_of_justification", formul = p3 ~ f1 * f2 * f3 + (1 | id)),
  "p4" = list(etiket = "Logical_organization",     formul = p4 ~ (f1 + f2 + f3)^2 + (1 | id))
)

tum_excel_sayfalari <- list()

for (degisken in names(model_listesi)) {
  
  etiket <- model_listesi[[degisken]]$etiket
  formul <- model_listesi[[degisken]]$formul
  
  cat("\n====================================================\n")
  cat("Analiz Ediliyor:", degisken, "(", etiket, ")\n")
  cat("Model:", deparse(formul), "\n")
  cat("====================================================\n")
  
  veri[[degisken]] <- ordered(veri[[degisken]])
  
  model <- clmm(
    formul,
    data = veri,
    link = "logit",
    threshold = "flexible",
    Hess = TRUE,
    nAGQ = 10
  )
  
  print(summary(model))
  
  joint_tablosu <- as.data.frame(joint_tests(model, mode = "latent"))
  tum_katsayilar <- clmm_OR_tum(model)
  
  print(joint_tablosu)
  print(tum_katsayilar)
  
  tum_excel_sayfalari[[paste0(degisken, "_Joint_Tests")]] <- joint_tablosu
  tum_excel_sayfalari[[paste0(degisken, "_Coefficients_OR")]] <- tum_katsayilar
}

dosya_adi <- paste0("CLMM_p1_p4_Nihai_Sonuclar_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".xlsx")

write_xlsx(tum_excel_sayfalari, path = dosya_adi)

cat(paste0("\nTum analizler tamamlandi! Sonuclar '", dosya_adi, "' dosyasina kaydedildi.\n"))