# ==============================================================================
# 1. KÜTÜPHANELERİN YÜKLENMESİ
# ==============================================================================
library(dplyr)
library(tidyr)
library(ggplot2)
library(corrplot)
library(caret)
library(e1071)
library(ROCR)
library(pROC)

# ==============================================================================
# 2. VERİ SETİNİ YÜKLEME VE ÖN İŞLEME
# ==============================================================================

df <- read.csv("C:/Users/esragokce/Documents/cardio_train.csv", sep = ";")

cat("--- VERİ SETİNİN İLK GÖZLEMLERİ ---\n")
print(head(df))

# Veri Ön İşleme:

df_temiz <- df %>% 
  select(-id) %>%
  mutate(age_years = round(age / 365.25)) %>%
  select(-age) %>%
  mutate(
    gender = factor(gender, levels = c(1, 2), labels = c("Kadin", "Erkek")),
    cholesterol = factor(cholesterol, levels = c(1, 2, 3), labels = c("Normal", "Sinirda", "Yuksek")),
    gluc = factor(gluc, levels = c(1, 2, 3), labels = c("Normal", "Sinirda", "Yuksek")),
    smoke = factor(smoke, levels = c(0, 1), labels = c("Hayir", "Evet")),
    alco = factor(alco, levels = c(0, 1), labels = c("Hayir", "Evet")),
    active = factor(active, levels = c(0, 1), labels = c("Hayir", "Evet")),
    cardio = factor(cardio, levels = c(0, 1), labels = c("Saglikli", "Hasta"))
  )

cat("ÖZET İSTATİSTİK")
print(summary(df_temiz))

# ==============================================================================
# 3. AYKIRI DEĞER VE BİLGİSEL TUTARSIZLIK TEMİZLİĞİ
# ==============================================================================
ap_hi_aykiri <- sum(df$ap_hi < 70 | df$ap_hi > 250)
ap_lo_aykiri <- sum(df$ap_lo < 40 | df$ap_lo > 150)

boy_aykiri <- sum(df$height < 140 | df$height > 210)
kilo_aykiri <- sum(df$weight < 40 | df$weight > 200)


ters_tansiyon <- sum(df$ap_lo >= df$ap_hi)


cat("--- AYKIRI DEGER RAPORU ---\n")
cat("Buyuk Tansiyon (ap_hi) İmkansiz Deger Sayisi :", ap_hi_aykiri, "\n")
cat("Kucuk Tansiyon (ap_lo) İmkansiz Deger Sayisi :", ap_lo_aykiri, "\n")
cat("Boy (height) İmkansiz Deger Sayisi            :", boy_aykiri, "\n")
cat("Kilo (weight) İmkansiz Deger Sayisi           :", kilo_aykiri, "\n")
cat("Mantiksiz Tansiyon (Kucuk >= Buyuk) Sayisi   :", ters_tansiyon, "\n")



df_temiz <- df_temiz %>%
  filter(
    ap_hi >= 70 & ap_hi <= 250,    
    ap_lo >= 40 & ap_lo <= 150,    
    ap_hi > ap_lo,                 
    weight >= 40 & weight <= 200,  
    height >= 140 & height <= 210  
  )

cat("\nTutarli ve Temiz Veri Setindeki Toplam Gozlem Sayisi:", nrow(df_temiz), "\n")
cat("\n--- VERİ SETİ OZET İSTATİSTİKLERİ ---\n")
print(summary(df_temiz))

# ==============================================================================
# 4. VERİ GÖRSELLEŞTİRME (BETİMSEL GRAFİKLER)
# ==============================================================================

ggplot(df_temiz, aes(x = cardio, fill = cardio)) + 
  geom_bar(width = 0.4, color = "black", alpha = 0.8) + 
  scale_fill_manual(values = c("Saglikli" = "#3498db", "Hasta" = "#e74c3c")) + 
  labs(title = "Kardiyovaskuler Hastalik (Hedef Degisken) Sinif Dagilimi", 
       x = "Saglik Durumu", y = "Frekans (Kisi Sayisi)") + 
  theme_minimal(base_size = 12) + 
  theme(legend.position = "none")


df_temiz %>%
  select(age_years, height, weight, ap_hi, ap_lo) %>% 
  pivot_longer(cols = everything(), names_to = "degisken", values_to = "deger") %>%
  ggplot(aes(x = deger, fill = degisken)) +
  geom_histogram(bins = 30, color = "black", alpha = 0.7) +
  facet_wrap(~ degisken, scales = "free") + 
  theme_minimal(base_size = 11) +
  theme(legend.position = "none") +
  labs(title = "Sayisal Degiskenlerin Frekans Dagilimlari", x = "Deger Araliklari", y = "Frekans")


df_temiz %>%
  select(cardio, height, weight, ap_hi, ap_lo) %>% 
  pivot_longer(cols = -cardio, names_to = "degisken", values_to = "deger") %>%
  ggplot(aes(x = cardio, y = deger, fill = cardio)) +
  geom_boxplot(alpha = 0.7, outlier.colour = "red", outlier.size = 2) + 
  facet_wrap(~ degisken, scales = "free_y") + 
  scale_fill_manual(values = c("Saglikli" = "#3498db", "Hasta" = "#e74c3c")) + 
  theme_minimal(base_size = 12) +
  labs(title = "Sayisal Degiskenlerin Hastalik Durumuna Gore Kutu Grafikleri (Box-Plot)",
       x = "Hastalik Durumu",
       y = "Olcum Degerleri",
       fill = "Sınıf")


df_temiz %>%
  select(cardio, age_years, height, weight, ap_hi, ap_lo) %>%
  pivot_longer(cols = -cardio, names_to = "degisken", values_to = "deger") %>%
  ggplot(aes(x = deger, fill = cardio)) +
  geom_histogram(position = "identity", alpha = 0.6, color = "black", linewidth = 0.2, bins = 30) +
  facet_wrap(~ degisken, scales = "free") +
  scale_fill_manual(values = c("Saglikli" = "#3498db", "Hasta" = "#e74c3c")) +
  theme_minimal(base_size = 11) +
  labs(title = "Sayısal Risk Faktorlerinin Hastalık Durumuna Gore Dağılımları",
       x = "Degerler", 
       y = "Frekans", 
       fill = "Sinif") + 
  theme(legend.position = "top")


df_temiz %>%
  select(cardio, cholesterol, gluc, smoke, alco, active, gender) %>%
  pivot_longer(cols = -cardio, names_to = "degisken", values_to = "kategori") %>%
  mutate(kategori = as.character(kategori)) %>%
  ggplot(aes(x = kategori, fill = cardio)) +
  geom_bar(position = "dodge", alpha = 0.8, color = "black", linewidth = 0.2) +
  facet_wrap(~ degisken, scales = "free") +
  scale_fill_manual(values = c("Saglikli" = "#3498db", "Hasta" = "#e74c3c")) +
  theme_minimal(base_size = 11) +
  labs(title = "Kategorik Risk Faktorlerinin Hastalik Durumuna Gore Dagilimlari",
       x = "Kategoriler", y = "Kisi Sayisi", fill = "Sinif") + 
  theme(legend.position = "top")


cat("\n--- SAYISAL DEĞİŞKENLER ARASI KORELASYON MATRİSİ ---\n")
sayisal_korelasyon <- cor(df_temiz %>% select(age_years, height, weight, ap_hi, ap_lo))
corrplot(sayisal_korelasyon, method = "color", type = "upper", 
         addCoef.col = "black", tl.col = "black", tl.srt = 45,
         col = colorRampPalette(c("#e74c3c", "#ffffff", "#3498db"))(100),
         title = "\nSayisal Ozniteliklerin Korelasyon Matrisi", mar = c(0,0,2,0))

# ==============================================================================
# 5. VERİ SETİNİN EĞİTİM VE TEST OLARAK BÖLÜNMESİ
# ==============================================================================
set.seed(123) 
train_index <- createDataPartition(df_temiz$cardio, p = 0.80, list = FALSE)

train_data  <- df_temiz[train_index, ] 
test_data   <- df_temiz[-train_index, ] 


X_train <- train_data %>% select(-cardio)
Y_train <- train_data$cardio
X_test  <- test_data %>% select(-cardio)
Y_test  <- test_data$cardio


train_df_model <- cbind(X_train, cardio = Y_train)

cat("\nEgitim Seti Boyutu :", dim(X_train)[1], "gozlem")
cat("\nTest Seti Boyutu :", dim(X_test)[1], "gozlem\n")

# ==============================================================================
# 6. NAIVE BAYES MODELİ: EĞİTİM VE TEST TAHMİNLERİ
# ==============================================================================

nb_model <- naiveBayes(cardio ~ ., data = train_df_model, laplace = 1)


nb_sinif_tahminleri    <- predict(nb_model, newdata = X_test, type = "class")
nb_olasilik_tahminleri <- predict(nb_model, newdata = X_test, type = "raw")

# ==============================================================================
# 7. MODEL VALİDASYONU: 10-FOLD CROSS VALIDATION
# ==============================================================================
cat("\n--- 10-FOLD CROSS VALIDATION SÜRECİ ---\n")
set.seed(123)
katlar <- createFolds(train_df_model$cardio, k = 10, list = TRUE, returnTrain = TRUE)
cv_dogruluk_skorlari <- c()

for(i in 1:10) {
  cv_egitim     <- train_df_model[katlar[[i]], ]
  cv_validasyon <- train_df_model[-katlar[[i]], ]
  
  gecici_nb_model  <- naiveBayes(cardio ~ ., data = cv_egitim, laplace = 1)
  gecici_tahminler <- predict(gecici_nb_model, newdata = cv_validasyon)
  cm_gecici        <- confusionMatrix(gecici_tahminler, cv_validasyon$cardio)
  cv_dogruluk_skorlari[i] <- cm_gecici$overall["Accuracy"]
}

cat("10 Katın Ayrı Ayrı Dogruluk Oranlari:\n")
print(round(cv_dogruluk_skorlari, 4))
cat("10-Fold Capraz Dogrulama Ortalama Basarisi (Validasyon Dogrulugu):", 
    round(mean(cv_dogruluk_skorlari), 4), "\n")

# ==============================================================================
# 8. PERFORMANS ÖLÇÜLERİ VE İSTATİSTİKSEL TESTLER
# ==============================================================================
nb_perf_sonuclari <- confusionMatrix(data = nb_sinif_tahminleri, 
                                     reference = Y_test, 
                                     positive = "Hasta")

cat("\n--- TEST SETİ KARIŞIKLIK MATRİSİ VE PERFORMANS OLCULERİ ---\n")
print(nb_perf_sonuclari)

# MCNEMAR TESTİ (Tahmin hatalarının simetrisi testi)
cat("\n--- MCNEMAR TESTİ SONUCLARI ---\n")
mcnemar_sonuc <- mcnemar.test(nb_perf_sonuclari$table)
print(mcnemar_sonuc)

# ==============================================================================
# 9. ROC EĞRİSİ VE AUC DEĞERİNİN ELDE EDİLMESİ
# ==============================================================================

nb_hasta_olasilik <- nb_olasilik_tahminleri[, "Hasta"]


nb_roc <- roc(Y_test, nb_hasta_olasilik, levels = c("Saglikli", "Hasta"))
nb_auc <- auc(nb_roc)

cat("\nNacie Bayes Modelinin Alan Altindaki Bolge (AUC) Degeri :", round(nb_auc, 4), "\n")


plot(nb_roc, 
     col = "#2980b9", 
     lwd = 4, 
     main = paste("Navie Bayes Algoritması ROC Egrisi\nAUC =", round(nb_auc, 4)),
     xlab = "Ozgulluk (Specificity) - Saglikli Sinif Basarisi",
     ylab = "Duyarlilik (Sensitivity) - Hasta Sinif Basarisi",
     grid = TRUE,
     print.thres = FALSE)

abline(a = 1, b = -1, lty = 2, col = "#e74c3c", lwd = 2)


# ==============================================================================
# 10. DESTEK VEKTÖR MAKİNELERİ (SVM) - HIZLANDIRILMIŞ SÜRÜM
# ==============================================================================
cat("--- DESTEK VEKTOR MAKİNELERİ (SVM) ANALİZİ (HIZLANDIRILMIS) ---\n")

set.seed(123)


hizli_indeks <- createDataPartition(train_df_model$cardio, p = 5000 / nrow(train_df_model), list = FALSE)
svm_train_sub <- train_df_model[hizli_indeks, ]

cat("Orijinal Egitim Seti Boyutu :", nrow(train_df_model), "gozlem\n")
cat("SVM İçin Secilen Optimize Boyut :", nrow(svm_train_sub), "gozlem (Tabakali Orneklem)\n\n")


svm_baslangic_suresi <- proc.time()


svm_model <- svm(cardio ~ ., 
                 data = svm_train_sub, 
                 kernel = "radial", 
                 epsilon = 0.1,
                 probability = TRUE)

svm_bitis_suresi <- proc.time() - svm_baslangic_suresi
cat("Hizlandirilmis SVM Model Egitim Suresi :", svm_bitis_suresi["elapsed"], "saniye.\n")


svm_sinif_tahminleri <- predict(svm_model, newdata = X_test)
# ROC eğrisi için olasılık değerlerinin çekilmesi
svm_olasilik_tahminleri <- predict(svm_model, newdata = X_test, probability = TRUE)
svm_hasta_olasilik      <- attr(svm_olasilik_tahminleri, "probabilities")[, "Hasta"]

# ==============================================================================
# 11. SVM MODEL VALİDASYONU: 10-FOLD CROSS VALIDATION (HIZLI VERİ KÜMESİNDE)
# ==============================================================================
cat("\n--- SVM ICIN 10-FOLD CROSS VALIDATION SÜRECİ ---\n")
set.seed(123)


svm_hizli_katlar <- createFolds(svm_train_sub$cardio, k = 10, list = TRUE, returnTrain = TRUE)
svm_cv_dogruluk_skorlari <- c()

for(i in 1:10) {
  cv_egitim     <- svm_train_sub[svm_hizli_katlar[[i]], ]
  cv_validasyon <- svm_train_sub[-svm_hizli_katlar[[i]], ]
  
  gecici_svm_model  <- svm(cardio ~ ., data = cv_egitim, kernel = "radial", epsilon = 0.1)
  gecici_tahminler  <- predict(gecici_svm_model, newdata = cv_validasyon)
  cm_gecici_svm     <- confusionMatrix(gecici_tahminler, cv_validasyon$cardio)
  svm_cv_dogruluk_skorlari[i] <- cm_gecici_svm$overall["Accuracy"]
}

cat("SVM - 10 Katin Ayri Ayri Dogruluk Oranlari:\n")
print(round(svm_cv_dogruluk_skorlari, 4))
cat("SVM 10-Fold Capraz Dogrulama Ortalama Basarisi:", round(mean(svm_cv_dogruluk_skorlari), 4), "\n")

# ==============================================================================
# 12. SVM PERFORMANS ÖLÇÜLERİ VE İSTATİSTİKSEL TESTLER
# ==============================================================================
svm_perf_sonuclari <- confusionMatrix(data = svm_sinif_tahminleri, 
                                      reference = Y_test, 
                                      positive = "Hasta")

cat("\n--- SVM TEST SETİ KARIŞIKLIK MATRİSİ VE PERFORMANS OLCULERİ ---\n")
print(svm_perf_sonuclari)

# MCNEMAR TESTİ
cat("\n--- SVM İCİN MCNEMAR TESTİ SONUCLARI ---\n")
svm_mcnemar_sonuc <- mcnemar.test(svm_perf_sonuclari$table)
print(svm_mcnemar_sonuc)

# ==============================================================================
# 13. SVM İÇİN ROC EĞRİSİ VE AUC DEĞERİNİN ELDE EDİLMESİ
# ==============================================================================
svm_roc <- roc(Y_test, svm_hasta_olasilik, levels = c("Saglikli", "Hasta"))
svm_auc <- auc(svm_roc)

cat("\nSupport Vector Machines (SVM) Modelinin AUC Degeri:", round(svm_auc, 4), "\n")

# ROC Eğrisi Çizimi
plot(svm_roc, 
     col = "#27ae60", 
     lwd = 4, 
     main = paste("Destek vektor Makineleri (SVM) ROC Egrisi\nAUC =", round(svm_auc, 4)),
     xlab = "Ozgulluk (Specificity) - Saglikli Sinif Basarisi",
     ylab = "Duyarlilik (Sensitivity) - Hasta Sinif Basarisi",
     grid = TRUE)
abline(a = 1, b = -1, lty = 2, col = "#e74c3c", lwd = 2)



# ==============================================================================
# 14. İKİ ALGORİTMANIN AKADEMİK KARŞILAŞTIRMA ÖZETİ
# ==============================================================================
cat("--- IKI MODELİN PERFORMANS KARŞILAŞTIRMA ÖZETİ ---\n")


karsilastirma_tablosu <- data.frame(
  Metrik = c("Test Dogrulugu (Accuracy)", 
             "10-Fold CV Dogrulugu", 
             "Duyarlilik (Sensitivity)", 
             "Ozgulluk (Specificity)", 
             "AUC Degeri"),
  
  Naive_Bayes = round(c(nb_perf_sonuclari$overall["Accuracy"], 
                        mean(cv_dogruluk_skorlari), 
                        nb_perf_sonuclari$byClass["Sensitivity"], 
                        nb_perf_sonuclari$byClass["Specificity"], 
                        nb_auc), 4),
  
  SVM = round(c(svm_perf_sonuclari$overall["Accuracy"], 
                mean(svm_cv_dogruluk_skorlari), 
                svm_perf_sonuclari$byClass["Sensitivity"], 
                svm_perf_sonuclari$byClass["Specificity"], 
                svm_auc), 4)
)


print(karsilastirma_tablosu)




# ==============================================================================
# GRAFİK 1: MODELLERİN ROC EĞRİLERİNİ KARŞILAŞTIRMA GRAFİĞİ
# ==============================================================================
# İlk olarak Naive Bayes ROC eğrisini çiziyoruz (nb_roc nesnesinin var olduğunu varsayarak)
plot(nb_roc, 
     col = "#3498db", 
     lwd = 3, 
     main = "Modellerin ROC Eğrileri ve AUC Karşılaştırması",
     xlab = "Özgüllük (Specificity) - Sağlıklı Sınıf Başarısı",
     ylab = "Duyarlılık (Sensitivity) - Hasta Sınıf Başarısı",
     grid = TRUE)

# Üzerine SVM ROC eğrisini ekliyoruz
plot(svm_roc, 
     col = "#27ae60", 
     lwd = 3, 
     add = TRUE) # add = TRUE üst üste binmesini sağlar

# Şans çizgisini ekleme
abline(a = 1, b = -1, lty = 2, col = "grey", lwd = 2)

# Sağ alta lejant (açıklama kutusu) ekleme
legend("bottomright", 
       legend = c(paste("Naive Bayes (AUC =", round(nb_auc, 4), ")"),
                  paste("SVM (AUC =", round(svm_auc, 4), ")")),
       col = c("#3498db", "#27ae60"), 
       lwd = 3,
       bty = "n") # Çerçeveyi kaldırır




# ==============================================================================
# GRAFİK 2: 10-FOLD CV DOĞRULUK SKORLARI KARŞILAŞTIRMA (BOXPLOT)
# ==============================================================================
# Skorları bir veri çerçevesinde topluyoruz
cv_skorlari_df <- data.frame(
  Skor = c(cv_dogruluk_skorlari, svm_cv_dogruluk_skorlari),
  Model = rep(c("Naive Bayes", "SVM"), each = 10)
)

# ggplot2 kullanarak şık bir kutu grafiği çizdiriyoruz
library(ggplot2)
ggplot(cv_skorlari_df, aes(x = Model, y = Skor, fill = Model)) +
  geom_boxplot(alpha = 0.7, outlier.colour = "red", outlier.shape = 16) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "white") +
  theme_minimal() +
  labs(title = "10-Fold Capraz Doğrulama Skorlarının Dağılımı",
       subtitle = "Beyaz noktalar ortalama basarıyı, cizgiler medyanı göstermektedir.",
       y = "Doğruluk (Accuracy) Oranı",
       x = "Modeller") +
  scale_fill_manual(values = c("Naive Bayes" = "#3498db", "SVM" = "#27ae60")) +
  theme(legend.position = "none")



# ==============================================================================
# GRAFİK 3: TÜM PERFORMANS METRİKLERİNİN GÖRSEL KARŞILAŞTIRILMASI
# ==============================================================================
library(tidyr)

# Tabloyu grafik çizimine uygun "long" formata getiriyoruz
tablo_long <- gather(karsilastirma_tablosu, Model, Deger, Naive_Bayes:SVM)

ggplot(tablo_long, aes(x = Metrik, y = Deger, fill = Model)) +
  geom_bar(stat = "identity", position = "dodge", alpha = 0.85, color = "black") +
  geom_text(aes(label = round(Deger, 3)), position = position_dodge(width = 0.9), vjust = -0.25, size = 3.5) +
  theme_minimal() +
  labs(title = "Naive Bayes vs SVM Performans Metrikleri Karşılaştırması",
       y = "Metrik Değeri / Skor",
       x = "") +
  scale_fill_manual(values = c("Naive_Bayes" = "#3498db", "SVM" = "#27ae60")) +
  ylim(0, 1) + # Skorlar 0 ile 1 arasında olduğu için sabitledik
  theme(axis.text.x = element_text(angle = 15, hjust = 1, vjust = 1, face = "bold"))

