# Kalp Hastalığı Riski Tahmini: Naive Bayes ve SVM Karşılaştırması

Bu proje, klinik veriler kullanılarak kardiyovasküler hastalık riskini tahmin etmek amacıyla R dilinde geliştirilmiştir. İstatistiksel tabanlı **Naive Bayes** modeli ile **Destek Vektör Makineleri (SVM)** algoritmalarının sınıflandırma performansları detaylı bir şekilde analiz edilmiş ve karşılaştırılmıştır.

## 🛠️ Kullanılan Teknolojiler ve Paketler
* **Programlama Dili:** R
* **Veri Ön İşleme:** `dplyr`, `tidyr`
* **Makine Öğrenmesi:** `caret`, `e1071`
* **Değerlendirme (ROC/AUC):** `ROCR`, `pROC`
* **Görselleştirme:** `ggplot2`, `corrplot`

## ⚙️ Proje Adımları
1. **Veri Temizliği:** Veri setindeki aykırı değerler (boy, kilo) ve imkansız tıbbi veriler (küçük tansiyonun büyük tansiyondan yüksek olması vb.) filtrelenerek veri güvenilirliği sağlandı. Yaş değişkeni gün cinsinden yıl cinsine çevrildi.
2. **Keşifçi Veri Analizi (EDA):** Sayısal ve kategorik risk faktörlerinin hastalık durumuyla ilişkisi box-plot, bar grafikleri, histogramlar ve korelasyon matrisi ile incelendi.
3. **Modelleme:** * Veri seti %80 Eğitim ve %20 Test olarak ikiye ayrıldı.
4. **Validasyon ve İstatistiksel Değerlendirme:** Modeller **10-Fold Cross Validation** (Çapraz Doğrulama) ile test edildi. Performanslar Doğruluk (Accuracy), Duyarlılık (Sensitivity), Özgüllük (Specificity) ve AUC metrikleriyle kıyaslandı. Ayrıca tahminlerin anlamlılığı için McNemar Testi uygulandı.

## 📈 Proje Çıktıları
Proje çalıştırıldığında modellerin performansını özetleyen üç ana görsel çıktı elde edilir:
1. İki modelin karşılaştırmalı **ROC Eğrileri ve AUC değerleri**.
2. 10-Fold CV doğruluk skorlarının dağılımını gösteren **Box-Plot (Kutu Grafiği)**.
3. Modellerin tüm performans metriklerinin (Accuracy, Sensitivity, Specificity, AUC) yan yana incelenebildiği **Bar Grafiği**.

## 🏆 Sonuç ve Değerlendirme

Yapılan karşılaştırmalı analizler ve çapraz doğrulama (10-Fold CV) testleri sonucunda, **Destek Vektör Makineleri (SVM)** modeli nihai tahmin algoritması olarak seçilmiştir. 

Naive Bayes belirli metriklerde tatmin edici sonuçlar verse de; SVM algoritması yüksek AUC (Eğri Altında Kalan Alan) değeri, genel doğruluk (Accuracy) oranındaki üstünlüğü ve test verisi üzerindeki istikrarlı performansı sebebiyle kardiyovasküler risk teşhisinde daha güvenilir bir karar destek aracı olarak öne çıkmıştır.
