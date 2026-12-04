
# 1. Gerekli kutuphaneleri yukle
library(tidyverse)
library(rstatix)
library(ggpubr)
library(dplyr)

# 2. Veri setini oku (Sutunlar noktali virgul ile ayrildigi icin read.csv2 veya sep=";" kullanilir)
df <- read.csv("student_performance/student-por.csv", sep = ";", stringsAsFactors = FALSE)
# 3. Verinin dogru okundugunu kontrol et (33 sutun ayri ayri gorunmeli)

#ilk bakış veride ilk satırlara bakalım
head(df)

summary(df)
str(df)

#böylece sütunların frekanslarına bakıyoruz
apply(df,2,table)


library(dplyr)

df <- df %>% 
  select(school, sex, studytime, Dalc, Walc, G1, G2, G3)

freq_table(df$G3)

# 2. Hipotez 1, 2 ve 3'te kullanacagimiz kategorik degiskenleri faktore cevirelim
df$school <- factor(df$school, 
                    levels = c("GP", "MS"), 
                    labels = c("Gabriel Pereira", "Mousinho da Silveira"))

df$sex <- factor(df$sex, 
                 levels = c("F", "M"), 
                 labels = c("female", "male"))

df$studytime <- factor(df$studytime, 
                       levels = 1:4, 
                       labels = c("<2 hours", "2-5 hours", "5-10 hours", ">10 hours"))

df$Walc <- factor(df$Walc, 
                  levels = 1:5, 
                  labels = c("very low", "low", "medium", "high", "very high"))


summary(df
        
        
        
        )
#İki farklı okulun (school: Gabriel Pereira vs. Mousinho da Silveira) final notları (G3) arasında anlamlı bir fark var mı?"

# g3 sayısal
#school kategorik ve 2 bağımsız grup
#anova olmaz ya parametriktir ya da nondır p değerine bakmamız gerek






#################
#HİPOTEZ 1
#h0: İki okulun final notu (G3) dağılımları/ortalamaları birbirine eşittir(u gp=u ms)
#h1 değildir x=
df %>% 
  group_by(school) %>% 
  get_summary_stats(G3, type = "common")

ggboxplot(df, x = "school", y = "G3",
          color = "school",
          palette = "jco",
          add = "jitter")
#BÖYLECE BAKALIM EŞİT Mİ DEĞİL Mİ Bİ KONTROL EDERSİN



# P DEĞERİNE GÖRE T TEST VEYA U TEST

# Varsayim 1: Gruplara gore Normallik Testi
df %>% 
  group_by(school) %>% #her bir okulun kendi içinde normal dağıldı mı ona bakmak gerek
  shapiro_test(G3)
#p testi çok düşük geldi normal dağılmıyor t test olmuyor

stat.test <- df %>% 
  wilcox_test(G3 ~ school, paired = FALSE)
#schoola göre G3 lere bakar
#paired bağımsızlıkla alakalıdır.

stat.test

#p 0.05ten küçük oldu hipotez reddedildi birbirine eşit değildir







##############################
#HİPOTEZ 2


#haftalık ders çalışma saati final notunu etkiler mi
#Tüm Çalışma Süresi Gruplarının final notu G3  dağılımları ortalamaları eşittir
#bir sürekli ve 4 bağımsız değişken var



str(df$studytime)#FACTOR KONTROLU
df %>% freq_table(studytime)

ggboxplot(df, x='studytime', y='G3',
          color = 'studytime',
          palette = "jco")



df %>%
  group_by(studytime) %>%
  shapiro_test(G3)

# <2 ,2-5 ,5-10 için normal dağılım yokken 10< için normal dağılıyor o yüzden non parametrik
#ilk 3 değer normal dağılmadığı için anovayı kullanamıyoruz ve bu yüzden levene_testi de yapamıyoruz


# 1. Genel Test: Kruskal-Wallis
kw.test <- df %>% 
  kruskal_test(G3 ~ studytime)

kw.test
#ORTALAMALARI EŞİT GELMEDİ DEMEK Kİ H0I REDDETTİK
#burada en az birinin p değeri düşük çıktı ama hangi grubun düşük çıktı söylemez


#acaba hangi grubun düşük
# 2. Çoklu Karşılaştırma (Post-Hoc): Dunn Testi
#p.adj'ye bakılır 0.05ten küçükse h0 reddedildi
#0.05ten büyük olanlar için fark yokmuş


pwc <- df %>% 
  dunn_test(G3 ~ studytime, p.adjust.method = "bonferroni")

pwc


##################
#HİPOTEZ 3

#HAFTA SONU ALKOL TÜKETİMİ (WALC,5 KATEGORİ) İLE CİNSİYET ARASINDA İLİŞKİ VAR MI
# H0 BAĞIMSIZDIR İLİŞKİ YOKTUR DİYOR

# 1. Önce her iki değişkenin de factor olduğundan emin olalım
str(df$sex)
str(df$Walc)

table(df$Walc, df$sex)#frekanslara baktık

df %>% group_by(Walc, sex) %>%#önce walca göre sonra sex'e göre ayır
  summarise(
    n=n()
  ) %>% ggbarplot(x='Walc', y='n', color = 'sex',
                  position = position_dodge(),
                  label = TRUE, lab.pos = "in"
  )

chisq_test(table(df$Walc, df$sex))

#0.05ten küçük çıktı o yüzden h0 reddedilir
#Hafta sonu alkol tüketimi (Walc) ile cinsiyet (sex) birbirinden bağımlıdır



############################3
#HİPOTEZ 4
#TOPLAM ALKOL TÜKETİMİ İLE FİNAL NOTU ARASINDA ANLAMLI BİR İLİŞKİ VAR MI
#H0 ANLAMLI BİR KORELASYON YOKTUR.

df <- df %>% 
  mutate(alcohol_index = as.numeric(Dalc) + as.numeric(Walc))

str(df$alcohol_index)
freq_table(df$alcohol_index)#anlamlı olduğu için faktör yapmıyoruz büyüklük var.
str(df$G3)

#iki sayısalsa cor_test yapılacak fakat hangisi o yüzden ikisi de normal dağılıyor mu bakmak lazım.
df %>% 
  shapiro_test(alcohol_index, G3)


# 2. Ikisi de normal dagilmadigi icin (p < 0.05) Spearman Korelasyon Testi
df %>% 
  cor_test(alcohol_index, G3, method = "spearman")
# 0.05ten küçük olduğu için h0 hipotezi reddedilir
#ilişki vardır anlamlıdır yani

#cor=-0.2 olduğu için çok zayıf ilişki var


# Temel saçılım grafiği (Week 06 Pima tarzı)
ggplot(df) +
  geom_point(aes(x = alcohol_index, y = G3))

# Ekstra boyut (col = sex) ve facet_wrap ile (Proje yönergesi şartını da sağlar)
ggplot(df) +
  geom_point(aes(x = alcohol_index, y = G3, col = sex)) +
  facet_wrap(~ school)






#############################3
#HİPOTEZ 5 

df %>% 
  shapiro_test(G1, G3)
#0.05ten küçük geldi normal dağılmıyor spearman yapılacak


df %>% 
  cor_test(G1, G3, method = "spearman")
#0.05ten küçük geldi anlamlıymış
#0.88 corr çıktı demekki güçlü bir ilişki var

# Grafik 5A: Hocanın Week 06 temel scatterplot kalıbı (G1 vs G3)
ggplot(df) +
  geom_point(aes(x = G1, y = G3))

# Grafik 5B: Hocanın Week 06 renkli scatterplot kalıbı (Pima örneğindeki gibi)
ggplot(df) +
  geom_point(aes(x = G1, y = G3, col = sex))














#############
#HİPOTEZ 6

#h0: Sınava giren kız ve erkek öğrencilerin final notu (G3) dağılımları/ortalamaları birbirine eşitti

df_hipotez6 <- df%>% select(school,sex,studytime,G3) %>% filter(G3>0)
df_hipotez6 %>% 
  group_by(sex) %>% 
  slice_max(G3, n = 3)
#bakalım en max puan alan 3 kişiyi getirsin hem erkekten hem kızdan(eğer eşitse full getirir)


df_hipotez6 %>% 
  group_by(sex) %>% 
  get_summary_stats(G3, type = "common")


ggboxplot(df_hipotez6, x = "sex", y = "G3",
          color = "sex",
          facet.by = "school",
          palette = "jco",
          add = "jitter")


df_hipotez6 %>% 
  group_by(sex) %>% 
  shapiro_test(G3)

stat.hipotez6 <- df_hipotez6 %>% 
  wilcox_test(G3 ~ sex, paired = FALSE)

stat.hipotez6
#anlamlı bir fark vardır y


