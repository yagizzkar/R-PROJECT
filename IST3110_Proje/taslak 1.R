library(rstatix); library(ggpubr)

#KOD sÜTUN AÇIKLAMASI
# ==============================================================================
# DATASET VARIABLES DESCRIPTION (VERI SETI DEGISKEN ACIKLAMALARI)
# ==============================================================================

# --- 1. Demographic & Family Background (Demografik ve Aile Bilgileri) ---
# school     : Student's school / Okul ('GP': Gabriel Pereira, 'MS': Mousinho da Silveira)
# sex        : Student's sex / Cinsiyet ('F': Female/Kadin, 'M': Male/Erkek)
# age        : Student's age / Yas (numeric: 15 to 22)
# address    : Home address type / Adres tipi ('U': Urban/Sehir, 'R': Rural/Kirsal)
# famsize    : Family size / Aile buyuklugu ('LE3': <= 3, 'GT3': > 3)
# Pstatus    : Parent's cohabitation status / Ebeveyn birlikteligi ('T': Together/Birlikte, 'A': Apart/Ayri)
# Medu       : Mother's education / Anne egitim duzeyi (0: none, 1: primary, 2: 5th-9th, 3: secondary, 4: higher)
# Fedu       : Father's education / Baba egitim duzeyi (0: none, 1: primary, 2: 5th-9th, 3: secondary, 4: higher)
# Mjob       : Mother's job / Anne meslegi ('teacher', 'health', 'services', 'at_home', 'other')
# Fjob       : Father's job / Baba meslegi ('teacher', 'health', 'services', 'at_home', 'other')
# guardian   : Student's guardian / Yasal veli ('mother', 'father', 'other')

# --- 2. School & Study Factors (Okul ve Calisma Durumu) ---
# reason     : Reason to choose this school / Okul secme nedeni ('home', 'reputation', 'course', 'other')
# traveltime : Home to school travel time / Okula ulasim suresi (1: <15m, 2: 15-30m, 3: 30m-1h, 4: >1h)
# studytime  : Weekly study time / Haftalik ders calisma suresi (1: <2h, 2: 2-5h, 3: 5-10h, 4: >10h)
# failures   : Number of past class failures / Gecmis basarisiz ders sayisi (numeric: 0 to 4)
# schoolsup  : Extra educational support / Okuldan ekstra egitim destegi ('yes', 'no')
# famsup     : Family educational support / Aileden egitim destegi ('yes', 'no')
# paid       : Extra paid classes within the course subject / Ucretli ozel ders ('yes', 'no')
# activities : Extra-curricular activities / Okul disi sosyal aktiviteler ('yes', 'no')
# nursery    : Attended nursery school / Anaokuluna gitme durumu ('yes', 'no')
# higher     : Wants to take higher education / Universite okuma istegi ('yes', 'no')
# internet   : Internet access at home / Evde internet erisimi ('yes', 'no')
# romantic   : With a romantic relationship / Romantik iliski durumu ('yes', 'no')

# --- 3. Social Life, Habits & Health (Sosyal Hayat, Aliskanliklar ve Saglik) ---
# famrel     : Quality of family relationships / Aile iliskisi kalitesi (1: very bad to 5: excellent)
# freetime   : Free time after school / Okul sonrasi bos zaman (1: very low to 5: very high)
# goout      : Going out with friends / Arkadaslarla disari cikma sikligi (1: very low to 5: very high)
# Dalc       : Workday alcohol consumption / Hafta ici alkol tuketimi (1: very low to 5: very high)
# Walc       : Weekend alcohol consumption / Hafta sonu alkol tuketimi (1: very low to 5: very high)
# health     : Current health status / Mevcut saglik durumu (1: very bad to 5: very good)
# absences   : Number of school absences / Okul devamsizlik gun sayisi (numeric: 0 to 93)

# --- 4. Grades / Target Variables (Sinav Notlari - 0 to 20) ---
# G1         : First period grade / 1. Donem notu  vize 1
# G2         : Second period grade / 2. Donem notu  vize 2
# G3         : Final grade / Yil sonu final notu (Target variable / Ana hedef degisken)
# ==============================================================================

# 1. Gerekli kutuphaneleri yukle
library(tidyverse)
library(rstatix)
library(ggpubr)
library(dplyr)

# 2. Veri setini oku (Sutunlar noktali virgul ile ayrildigi icin read.csv2 veya sep=";" kullanilir)
df <- read.csv("student_performance/student-por.csv", sep = ";", stringsAsFactors = FALSE)
# 3. Verinin dogru okundugunu kontrol et (33 sutun ayri ayri gorunmeli)
glimpse(df)

df$schoolsup  <- ifelse(df$schoolsup == "yes", 1, 0)
df$famsup     <- ifelse(df$famsup == "yes", 1, 0)
df$paid       <- ifelse(df$paid == "yes", 1, 0)
df$activities <- ifelse(df$activities == "yes", 1, 0)
df$nursery    <- ifelse(df$nursery == "yes", 1, 0)
df$higher     <- ifelse(df$higher == "yes", 1, 0)
df$internet   <- ifelse(df$internet == "yes", 1, 0)
df$romantic   <- ifelse(df$romantic == "yes", 1, 0)

df$schoolsup  <- factor(df$schoolsup,  levels = 0:1, labels = c("no", "yes"))
df$famsup     <- factor(df$famsup,     levels = 0:1, labels = c("no", "yes"))
df$paid       <- factor(df$paid,       levels = 0:1, labels = c("no", "yes"))
df$activities <- factor(df$activities, levels = 0:1, labels = c("no", "yes"))
df$nursery    <- factor(df$nursery,    levels = 0:1, labels = c("no", "yes"))
df$higher     <- factor(df$higher,     levels = 0:1, labels = c("no", "yes"))
df$internet   <- factor(df$internet,   levels = 0:1, labels = c("no", "yes"))
df$romantic   <- factor(df$romantic,   levels = 0:1, labels = c("no", "yes"))

df <- df %>% mutate(status=ifelse(G3>=10,"Pass","Fail"))
#bizim finalin 40 ve üstü olması gibi

glimpse(df)
df$status <- factor(df$status, levels = c("Fail", "Pass"))
df$sex <- factor(df$sex, levels = c("F", "M"))


#
df$Medu <- factor(df$Medu, levels = 0:4, labels = c("none", "primary", "middle", "high", "university"))
df$Fedu <- factor(df$Fedu, levels = 0:4, labels = c("none", "primary", "middle", "high", "university"))


#BURADA SİTEDE VERİLENLERE UYGUN ŞEKİLDE FACTORLÜYORUZ

df$studytime  <- factor(df$studytime,  levels = 1:4, labels = c("<2 hours", "2-5 hours", "5-10 hours", ">10 hours"))
df$traveltime <- factor(df$traveltime, levels = 1:4, labels = c("<15 min", "15-30 min", "30 min-1 hour", ">1 hour"))


#cut ile önce 2 parçaya bölelim neden 14 15 alırsak 15ler geride kalacaktı 
# 1. cut() ile kes (R bunlari "(14,16]", "(16,18]", "(18,20]", "(20,22]" diye isimlendirir)
df$age_group <- cut(df$age, c(14, 16, 18, 20, 22))

# 2. levels kismina R'in urettigi parantezli isimleri birebir yaz
df$age_group <- factor(df$age_group, 
                       levels = c("(14,16]", "(16,18]", "(18,20]", "(20,22]"), 
                       labels = c("15-16", "17-18", "19-20", "21-22"))

# 3. Kontrol et
table(df$age_group)
barplot(table(df$age_group))


#chr değişiöi
df$school   <- factor(df$school,   levels = c("GP", "MS"), labels = c("Gabriel Pereira", "Mousinho da Silveira"))
df$address  <- factor(df$address,  levels = c("U", "R"),   labels = c("urban", "rural"))
df$famsize  <- factor(df$famsize,  levels = c("LE3", "GT3"), labels = c("<=3", ">3"))
df$Pstatus  <- factor(df$Pstatus,  levels = c("T", "A"),   labels = c("together", "apart"))
df$Mjob     <- factor(df$Mjob,     levels = c("teacher", "health", "services", "at_home", "other"),
                      labels = c("teacher", "health", "services", "at_home", "other"))
df$Fjob     <- factor(df$Fjob,     levels = c("teacher", "health", "services", "at_home", "other"),
                      labels = c("teacher", "health", "services", "at_home", "other"))
df$reason   <- factor(df$reason,   levels = c("home", "reputation", "course", "other"),
                      labels = c("home", "reputation", "course", "other"))
df$guardian <- factor(df$guardian, levels = c("mother", "father", "other"),
                      labels = c("mother", "father", "other"))

df$famrel   <- factor(df$famrel,   levels = 1:5, labels = c("very bad", "bad", "neutral", "good", "excellent"))
df$freetime <- factor(df$freetime, levels = 1:5, labels = c("very low", "low", "medium", "high", "very high"))
df$goout    <- factor(df$goout,    levels = 1:5, labels = c("very low", "low", "medium", "high", "very high"))
df$Dalc     <- factor(df$Dalc,     levels = 1:5, labels = c("very low", "low", "medium", "high", "very high"))
df$Walc     <- factor(df$Walc,     levels = 1:5, labels = c("very low", "low", "medium", "high", "very high"))
df$health   <- factor(df$health,   levels = 1:5, labels = c("very bad", "bad", "neutral", "good", "very good"))

summary(df)

