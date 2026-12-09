# Opg. 2.1
data <- read.csv("boligsiden.csv",header = T)
data <- data[2:nrow(data),]

#Det undersøges hvilke rækker der er NA i.
NA_rows <- data[!complete.cases(data),]
# Alle rækkerne med NA, mangler enten alle de unikke variable,
# eller alle talvariable. Alle de rækker fjernes derfor
# Det eneste der ændres er liggetid

# Data renses for liggetid
which(is.na(data$liggetid))
which(data$liggetid=="0 dag") # Ingen liggetider på 0 dage
which(data$liggetid=="1 dag") # Findes liggetider
which(data$liggetid=="2 dag") # Findes liggetider
which(data$liggetid=="3 dag") # Findes liggetider
#Det antages at alle NA værdier for liggetiden, betyder liggetiden er 0 dage
# Loopet ændrer alle NA værdierne til 1 dag
for (i in which(is.na(data$liggetid)))
  data$liggetid[i] <- "0 dag"

# Alle andre rækker med NA fjernes nu
data <- na.omit(data)

# Lav pris til numeric
data$pris <- sub(" kr\\.", "", data$pris)
data$pris <- sub("\\.", "", data$pris)
data$pris <- sub("\\.", "", data$pris)
data$pris <- as.numeric(data$pris)

# Lav liggetid til numerisk
data$liggetid <- sub(" dag","",data$liggetid)
data$liggetid <- as.numeric(data$liggetid)

# Fjern punktummer i kvmpris og mdudg da R læser det som et komma
data$kvmpris <- sub("\\.", "", data$kvmpris)
data$kvmpris <- as.numeric(data$kvmpris)
data$mdudg <- sub("\\.", "", data$mdudg)
data$mdudg <- as.numeric(data$mdudg)

# Lav opførselsår om til alder på bygning
data$alder <- (2024-data$opført)

# Lav 3-deling af postnumre
data$landsdel <- cut(
  data$postnr,
  breaks = c(0, 4999, 5999, 9999),
  labels = c("Sjælland", "Fyn", "Jylland")
)

# Tjekker for outliers i kvmpris.
boxplot(data$kvmpris)

# Tjekker for outliers i størrelse.
boxplot(data$størrelse)
min(data$størrelse)
data[data$størrelse <= 10,]
# Antages det må være en fejl. En bolig på 10 kvm kan ikke have 3 værelser.
# Den fjernes
data <- data[data$størrelse > 10,]

# Tjekker for outliers i mdudg.
boxplot(data$mdudg)

# Tjekkede boligsiden, og der er eksempler på en villa med en grundstørrelse
# på 1. Så det antages grundstørrelserne er korrekte.
boxplot(data$grund)


##2.2
corr_pris_stør <- cor(data$pris, data$størrelse)

##2.3
corr_kvm_vær <- round(cor(data$værelser, data$kvmpris),3)
corr_kvm_grund <- round(cor(data$grund, data$kvmpris),3)
corr_kvm_alder <- round(cor(data$alder, data$kvmpris),3)
corr_kvm_stør <- round(cor(data$størrelse, data$kvmpris),3)
corr_kvmp_ligge <- round(cor(data$liggetid, data$kvmpris),3)

kvm_landsdel <- lm(kvmpris ~ landsdel, data = data)
summary(kvm_landsdel)

# Korrelation måler styrke og retning mellem 2 lineærer regressioner.
correlations <- data.frame(
  Liggetid = corr_kvmp_ligge,
  Værelser = corr_kvm_vær,
  Grund = corr_kvm_grund,
  Alder = corr_kvm_alder,
  Størrelse = corr_kvm_stør,
  Landsdel = (summary(kvm_landsdel)$r.squared)*0.5,
  row.names = "kvmpris"
)

# R^2 forklarer hvor stor en del af y kan forklares ud fra udviklingen i x.
# 
rsquared <- data.frame(
  Liggetid = round(corr_kvmp_ligge^2,3),
  Værelser = round(corr_kvm_vær^2,3),
  Grund = round(corr_kvm_grund^2,3),
  Alder = round(corr_kvm_alder^2,3),
  Størrelse = round(corr_kvm_stør^2,3),
  Landsdel = summary(kvm_landsdel)$r.squared,
  row.names = "kvmpris"
)

# P-værdi viser hvor statistisk signifikant sammenhængen er
P_value <- data.frame(
  Liggetid = summary(lm(liggetid ~ kvmpris, 
                        data = data))$coefficients[2,4],
  Værelser = summary(lm(værelser ~ kvmpris, 
                        data = data))$coefficients[2,4],
  Grund = summary(lm(grund ~ kvmpris, data = 
                       data))$coefficients[2,4],
  Alder = summary(lm(alder ~ kvmpris, data = 
                       data))$coefficients[2,4],
  Størrelse = summary(lm(størrelse ~ kvmpris, 
                         data = data))$coefficients[2,4],
  Landsdel = summary(lm(kvmpris ~ landsdel, 
                        data = data))$coefficients[2,4],
  row.names = "kvmpris"
)

# 2.3 correlation matrix
# Landsdel er ikke inkluderet i matrix data endnu

Matrix_data <- data.frame(
  Størrelse = data$størrelse, 
  Værelser = data$værelser, 
  Grundstørrelse = data$grund, 
  Alder = data$alder, 
  Liggetid = data$liggetid
)


correlation_matrix <- cor(Matrix_data, use = "complete.obs")
correlation_matrix <- round(correlation_matrix, 3)
correlation_matrix <- correlation_matrix[2:5,1:5]
correlation_matrix[1,2:4]=""
correlation_matrix[2,3:4]=""
correlation_matrix[3,4]=""

# Alle korrelationerne er mellem uafhængige variabel, så der vil derfor ikke
# være nogen afhængighed mellem variablerne. Det giver derfor ikke mening at 
# beregne r^2 værdien.

summary(lm(kvmpris ~ værelser, 
           data = data))

