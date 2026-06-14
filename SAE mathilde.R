# Chargement du fichier population_francaise_communes.csv
data <- read.csv2("population_francaise_communes.csv", fileEncoding = "UTF-8")

# Chargerement des librairies
install.packages("sampling")
library(sampling)

# partie 1 : Echantillonnage aleatoire simple

# 1. Creation d'un data frame  selection des colonnes utilent à notre étude
data <- data[, c("Code.département", "Commune", "Population.totale", "Nom.de.la.région")]

#Filtrer uniquement la région "Nouvelle-Aquitaine"
data_na <- subset(data, Nom.de.la.région == "Nouvelle-Aquitaine")
data_na$Population.totale <- gsub(" ", "", data_na$Population.totale)

# affichage des 6 premières lignes 
head(data_na)
nrow(data_na)

# 2. population U 
U <- data_na$Commune

# nombre total N de communes
N <- length(U)
data_na$Population.totale <- as.numeric(data_na$Population.totale)

# 3. nombre exact T d’habitants 
T <- sum(data_na$Population)  
T

# 4. Tirage aléatoire simple d'un échantillon avec n = 100 de l’ensemble des communes U
n <- 100
E <- sample(U, n)

# 5. Création d'une nouvelle table
donnees1 <- data_na[data_na$Commune %in% E, ]
donnees2 <- subset(donnees1, select = c("Commune", "Population.totale","Code.département")) 

# affichage des 6 premières lignes 
head(donnees2)

# 6.nombre moyen d’habitants de l’echantillon E 
xbar <- mean(donnees2$Population.totale)

# IDC`a 95% du nombre moyen d’habitants µ par commune
idcmoy <- t.test(donnees2$Population.totale)$conf.int

# 7. estimation Test du nombre d’habitants total T
T_est <- N * xbar
T_est

#intervalle de confiance (IDC) pour T
idcT <- idcmoy * N
idcT

#Calcule de la marge d’erreur
marge <- (idcT[2] - idcT[1]) / 2
marge

# Résumé
#summary(data_na$Population.totale)

# Partie 1.2  Echantillonnage aleatoire stratifie 

# 1. Création de strates
data_na$strate <- cut(
  data_na$Population.total, 
  breaks = c(0, 600, 1500,7000,1000000), 
  labels = c(1, 2, 3,4)
)

# 2. Création Nouvelle table 
data_strat <- data_na[, c("Commune", "Population.totale", "strate")]
data_strat <- data_strat[order(data_strat$strate), ]

# affichage des 6 premières lignes 
head(data_strat)

# 3. Tirage selon un sondage stratifie d'un ´echantillon E de taille n = 100 de communes,
Nh <- table(data_strat$strate)
N <- sum(Nh)
N
gh <- Nh / N
n = 100
nh <- round(c(n*Nh[1]/N,n*Nh[2]/N,n*Nh[3]/N,n*Nh[4]/N))
nh = c(25,25,25,25)  
fh <- nh / Nh 

# 4. Definir les 4 sous-´echantillons obtenus. 
st <- strata(data_strat, stratanames = c("strate"), size = nh, method = "srswr")
data1 <- getdata(data_strat, st)


ech1 <- subset(data1, strate == 1)
ech2 <- subset(data1, strate == 2)
ech3 <- subset(data1, strate == 3)
ech4 <- subset(data1, strate == 4)

# Moyennes
m1 <- mean(ech1$Population.totale)
m2 <- mean(ech2$Population.totale)
m3 <- mean(ech3$Population.totale)
m4 <- mean(ech4$Population.totale)

# Variances
var1 <- var(ech1$Population.totale)
var2 <- var(ech2$Population.totale)
var3 <- var(ech3$Population.totale)
var4 <- var(ech4$Population.totale)


# 5. estimation Xbstrat du nombre moyen d’habitant
Xbarst <- (Nh[1]*m1 + Nh[2]*m2 + Nh[3]*m3 + Nh[4]*m4) / N

#  une estimation de la variance de Xbstrat
varXbarst <- ((gh[1]^2 * (1 - fh[1]) * var1 / nh[1]) +
                (gh[2]^2 * (1 - fh[2]) * var2 / nh[2]) +
                (gh[3]^2 * (1 - fh[3]) * var3 / nh[3]) +
                (gh[4]^2 * (1 - fh[4]) * var4 / nh[4]))

# IDC à 95% 
alpha <- 0.05
binf <- Xbarst - qnorm(1 - alpha / 2) * sqrt(varXbarst)
bsup <- Xbarst + qnorm(1 - alpha / 2) * sqrt(varXbarst)
idcmoy <- c(binf, bsup)


# 6. Estimation du total de population  Tstrat
Tstr <- N * Xbarst 
binf = idcmoy[1]*N
bsup = idcmoy[2]*N

# IDC pour le nombre d’habitants T
idcT <- c(binf * N, bsup * N)
marge <- (idcT[2] - idcT[1]) / 2

# Affichage des résultats
Tstr
idcT
marge

# partie 2 : Traitement de donnnees d’enquete
enquete <- read.csv2("EnqueteSportEtudiant2024.csv", fileEncoding = "UTF-8")
head(enquete)

# Tableau croisé entre sport et sexe
a <- table(enquete$sport, enquete$sexe)

# Tableau croisé entre sport et niveau
b <- table(enquete$sport,enquete$niveau)

# Tableau croisé entre sport et reussite
c <- table(enquete$sport, enquete$reussite)


# test du khi 2

khideux = chisq.test(a)
khideux 

khideux = chisq.test(b)
khideux 

khideux = chisq.test(c)
khideux 


# V cramer 

n<- sum(a)
p<-nrow(a)
q<-ncol(a)
m<-min(p-1,q-1)
v<-sqrt(chisq.test(a)$statistic/(n*m))
v

n<- sum(b)
p<-nrow(b)
q<-ncol(b)
m<-min(p-1,q-1)
v<-sqrt(chisq.test(b)$statistic/(n*m))
v

n<- sum(c)
p<-nrow(c)
q<-ncol(c)
m<-min(p-1,q-1)
v<-sqrt(chisq.test(c)$statistic/(n*m))
v


