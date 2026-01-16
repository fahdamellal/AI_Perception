#Etape 1 : Formulation de la problematique 

#Etape 2 : Importer l'excel

library(psych)
library(readxl)
library(writexl)
library(ggplot2)
library(moments)

d1 <- read_excel("Project statistique/statistique.xlsx",
                 sheet = "Réponses au formulaire 1")
View(d1)

#Etape 3 : Pre-traiement

#Etape 3.1 : Codification & Conversion


#3.1.1-Genre

if(!is.character(d1$Genre)){
  d1$Genre=as.character((d1$Genre));
}
for(i in 1:length(d1$Genre)){
  if(d1$Genre[i]=="1") {d1$Genre[i]='homme';}
  if(d1$Genre[i]=="2") {d1$Genre[i]='femme';}
}
d1$Genre=as.factor(d1$Genre);


#3.1.2-Age (New)

if(!is.numeric(d1$Age)){
  d1$Age=as.numeric((d1$Age));
}



#3.1.3-Filière
#Conversion en caractères

if(!is.character(d1$Filière)){
  d1$Filière=as.character(d1$Filière)
}
#Recodification des valeurs

for(i in 1:length(d1$Filière)){
  if (d1$Filière[i]=="1") d1$Filière[i]='INFO'
  if (d1$Filière[i]=="2") d1$Filière[i]='INDUS'
  if (d1$Filière[i]=="3") d1$Filière[i]='RST'
  if (d1$Filière[i]=="4") d1$Filière[i]='ELEC'
  if (d1$Filière[i]=="5") d1$Filière[i]='MECA'
  if (d1$Filière[i]=="6") d1$Filière[i]='BIEE'
}
#Conversion finale

if(is.character(d1$Filière)){
  d1$Filière=as.factor(d1$Filière)
}

#3.1.4-Item1
#Conversion en caractères

if(!is.character(d1$item1)){
  d1$item1=as.character(d1$item1)
}
#Recodification d1es valeurs

for(i in 1:length(d1$item1)){
  if (d1$item1[i]=="1") d1$item1[i]="Jamais"
  if (d1$item1[i]=="2") d1$item1[i]="Rarement"
  if (d1$item1[i]=="3") d1$item1[i]="Parfois"
  if (d1$item1[i]=="4") d1$item1[i]="Souvent"
  if (d1$item1[i]=="5") d1$item1[i]="Toujours"
}
#Conversion finale

if(is.character(d1$item1)){
  d1$item1=as.ordered(d1$item1)
}

#3.1.5-Item2
#Conversion en caractères

if(!is.character(d1$item2)){
  d1$item2=as.character(d1$item2)
}
#Recod1ification d1es valeurs

for(i in 1:length(d1$item2)){
  if (d1$item2[i]=="1") d1$item2[i]="Jamais"
  if (d1$item2[i]=="2") d1$item2[i]="Rarement"
  if (d1$item2[i]=="3") d1$item2[i]="Parfois"
  if (d1$item2[i]=="4") d1$item2[i]="Souvent"
  if (d1$item2[i]=="5") d1$item2[i]="Toujours"
}

#Conversion finale
if(is.character(d1$item2)){
  d1$item2=as.ordered(d1$item2)
}

#3.1.6-Item3
#Conversion en caractères

if(!is.character(d1$item3)){
  d1$item3=as.character(d1$item3)
}
#Recod1ification des valeurs

for(i in 1:length(d1$item3)){
  if (d1$item3[i]=="1") d1$item3[i]="Pas du tout importante"
  if (d1$item3[i]=="2") d1$item3[i]="Peu importante"
  if (d1$item3[i]=="3") d1$item3[i]="Neutre"
  if (d1$item3[i]=="4") d1$item3[i]="Importante"
  if (d1$item3[i]=="5") d1$item3[i]="Très importante"
}

#Conversion finale
if(is.character(d1$item3)){
  d1$item3=as.ordered(d1$item3)
}

#3.1.7-Item4
#Conversion en caractères

if(!is.character(d1$item4)){
  d1$item4=as.character(d1$item4)
}
#Recodification des valeurs

for(i in 1:length(d1$item4)){
  if (d1$item4[i]=="1") d1$item4[i]="Beaucoup moins"
  if (d1$item4[i]=="2") d1$item4[i]="Un peu moins"
  if (d1$item4[i]=="3") d1$item4[i]="Neutre"
  if (d1$item4[i]=="4") d1$item4[i]="Un peu plus"
  if (d1$item4[i]=="5") d1$item4[i]="Beaucoup plus"
}

#Conversion finale
if(is.character(d1$item4)){
  d1$item4=as.ordered(d1$item4)
}


#3.1.8-Item5
#Conversion en caractères

if(!is.character(d1$item5)){
  d1$item5=as.character(d1$item5)
}
#Recodification des valeurs

for(i in 1:length(d1$item5)){
  if (d1$item5[i]=="1") d1$item5[i]="Pas utile du tout "
  if (d1$item5[i]=="2") d1$item5[i]="Moins utile"
  if (d1$item5[i]=="3") d1$item5[i]="Neutre"
  if (d1$item5[i]=="4") d1$item5[i]="Utile"
  if (d1$item5[i]=="5") d1$item5[i]="Très utile"
}

#Conversion finale
if(is.character(d1$item5)){
  d1$item5=as.ordered(d1$item5)
}



#3.1.9-Item6
#Conversion en caractères

if(!is.character(d1$item6)){
  d1$item6=as.character(d1$item6)
}
#Recodification des valeurs

for(i in 1:length(d1$item6)){
  if (d1$item6[i]=="1") d1$item6[i]="Negativement "
  if (d1$item6[i]=="2") d1$item6[i]="Neutre"
  if (d1$item6[i]=="3") d1$item6[i]="Positivement"
}

#Conversion finale
if(is.character(d1$item6)){
  d1$item6=as.ordered(d1$item6)
}



#13.1.0-Item7
#Conversion en caractères

if(!is.character(d1$item7)){
  d1$item7=as.character(d1$item7)
}
#Recodification des valeurs

for(i in 1:length(d1$item7)){
  if (d1$item7[i]=="1") d1$item7[i]="Ne pas Intégrée "
  if (d1$item7[i]=="2") d1$item7[i]="Peut être"
  if (d1$item7[i]=="3") d1$item7[i]="Oui Intégrée"
}

#Conversion finale
if(is.character(d1$item7)){
  d1$item7=as.ordered(d1$item7)
}


#3.1.11-Item8
#Conversion en caractères

if(!is.character(d1$item8)){
  d1$item8=as.character(d1$item8)
}
#Recodification des valeurs

for(i in 1:length(d1$item8)){
  if (d1$item8[i]=="1") d1$item8[i]="Très insatisfait "
  if (d1$item8[i]=="2") d1$item8[i]="Insatisfait"
  if (d1$item8[i]=="3") d1$item8[i]="Neutre"
  if (d1$item8[i]=="4") d1$item8[i]="Satisfait"
  if (d1$item8[i]=="5") d1$item8[i]="Très satisfait"
}

#Conversion finale
if(is.character(d1$item8)){
  d1$item8=as.ordered(d1$item8)
}

library(readxl)
library(writexl)
#write_xlsx(d1, "/Users/peace/Project statistique/Codifie.xlsx")
cod <- read_excel("Project statistique/Codifie.xlsx",
                 sheet = "Sheet1")
View(cod)

#3.2 Traitement des valeurs manquantes et aberrantes(New)


#3.2.1 : Aberrants
boxplot(d1$Age)

out <- boxplot.stats(d1$Age)$out

if(length(out)){
for (i in 1:length(d1$Age)) {
  for (j in 1:length(out)) {
    if (!is.na(d1$Age[i])) {
      if (d1$Age[i] == out[j]) {
        d1$Age[i] <- NA
      }
    }
  }
}

#3.2.2 : Manquants
count <- 0
for (i in 1:length(d1$Age)) {
  if (is.na(d1$Age[i])) {
    count <- count + 1
  }
}

pna <- (count / length(d1$Age)) * 100
if (pna >= 5) {
  for (i in 1:length(d1$Age)) {
    if (is.na(d1$Age[i])) {
      d1$Age[i] <- mean(d1$Age, na.rm = TRUE)
    }
  }
} else {
  for (i in length(d1$Age):1) {   
    if (is.na(d1$Age[i])) {
      d1 <- d1[-i, ] 
      print("supprimer")    
    }
  }
  
}
}


#3.3 Test de normalite a l'Age(Normality Test for Quantitative Variables)
shapiro.test(d1$Age)
library(moments)
skewness(d1$Age) 
kurtosis(d1$Age)
t.test(Age ~ Genre, data = d1)              
wilcox.test(Age ~ Genre, data = d1)         

#3.4 Test de fiabilite et de validite

#La conversion des itemss en valeurs numériques

# Item 1 
niveaux_freq <- c("Jamais" = 1, "Rarement" = 2, "Parfois" = 3, "Souvent" = 4, "Toujours" = 5)
d1$item1_num <- as.numeric(niveaux_freq[as.character(d1$item1)])


# Item 2
d1$item2_num <- as.numeric(niveaux_freq[as.character(d1$item2)])

# Item 3 (importance)
niveaux_importance <- c("Pas du tout importante" = 1, "Peu importante" = 2, 
                        "Neutre" = 3, "Importante" = 4, "Très importante" = 5)
d1$item3_num <- as.numeric(niveaux_importance[as.character(d1$item3)])

# Item 4 (évolution)
niveaux_evolution <- c("Beaucoup moins" = 1, "Un peu moins" = 2, 
                       "Neutre" = 3, "Un peu plus" = 4, "Beaucoup plus" = 5)
d1$item4_num <- as.numeric(niveaux_evolution[as.character(d1$item4)])

# Item 5 (utilité)
niveaux_utilite <- c("Pas utile du tout " = 1, "Moins utile" = 2, 
                     "Neutre" = 3, "Utile" = 4, "Très utile" = 5)
d1$item5_num <- as.numeric(niveaux_utilite[as.character(d1$item5)])

#Item 6 (influence sur relation enseignant)
niveaux_relation <- c("Negativement " = 1, "Neutre" = 2, "Positivement" = 3)
d1$item6_num <- as.numeric(niveaux_relation[as.character(d1$item6)])

#Item 7 (intégration de l’IA)
niveaux_integration <- c("Ne pas Intégrée " = 1, "Peut être" = 2, "Oui Intégrée" = 3)
d1$item7_num <- as.numeric(niveaux_integration[as.character(d1$item7)])

# Item 8 (satisfaction)
niveaux_satisfaction <- c("Très insatisfait " = 1, "Insatisfait" = 2,
                          "Neutre" = 3, "Satisfait" = 4, "Très satisfait" = 5)
d1$item8_num <- as.numeric(niveaux_satisfaction[as.character(d1$item8)])

#Tester la fiabilite :

fiabilite=data.frame(d1$item1_num,d1$item2_num,d1$item3_num,d1$item4_num,
                     d1$item5_num,d1$item6_num,d1$item7_num,d1$item8_num)

# write_xlsx(fiabilite, "/Users/peace/Project statistique/fiabilite.xlsx")

a=psych::alpha(fiabilite , check.keys = TRUE)
a$keys

#3.5 Test de representativite

#Representativite 
table(d1$Filière);
prop.table(table(d1$Filière));

#test de frequence 
chisq.test(table(d1$Filière),p = rep(1/6, 6));

# p value<5% :H1 acceptee H0 rejetee 
# H1 il y as de diff significative entre l'effective observee et l'effectif en cas d'equilibre 
# cc : H1 acceptee donc il  y a  de difference entre l'echnatillon et la population et la methode 
# de l'echantillonage est le stratifié non proportionnel


#4 Processing :
#4.1 Analyse exploratoire :

#Univariate Descriptive Statistics(New Screen )
summary(d1)

#Filiere Distribution 
#Histogram for Filiere
ggplot(d1, aes(x = Filière, fill = Filière)) +
  geom_bar(stat = "count") +
  theme_classic()


#Genre Distribution 
#Histogram for Genre

ggplot(d1, aes(x = Genre, fill = Genre)) +
  geom_bar(stat = "count") +
  theme_classic()

#Age Distribution (New)
#Histogram for Age

ggplot(d1, aes(x = Age, fill = Age)) +
  geom_bar(stat = "count") +
  theme_classic()


#Bivariate Descriptive Statistics

#Genre

table(d1$Genre)
chisq.test(table(d1$Genre))

#Filière

table(d1$Filière)
chisq.test(table(d1$Filière))

#Genre,Filière

table(d1$Genre , d1$Filière)
fisher.test(d1$Genre , d1$Filière)


#t-Test for Age by Gender(New)

t.test(d1$Age ~ d1$Genre)

#11)Teste de normalite sur  les hypotheses :

#1.Fréquence d’usage et évolution de l’utilisation de l’IA

#Creation of Colors

couleur <- c("yellow","lightskyblue","red","orange","lightpink","black")

Usage <- data.frame(d1$item1_num, d1$item2_num, d1$item4_num)

UsageMean <- rowMeans(Usage)

b=c(1,2,3,4,5)

hist(UsageMean, col = couleur,
     main = "Histogramme - Fréquence d’usage et évolution de l’utilisation de l’IA",
     xlab = "UsageMean",
     xaxt = "n")
axis(1, at = b)

#p value < 0.05

shapiro.test(UsageMean)# 1.676e-08 < 0.05 ⟶ on rejette H0
skewness(UsageMean)
kurtosis(UsageMean)
wilcox.test(UsageMean ~ Genre, data=d1) # Il n’y a pas de différence significative de UsageMean entre hommes et femmes
kruskal.test(UsageMean ~ Filière, data = d1) # UsageMean ne diffère pas significativement entre les 6 filières


#2.Perception de la valeur de l’IA dans la formation

Valeur <- data.frame(d1$item3_num, d1$item5_num, d1$item8_num)
ValeurMean <- rowMeans(Valeur)

hist(ValeurMean, col = couleur,
     main = "Histogramme - Perception de valeur de l'IA",
     xlab = "Importance",
     xaxt = "n")

axis(1, at = b)

shapiro.test(ValeurMean)
skewness(ValeurMean)
kurtosis(ValeurMean)
#Genre 
t.test(ValeurMean ~ Genre, data=d1) #pas de différence significative des moyennes.#p-value = 0.4093
wilcox.test(ValeurMean ~ Genre, data=d1) #pas de différence significative #p-value = 0.02139
#ValeurMean ne varie pas significativement selon le genre.
#Filiere
summary(aov(ValeurMean ~ Filière, data=d1))#différence  significative entre filières. #p = 0.0483
kruskal.test(ValeurMean ~ Filière, data=d1)#différence significative entre filières. #p = 0.02139
#ValeurMean varie significativement selon la filière.

#3.Acceptabilité de l’intégration de l’IA dans le cadre pédagogique

Accept <- data.frame(d1$item6_num, d1$item7_num)
AcceptMean <- rowMeans(Accept)

hist(AcceptMean, col = couleur,
     main = "Histogramme - Acceptabilite de l'IA",
     xlab = "AcceptMean")
shapiro.test(AcceptMean)
library(moments)
skewness(AcceptMean)
kurtosis(AcceptMean)
#Genre
t.test(AcceptMean ~ Genre, data=d1)        # pas de différence significative #p = 0.3381
wilcox.test(AcceptMean ~ Genre, data=d1)   # pas de différence significative #p = 0.4877
#AcceptMean ne diffère pas significativement selon le genre.
#Filiere
summary(aov(AcceptMean ~ Filière, data=d1))   # différence significative #p = 0.00942
kruskal.test(AcceptMean ~ Filière, data=d1)   # différence globale significative #p = 0.03935
#AcceptMean varie significativement selon la filière

#22)Test de comparaison sur  les hypotheses :


#1.Fréquence d’usage et évolution de l’utilisation de l’IA
chisq.test(table(UsageMean))



#2.Perception de la valeur de l’IA dans la formation

chisq.test(table(ValeurMean))
#3.Acceptabilité de l’intégration de l’IA dans le cadre pédagogique

chisq.test(table(AcceptMean))

#33)Test d'Association sur les hypotheses :


#1.Fréquence d’usage et évolution de l’utilisation de l’IA
table(d1$item1_num)
table(d1$item2_num)
table(d1$item4_num)


#2.Perception de la valeur de l’IA dans la formation

table(d1$item3_num)
table(d1$item5_num)
table(d1$item8_num)


#3.Acceptabilité de l’intégration de l’IA dans le cadre pédagogique

table(d1$item6_num)
table(d1$item7_num)


# 1.Test d'association entre Usage (items 1,2,4) et  Valeur (items 3,5,8)

for (i in c(1, 2, 4)) {
  for (j in c(3, 5, 8)) {
    tab1 <- table(d1[[paste0("item", i, "_num")]],
                  d1[[paste0("item", j, "_num")]])
    
    test_result1 <- chisq.test(tab1,simulate.p.value = TRUE, B = 10000)
    
    cat("Association entre item", i, "et item", j,
        ": p-value =", test_result1$p.value, "\n")
  }
}

# 2.Test d'association entre Integration d'IA (items 1,2,4) et  Valeur (items 3,5,8)

for (i in c(6,7)) {
  for (j in c(3, 5, 8)) {
    tab2 <- table(d1[[paste0("item", i, "_num")]],
                  d1[[paste0("item", j, "_num")]])
    
    test_result2 <- chisq.test(tab2,simulate.p.value = TRUE, B = 10000)
    
    cat("Association entre item", i, "et item", j,
        ": p-value =", test_result2$p.value, "\n")
  }
}

#44)Correlation Test



Items <- c("item1_num","item2_num","item3_num",
           "item4_num","item5_num","item6_num",
           "item7_num","item8_num")

#1.The correlation test between item3 and each of the other items: 

for (Item in Items) {
  if (Item != "item3_num") {
    correlation_test <- cor.test(d1[["item3_num"]], d1[[Item]],
                                 method = "spearman",
                                 exact = FALSE)
    
    print(paste("Correlation test between item3_num and", Item))
    print(correlation_test)
  }
}

#2.The correlation test between item7 and each of the other items: 

for (Item in Items) {
  if (Item != "item7_num") {
    correlation_test <- cor.test(d1[["item7_num"]], d1[[Item]],
                                 method = "spearman",
                                 exact = FALSE)
    
    print(paste("Correlation test between item7_num and", Item))
    print(correlation_test)
  }
}


#3.The correlation test between item8 and each of the other items: 

for (Item in Items) {
  if (Item != "item8_num") {
    correlation_test <- cor.test(d1[["item8_num"]], d1[[Item]],
                                 method = "spearman")
    
    print(paste("Correlation test between item8_num and", Item))
    print(correlation_test)
  }
}


#4.The correlation test between item6 and each of the other items: 

for (Item in Items) {
  if (Item != "item6_num") {
    correlation_test <- cor.test(d1[["item6_num"]], d1[[Item]],
                                 method = "spearman",
                                 exact = FALSE)
    
    print(paste("Correlation test between item6_num and", Item))
    print(correlation_test)
  }
}

#5.Matrice de coorelation
Items_num <- d1[, Items]

cor(Items_num, method = "spearman")



