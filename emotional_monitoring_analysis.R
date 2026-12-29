
# -------------------------------------------------------------------------
#CORSO: Statistica Computazionale a.s 2025-2026
#COMPONENTI GRUPPO : Taoufik Ahlam & Taoufik Btissam
#PROGETTO:Emotional Monitoring and Feedback System
# -------------------------------------------------------------------------

# STATISTICA COMPUTAZIONALE PROGETTO --------------------------------------

#importare il dataset
rm(list=ls()) 

#Caricamendo del dataset : Environment -> Import Dataset -> From Excel -> Browse -> Import
emotional_monitoring<- read.csv("data/emotional_monitoring_dataset_with_target.csv", stringsAsFactors = TRUE)

# View(emotional_monitoring)

anyNA(emotional_monitoring) #Non ci sono dati mancanti
dim(emotional_monitoring)
#1000 unità statistiche e 14 variabili

n<-nrow(emotional_monitoring)
p<-ncol(emotional_monitoring)

#un primo check per verificare di aver importato i dati correttamente 

head(emotional_monitoring) #visualizzo le prime righe
tail(emotional_monitoring)#visualizzo le ultime righe

colnames(emotional_monitoring)

str(emotional_monitoring)
summary(emotional_monitoring)

#########################
#VARIABILI FISIOLOGICHE#
########################

#Heart Rate: Frequenza cardiaca, indica il numero di battiti del cuore al minuto (BPM)
#SkinConductance : Conduttanza Cutanea, misura la capacità della pelle di condurre elettricità che varia con la sudorazione
#EEG: Elettorncefalogramma , misura l'attività elettrica del cervello 
#Temperature: Temperatura , misura la temperatura corporea del soggetto in Celsius
#PupilDiameter: Diametro Pupillare, indica la dilatazione della pupilla
#CortisolLevel : Livello di Cortisolo, indica una stipa del livello di cortisolo , noto come "ormone dello stress"

###########################
#VARIABILI COMPORTAMENTALI#
###########################

#Smile Intensity: Intensità del Sorriso,  indica quanto intensamente il soggetto sta sorridendo (rilevato tramite analisi facciale)
#Frown Intensity: Intensità del Corrugamento ,misura l'intensità dell'espressione accigliata o corrucciata
#ActivityLevel: Livello di Attività, misura quanto il soggetto si sta muovendo

########################
#VARIABILI AMBIENTNTALI#
########################
#AmbientNoiseLevel : Livello di Rumore Ambientale, misura l'intensità del suono nell'ambiente circostante.
#LightingLevel: Livello di Illuminazione, indica la quantità di luce presente nell'ambiente.

###########
#ETICHETTE#
###########
#EmotionalState: Stato Emotivo,descrive l'emozione provata (es. "engaged","partially engaged", "disengaged").
#CognitiveState: Stato Cognitivo,descrive lo stato mentale o di attenzione (es. "focused" , "distracted").
#EngagementLevel: Livello di Coinvolgimento,valore numerico (es. 1, 2, 3) che quantifica il grado complessivo di coinvolgimento del soggetto. 


#1.ANALISI ESPLORATIVA --------------------------------------------------------

# ==============================================================================
#PASSO 0: SELEZIONE DELLE VARIABILI  
# ==============================================================================

library(tidyverse)
library(ggcorrplot)

#Si escludono le colonne categoriche (EmotionalState, CognitiveState) e la variabile target (EngagementLevel) 

emotional_monitoring_numeric <- emotional_monitoring %>%
  select(-EngagementLevel)%>%
  select_if(is.numeric)

# ==============================================================================
#PASSO 1: MATRICE DI CORRELAZIONE DI PEARSON
# ==============================================================================

(correlazioni <-round(cor(emotional_monitoring_numeric, use="pairwise.complete.obs"),2))

#Visualizzazione della Matrice di Correlazione di Pearson

ggcorrplot(correlazioni,
           hc.order = T, 
           type = "lower",
           lab = T,
           title = "Matrice di Correlazione: Variabili Fisiologiche",
           ggtheme = theme_minimal())
#Si cercano le aree di forte multicollinearità (rosso e blu).La presenza di forti correlazioni giustifica l'utilizzo della PCA per ridurre la ridondanza

# ==============================================================================
#PASSO 2: ANALISI DELLE COMPONENTI PRINCIPALI (PCA)
# ==============================================================================

# ---Standardizzazione---

#Scaling : questo passaggio è fondamentale in quanto le variabili hanno unità di misura diverse (es. HeartRate in BPM vs Temperature in Celsius )

pca_result <- prcomp(emotional_monitoring_numeric , scale. = TRUE)

#---Analisi della varianza spiegata---
summary(pca_result)

#---Scree Plot---
#l'obiettivo da questo grafico è quello di identificare il "gomito" per decidere quante componenti tenere
plot(pca_result, type = "l", main = "Scree Plot - Varianza per Componente")
grid()

#---Interpretazione dei loadings---

# Visualizziamo i pesi delle variabili sulle prime 2 componenti
print("Loadings (Pesi delle variabili sulle prime 2 PC):")
print(round(pca_result$rotation[, 1:2], 3))

#--- Biplot---

biplot(pca_result, scale = 0, cex = 0.7, main = "PCA Biplot") # Biplot standard di R

library(ggplot2)
if(require(ggfortify)){
  autoplot(pca_result, data = emotional_monitoring, colour = 'EmotionalState',
           loadings = TRUE, loadings.label = TRUE, loadings.label.size = 3) +
    theme_bw()+
    ggtitle("Biplot PCA: Pattern di Attivazione Fisiologica ")
} 



# 2. CLUSTERING ----------------------------------------------------------------

library(mclust)
#Invece di usare i punteggi PCA, selezioniamo le variabili originali con i loadings più alti.

# ==============================================================================
#  PASSO 0 : MODEL-BASED CLUSTERING | SENZA VINCOLO SUL NUMERO DI GRUPPI
# ==============================================================================

# PC1 -> Selezioniamo HeartRate, CortisolLevel,SmileIntensity , EEG, FrownIntensity

# a.SELEZIONE DELLE VARIABILI 
#----------------------------

#Creiamo il subset ridotto con le sole variabili di interesse

data_reduced <- emotional_monitoring_numeric %>%
  select("HeartRate", "CortisolLevel", "SmileIntensity","EEG", "FrownIntensity")

# b.STANDARDIZZAZIONE 
#---------------------

# Fondamentale perché le unità di misura delle variabili considerate sono diverse 
emotional_monitoring_for_clustering <- scale(data_reduced)


#c.ESECUZIONE DEL MODELLO SENZA IL VINCOLO SUL NUMERO DI GRUPPI
#---------------------------------------------------------------

emotional_monitoring.mclust<-Mclust(emotional_monitoring_for_clustering)
summary(emotional_monitoring.mclust)


#Mclust VVI (diagonal, varying volume and shape) model with 4 components: 
  
#  log-likelihood    n   df       BIC         ICL
#   -2295.258     1000   32   -4811.565    -4811.565
#
#Clustering table:
#  1   2   3    
# 332 139 312

#BIC VS ICL
emotional_monitoring.mclustICL<-mclustICL(emotional_monitoring_for_clustering)
summary(emotional_monitoring.mclustICL)

#Best ICL values:
#             VVI,3      VVE,3       VVI,4
#ICL      -4811.565 -4872.03303  -4893.44593
#ICL diff     0.000   -60.46774   -81.88064

plot(emotional_monitoring.mclust,what ="BIC")
plot(emotional_monitoring.mclustICL)


emotional_monitoring.mclust$BIC
#Top 3 models based on the BIC criterion: 
#  VVI,3     VVI,6     VVI,5 
#-4811.565 -4818.394 -4822.263 

emotional_monitoring.mclustICL
#Top 3 models based on the ICL criterion: 
#  VVI,3     VVE,3     VVI,4 
#-4811.565 -4872.033 -4893.446 

# ==============================================================================
# PASSO 1 :EVALUATION OF CLASSIFICATION
# ==============================================================================
emotional_monitoring_labels<-emotional_monitoring%>%
  select(-EngagementLevel, -CognitiveState)

str(emotional_monitoring.mclust)

(emotional_monitoring.state.cluster<-emotional_monitoring.mclust$classification) #labels giving by model-base clustering
(emotional_monitoring.state.true<-emotional_monitoring_labels$EmotionalState) #true labels

# ---CER: Classification error measures---

classError(emotional_monitoring.state.cluster,class = emotional_monitoring.state.true)

# CER (Classification Error Rate) 0 (CER=1-accuracy=0.00) 

#---ARI (Adjusted Rand Index)
adjustedRandIndex(emotional_monitoring.state.cluster,emotional_monitoring.state.true)
#ARI: 1 

#---Matrice di Confusione---

library("caret")

table(Cluster_Trovato = emotional_monitoring.mclust$classification, 
      Stato_Reale = emotional_monitoring$EmotionalState)

(clust<-as.factor(emotional_monitoring.state.cluster))
(true<-emotional_monitoring.state.true)

levels(clust)<-c("engaged","partially engaged", "disengaged")
confusionMatrix(clust,true)

#                    Reference
#Prediction          disengaged engaged partially engaged
#disengaged               321       0                 0
#engaged                    0     332                 0
#partially engaged          0       0               347

# ==============================================================================
# PASSO 2: DATA VISUALISATION
# ==============================================================================

emotional_monitoring_for_clustering<-as.data.frame(emotional_monitoring_for_clustering)

par(mfrow=c(1,2))

#Plot true classification
#------------------------
coordProj(emotional_monitoring_for_clustering,dimens=c(1,3),what="classification",
          classification = emotional_monitoring.state.true,
          col=c("red","blue","lightgreen"),symbols = c(17,21,16),
          sub= "(a) True classification")


#Plot mclust classification
#--------------------------
coordProj(emotional_monitoring_for_clustering,dimens=c(1,3),what="classification",
          classification = emotional_monitoring.state.cluster,
          col=c("blue","lightgreen","red"),symbols = c(21,16,17),
          sub= "(b) Model-Based Clustering")

par(mfrow=c(1,1))


#Uncertainty plot
#-----------------

uncerPlot(z=emotional_monitoring.mclust$z)

#Plot mclust uncertainty
#------------------------

coordProj(data=emotional_monitoring_for_clustering,dimens=c(1,3),what ="uncertainty",
          parameters=emotional_monitoring.mclust$parameters, z=emotional_monitoring.mclust$z)

# ==============================================================================
# PASSO 3: CLUSTER  ANALYSIS USING NON-MODEL-BASED METHODS 
# ==============================================================================

#---Single link clustering---

tmp<-hclust(dist(emotional_monitoring_for_clustering),method = "single")
emotional_monitoring.single<-rect.hclust(tmp,k=3)

(n.emotional_monitoring<-length(emotional_monitoring_numeric[,1]))
emotional_monitoring.single.class<-rep(NA,n.emotional_monitoring)

for(g in 1:3)emotional_monitoring.single.class[emotional_monitoring.single[[g]]]<-g
coordProj(emotional_monitoring_for_clustering,dimens = c(1,3),what="classification",
          col=c("blue","lightgreen","red"),symbols = c(16,17,0),
          classification = emotional_monitoring.single.class,sub="(c)Single link")

classError(emotional_monitoring.single.class,emotional_monitoring.state.true)


adjustedRandIndex(emotional_monitoring.single.class,emotional_monitoring.state.true)


#---Average link clustering---


tmp<-hclust(dist(emotional_monitoring_for_clustering),method = "average")
emotional_monitoring.average<-rect.hclust(tmp,k=3)

(n.emotional_monitoring<-length(emotional_monitoring[,1]))

emotional_monitoring.average.class<-rep(NA,n.emotional_monitoring)

for(g in 1:3)emotional_monitoring.average.class[emotional_monitoring.average[[g]]]<-g
coordProj(emotional_monitoring_for_clustering,dimens = c(1,3),what="classification",
          col=c("blue","lightgreen","red"),symbols = c(16,17,0),
          classification = emotional_monitoring.average.class,sub="(d)Avarege link")

classError(emotional_monitoring.average.class,emotional_monitoring.state.true)


adjustedRandIndex(emotional_monitoring.average.class,emotional_monitoring.state.true)

#---Complete link clustering---

tmp<-hclust(dist(emotional_monitoring_for_clustering),method = "complete")
emotional_monitoring.complete<-rect.hclust(tmp,k=3)

(n.emotional_monitoring<-length(emotional_monitoring_numeric[,1]))
emotional_monitoring.complete.class<-rep(NA,n.emotional_monitoring)

for(g in 1:3)emotional_monitoring.complete.class[emotional_monitoring.complete[[g]]]<-g
coordProj(emotional_monitoring_for_clustering,dimens = c(1,3),what="classification",
          col=c("blue","lightgreen","red"),symbols = c(16,17,0),
          classification = emotional_monitoring.complete.class,sub="(e)Complete link")

classError(emotional_monitoring.complete.class,emotional_monitoring.state.true)


adjustedRandIndex(emotional_monitoring.complete.class,emotional_monitoring.state.true)


#---K-MEANS CLUSTERING---

emotional_monitoring.kmeans<-kmeans(emotional_monitoring_for_clustering,centers =3, nstart= 25)
coordProj(emotional_monitoring_for_clustering,dimens = c(1,3),what="classification",
          col=c("blue","red","lightgreen"),symbols = c(16,17,0),
          classification = emotional_monitoring.kmeans$cluster,sub="(f) k means")

classError(emotional_monitoring.kmeans$cluster,emotional_monitoring.state.true)


adjustedRandIndex(emotional_monitoring.kmeans$cluster,emotional_monitoring.state.true)

# ==============================================================================
# PASSO 4 :CURVE DI LIVELLO
# ==============================================================================

emotional_monitoring_density<-densityMclust(emotional_monitoring_for_clustering,model="VVI",G=3)
plot(emotional_monitoring_density,what="density",type="image",data= emotional_monitoring_for_clustering)

# ==============================================================================
# PASSO 5: KL DISTANCE
# ==============================================================================

KL_distance<-function(model,k1,k2){
  
 #1.estrazione dei parametri dal modello mclust
  
  #a.Medie (mu)
  mu1<-model$parameters$mean[,k1]
  mu2<-model$parameters$mean[,k2]
  
  #b.Matrici di varianza e covarianza (sigma)
  S1<-model$parameters$variance$sigma[,,k1]
  S2<-model$parameters$variance$sigma[,,k2]
  
  #c.numero dei fenomeni d
  d<-length(mu1)
  
 #2.Calcolo delle matrici inverse (sigma^-1)
  inv_S1<-solve(S1)
  inv_S2<-solve(S2)
  
 #3.Implementazione della formula 
  diff_mu<- mu1-mu2
  term_mean<-0.5*t(diff_mu) %*%(inv_S1 + inv_S2) %*% diff_mu
  term_trace<-0.5*sum(diag((S1 %*% inv_S2) + (inv_S1%*%S2)))
  
  resultato <-term_mean + term_trace - d
  return(as.numeric(resultato))
  
}

#KL distance tra i diversi gruppi

kl_distance_1_2<-round(KL_distance(emotional_monitoring.mclust,1,2),2)
print(paste("Distanza KL tra cluster 1 e 2:",kl_distance_1_2))

kl_distance_1_3<-round(KL_distance(emotional_monitoring.mclust,1,3),2)
print(paste("Distanza KL tra cluster 1 e 3:",kl_distance_1_3))

kl_distance_2_3<-round(KL_distance(emotional_monitoring.mclust,2,3),2)
print(paste("Distanza KL tra cluster 2 e 3:",kl_distance_2_3))

# Recupera automaticamente il numero di cluster dal modello
G <- emotional_monitoring.mclust$G 

# Crea una matrice vuota G x G
matrice_KL <- matrix(0, nrow = G, ncol = G)
rownames(matrice_KL) <- paste("Cluster", 1:G)
colnames(matrice_KL) <- paste("Cluster", 1:G)

# Riempie la matrice
for (i in 1:G) {
  for (j in 1:G) {
    if (i != j) {
      # Calcola la distanza usando la funzione creata prima
      matrice_KL[i, j] <- KL_distance(emotional_monitoring.mclust, i, j)
    }
  }
}

# Visualizza la matrice arrotondata a 2 decimali per pulizia
print(round(matrice_KL, 2))

# ==============================================================================
# PASSO 6: ENTROPIA
# ==============================================================================

entropia<-function(model){
# 1. Estraiamo la matrice Z (probabilità a posteriori)
  # Z è una matrice dove:
  # - Le righe sono le osservazioni (i)
  # - Le colonne sono i cluster (j)
  
  z_matrix <- model$z
  
# 2. Calcolo del termine z * log(z)
  log_z <- log(z_matrix)
  term <- z_matrix * log_z

#3. Implemento la formula
  en <- -sum(term)
  return(en)
  
}

valore_entropia <- round(entropia(emotional_monitoring.mclust),3)

print(paste("L'entropia della classificazione è: ", valore_entropia))

# ==============================================================================
# PASSO 7: PROFILAZIONE DEI CLUSTER (Interpretazione Biologica)
# ==============================================================================

# Obiettivo: Calcolare la media delle variabili per ogni cluster per capire
# cosa rappresentano fisicamente (es. Cluster 1 = Stressato?)

# 1. Uniamo i dati ORIGINALI (non scalati, così leggiamo i valori veri) alla classificazione
df_profile <- emotional_monitoring %>%
  select(HeartRate, CortisolLevel, SkinConductance, Temperature, SmileIntensity) %>%
  mutate(Cluster = factor(emotional_monitoring.mclust$classification))

# 2. Calcoliamo le medie per gruppo
library(dplyr)
cluster_summary <- df_profile %>%
  group_by(Cluster) %>%
  summarise_all(mean) %>%
  mutate_if(is.numeric, round, 2) # Arrotondiamo a 2 decimali

# 3. Visualizziamo la tabella
print("--- Profilo Medio dei Cluster (Valori Reali) ---")
print(as.data.frame(cluster_summary))

# 4. Boxplot per visualizzare le differenze 

par(mfrow=c(1,2))
#Battito Cardiaco nei 3 Cluster
boxplot(HeartRate ~ Cluster, data = df_profile, 
        col = c("red2", "green3", "dodgerblue"),
        main = "Distribuzione del Battito Cardiaco nei Cluster",
        xlab = "Cluster Identificato", ylab = "Heart Rate (BPM)")

#Livello di cortisolo nei 3 Cluster
boxplot(CortisolLevel ~ Cluster, data = df_profile, 
        col = c("red2", "green3", "dodgerblue"),
        main = "Distribuzione del Livello di Corisolo nei Cluster",
        xlab = "Cluster Identificato", ylab = "Livello di Cortisolo")




# 3.CLASSIFICATION --------------------------------------------------------

# ==============================================================================
# PASSO 0: PREPARAZIONE AMBIENTE E SELEZIONE DELLE FEATURES
# ==============================================================================

# Caricamento librerie per il Model-Based Clustering e Classification
library(mclust)   # Per l'analisi non supervisionata e classError
library(Rmixmod)  # Per l'apprendimento supervisionato (EDDA)
library(tidyverse)

# 1. Caricamento Dataset
# Utilizziamo stringsAsFactors = TRUE per garantire che l'etichetta (target) 
# sia trattata come una variabile factor, condizione necessaria per i modelli 
# di classificazione.
dati <- read.csv("data/emotional_monitoring_dataset_with_target.csv", stringsAsFactors = TRUE)

# --- SELEZIONE DELLE VARIABILI  ---
# Seguendo l'approccio proposto a lezione, operiamo una selezione delle features 
# per distinguere tra variabili rilevanti, ridondanti e irrilevanti (noisy).

# a) Esclusione variabili IRRILEVANTI (Noisy): 
# AmbientNoiseLevel e LightingLevel presentano una correlazione prossima allo zero 
# con tutte le altre variabili, configurandosi come "rumore" che non aiuta a 
# discernere i gruppi. Anche 'Temperature' è esclusa perché non è influente sullo stato emozionale.

# b) Esclusione variabili RIDONDANTI:
# Dalla matrice di correlazione, variabili come EEG, PupilDiameter e CortisolLevel 
# mostrano rho > 0.85. I loro apporto informativo è 
# già veicolato da altre variabili e la loro inclusione renderebbe il modello 
# troppo complesso.

# NOTA CRITICA: SmileIntensity ha una correlazione di -0.89 con HeartRate. 
# Potrebbe essere considerata ridondante, ma la manteniamo per valutare 
# l'apporto di una feature comportamentale rispetto a quelle puramente fisiologiche.

variabili_da_tenere <- c("HeartRate", "SkinConductance", "SmileIntensity")

# 2. Separazione del Dataset
# Separiamo il vettore y (features) dalle etichette note (knownLabels), 
# seguendo la procedura di "accantonamento momentaneo" delle etichette 
# per la valutazione del classificatore.
data_selected <- dati[, variabili_da_tenere]
Y <- dati$EmotionalState 

# 3. Standardizzazione (Scaling)
# Operazione fondamentale: dato che variabili come il Battito caridaco e la Conduttanza 
# hanno unità di misura e range differenti, la standardizzazione evita che 
# una feature domini sulle altre nella stima della matrice di varianza-covarianza.
data_scaled <- as.data.frame(scale(data_selected))

# 4. Definizione del set di modelli Gaussiani
# Definiamo la lista dei 14 modelli EDDA a proporzioni libere (pk). 
# Questo corrisponde a un campionamento di tipo "mixture sampling" (equal.proportions = FALSE), 
# dove la probabilità di appartenenza a ogni classe viene stimata separatamente.
listmod <- c("Gaussian_pk_L_I","Gaussian_pk_Lk_I","Gaussian_pk_L_B","Gaussian_pk_Lk_B",
             "Gaussian_pk_L_Bk","Gaussian_pk_Lk_Bk","Gaussian_pk_L_C","Gaussian_pk_Lk_C",
             "Gaussian_pk_L_D_Ak_D","Gaussian_pk_Lk_D_Ak_D","Gaussian_pk_L_Dk_A_Dk",
             "Gaussian_pk_Lk_Dk_A_Dk","Gaussian_pk_L_Ck","Gaussian_pk_Lk_Ck")

# ==============================================================================
# PASSO 1: CLUSTERING NON SUPERVISIONATO (MODEL-BASED CLUSTERING)
# ==============================================================================
cat("\n------------------------------------------------\n")
cat(" 1. ANALISI NON SUPERVISIONATA (MCLUST)\n")
cat("------------------------------------------------\n")

# A. Fitting del modello tramite Mclust (Selezione automatica del BIC)
# In questa fase lasciamo che l'algoritmo individui il numero di cluster (G) 
# e la struttura di varianza ottimale basandosi puramente sul BIC.
fit_mclust <- Mclust(data_scaled)


# Il modello selezionato è un VVI (Volume variabile, Shape variabile, Allineati agli assi.) 
# con G=4 componenti. È interessante notare come il BIC suggerisca una 
# partizione in 4 gruppi, a fronte delle 3 classi cliniche note. 
# Questo suggerisce che uno degli stati emozionali potrebbe presentare 
# una sottostruttura interna o che vi sia un gruppo di unità con profili 
# fisiologici distinti non catturati dalle etichette originali.
summary(fit_mclust)

# B. Visualizzazione della Classificazione (Proiezione 2D)
# Osserviamo la partizione a 4 cluster. Noteremo come i dati siano stati 
# raggruppati per omogeneità interna e disomogeneità tra gruppi.
coordProj(data = data_scaled, dimens = c(1, 3), what = "classification", 
          classification = fit_mclust$classification,
          main = "Mclust: Classificazione (G=4, Modello VVI)")

# C. Visualizzazione dell'Incertezza (Uncertainty)
# I "puntoni" indicano le zone dove la probabilità di appartenenza a un cluster 
# non è dominante. Nonostante il BIC preferisca 4 gruppi, l'incertezza ci aiuta a 
# individuare le unità "di confine".
coordProj(data = data_scaled, dimens = c(1, 2), what = "uncertainty", 
          parameters = fit_mclust$parameters, z = fit_mclust$z,
          main = "Mclust: Incertezza (Uncertainty)")

# D. Calcolo del Misclassification Error Rate (MER)
# Confrontiamo i 4 cluster trovati con le 3 etichette reali (Y). 
# Anche se il numero di gruppi differisce, la funzione classError calcola 
# la migliore corrispondenza possibile.
err_unsup <- classError(fit_mclust$classification, Y)

# L'errore del 14.2% (CER o MER) indica che la struttura non supervisionata 
# dei dati riflette comunque con discreta precisione gli stati emozionali 
# clinici, pur con la sovrapposizione identificata.
cat("\n>>> Errore di misclassificazione (Unsupervised):", round(err_unsup$errorRate * 100, 2), "%\n")

# ==============================================================================
# PASSO 2: MODEL SELECTION (EDDA - Learning)
# ==============================================================================
cat("\n------------------------------------------------\n")
cat(" 2. MODEL SELECTION (Confronto 14 Modelli EDDA)\n")
cat("------------------------------------------------\n")

# A. Addestramento e Selezione
# Utilizziamo mixmodLearn per la fase di "learning" o apprendimento del classificatore. 
# A differenza del clustering, qui usiamo le etichette note (knownLabels) per istruire 
# il modello sulla regola di classificazione.
set.seed(100) 


# Confrontiamo 14 modelli gaussiani con proporzioni libere (pk), ovvero in regime 
# di "mixture sampling".
# Scegliamo tra due criteri:
# - BIC: valuta la bontà del fit penalizzando la complessità del modello.
# - CV (Cross-Validation): stima direttamente il Misclassification Error Rate (MER), 
#   ovvero la capacità del modello di classificare unità non usate per il training.
res <- mixmodLearn(data = data_scaled, knownLabels = Y, 
                   models = mixmodGaussianModel(listModels = listmod),
                   criterion = c('CV','BIC'))

# B. Estrazione dei risultati per l'analisi comparativa
# Come visto a lezione, inscatoliamo i risultati in vettori per confrontare 
# graficamente l'andamento dei criteri.
BIC_vals <- rep(NA, length(listmod))
CV_vals  <- rep(NA, length(listmod))

for (i in 1:length(res@models@listModels)){
  # Associamo correttamente il valore del criterio al nome del modello
  ind <- which(res@results[[i]]@model == listmod)
  if(length(ind) > 0) {
    CV_vals[ind]  <- res@results[[i]]@criterionValue[1] # MER stimato tramite CV
    BIC_vals[ind] <- res@results[[i]]@criterionValue[2] # Valore BIC
  }
}

# C. Stampe esplicite e analisi del "Best Model"
cat("\n--- RISULTATI SELEZIONE ---\n")
cat("Miglior BIC:", min(BIC_vals, na.rm=TRUE), "->", listmod[which.min(BIC_vals)], "\n")
cat("Miglior CV (MER minimo):", min(CV_vals, na.rm=TRUE), "->", listmod[which.min(CV_vals)], "\n")

# I risultati mostrano un mismatch tra i criteri di selezione:
# 1. BIC sceglie Gaussian_pk_Lk_Bk (3433.841): modello diagonale con volume e forma variabili.
#    Il BIC privilegia il buon fit del modello alla distribuzione dei dati.
# 2. CV sceglie Gaussian_pk_Lk_I (MER = 0): modello sferico con volumi variabili.
#    La CV minimizza l'errore di misclassificazione (MER), obiettivo primario della 
#    classificazione supervisionata.
# il nostro obiettivo primario è minimizzare l'errore di misclassificazione piuttosto che massimizzare il fit statistico.

# D. Visualizzazione Grafica dei Criteri
# Produciamo un grafico per mostrare la sensibilità dei modelli alla struttura dei dati.
par(mfrow=c(2,1), mar=c(4,4,2,1))

# Grafico BIC: indica il modello che meglio descrive la distribuzione gaussiana
plot(BIC_vals, type='b', col='red', xaxt='n', xlab='', main="Criterio BIC (Fit del Modello)")
axis(1, at=1:14, labels=substr(listmod, 10, 30), las=2, cex.axis=0.6)
points(which.min(BIC_vals), min(BIC_vals, na.rm=T), pch=19, col='black')

# Grafico CV: indica il modello con la miglior capacità previsiva (minor MER)
plot(CV_vals, type='b', col='blue', xaxt='n', xlab='', main="Criterio CV (Capacità di Classificazione)")
axis(1, at=1:14, labels=substr(listmod, 10, 30), las=2, cex.axis=0.6)
points(which.min(CV_vals), min(CV_vals, na.rm=T), pch=19, col='black')
abline(h=0)
par(mfrow=c(1,1))

# ==============================================================================
# PASSO 3: VALIDAZIONE ROBUSTA (Ciclo Train/Test)
# ==============================================================================
cat("\n------------------------------------------------\n")
cat(" 3. VALIDAZIONE ROBUSTA (10000 Iterazioni)\n")
cat("------------------------------------------------\n")

# Come discusso nelle lezioni, la stima del Misclassification Error Rate (MER) 
# tramite un singolo split può essere soggetta a un'elevata variabilità. 
# Procediamo quindi con una procedura iterativa per stabilizzare lo stimatore.

n_iterazioni <- 10000    
n_test <- 200 # Destiniamo il 20% del dataset al Test Set (Holdout set).
acc_manual <- numeric(n_iterazioni) 
log_models <- character(n_iterazioni) 

pb <- txtProgressBar(min = 0, max = n_iterazioni, style = 3)

for(i in 1:n_iterazioni) {
  # A. Suddivisione Casuale (Training vs Test Set)
  # Il Test Set funge da "garanzia finale": sono unità che non partecipano né alla 
  # stima dei parametri né alla selezione del modello.
  test_indices <- sample(1:nrow(data_scaled), size = n_test)
  
  X_train <- data_scaled[-test_indices, ]
  Y_train <- Y[-test_indices]
  X_test  <- data_scaled[test_indices, ]
  Y_test  <- Y[test_indices]
  
  # B. Fase di Learning (Apprendimento)
  # All'interno di ogni iterazione, mixmodLearn seleziona il miglior modello 
  # basandosi sul criterio della Cross-Validation applicata al training set.
  CLASSIF <- mixmodLearn(data = X_train, knownLabels = Y_train,
                         models = mixmodGaussianModel(listModels = listmod))
  
  # Monitoriamo la stabilità della selezione del modello
  log_models[i] <- CLASSIF@bestResult@model
  
  # C. Fase di Prediction (Allocazione del Test Set)
  # Utilizziamo la regola di classificazione appresa per assegnare le nuove unità 
  # alle classi.
  PREDICTION <- mixmodPredict(data = X_test, classificationRule = CLASSIF["bestResult"])
  
  # D. Calcolo Accuratezza (MER)
  # Valutiamo la frequenza relativa di misclassificazione sul test set.
  # Utilizziamo as.integer per confrontare i livelli del factor coerentemente con la partizione.
  accuracy_prof <- mean(as.integer(Y_test) == PREDICTION@partition)
  acc_manual[i] <- accuracy_prof
  
  setTxtProgressBar(pb, i)
}
close(pb)

# --- ANALISI CRITICA DEI RISULTATI ---
mean_acc <- mean(acc_manual)
mean_err <- 1 - mean_acc

cat("\n\n--- REPORT VALIDAZIONE ---\n")
cat("Accuratezza Media:", round(mean_acc * 100, 2), "%\n")
cat("Errore Medio (MER):", round(mean_err * 100, 2), "%\n")

# L'analisi della tabella dei modelli vincitori ci dice se la struttura 
# ottimale è stabile o se varia al mutare del campione.
cat("\nFrequenza Modelli Vincitori:\n")
print(table(log_models))

# OUTPUT: 
#Gaussian_pk_L_I Gaussian_pk_Lk_I 
#              2             9998 

# Analisi delle probabilità posteriori per l'ultimo Test Set
# Anche con MER = 0, le probabilità ci informano sull'incertezza del modello.
cat("\nProbabilità Posteriori (ultime 20 unità del test set):\n")
print(round(PREDICTION@proba[1:20, ], digits=2))

# ==============================================================================
# PASSO 4: VISUALIZZAZIONE DELLE REGIONI DI DECISIONE (BOUNDARY PLOT)
# ==============================================================================
# Il disegno dei confini di classificazione è possibile 
# solo per d=2. Selezioniamo quindi le due variabili fisiologiche più rilevanti 
# (HeartRate e SkinConductance) per proiettare i risultati.

cat("\n------------------------------------------------\n")
cat(" 4. VISUALIZZAZIONE REGIONI (2D)\n")
cat("------------------------------------------------\n")

# 1. Preparazione delle feature per la visualizzazione 2D
X_viz <- data_scaled[, c("HeartRate", "SkinConductance")]

# 2. Creazione della griglia di sfondo (mesh-grid)
# Definiamo un'area che copra l'intero range dei dati standardizzati.
# La griglia ci permette di assegnare ogni "punto del piano" a una classe 
# tramite la regola di classificazione appresa.
prec <- 150
x1_seq <- seq(min(X_viz[,1])-1, max(X_viz[,1])+1, length=prec)
x2_seq <- seq(min(X_viz[,2])-1, max(X_viz[,2])+1, length=prec)
grid_points <- expand.grid(HeartRate = x1_seq, SkinConductance = x2_seq)

# 3. Confronto tra modelli teorici e Modello Vincitore
# Seguendo l'impostazione della prof, confrontiamo la flessibilità dei confini 
# tra modelli con diversi vincoli geometrici:
# - pk_L_C: LDA (Linear Discriminant Analysis) - Produce confini lineari (rette).
# - pk_Lk_C: Modello a volumi variabili (Lk) - Confini traslati ma con pendenza comune.
# - pk_Lk_Ck: QDA (Quadratic Discriminant Analysis) - Confini quadratici (curve).
# - pk_Lk_I: IL VINCITORE - Modello sferico che ha minimizzato il MER nelle 10.000 prove.

par(mfrow=c(2,2), mar=c(4,4,3,1))
pastel <- 0.7
modelli_plot <- c("Gaussian_pk_L_C", "Gaussian_pk_Lk_C", "Gaussian_pk_Lk_Ck", "Gaussian_pk_Lk_I")
titoli <- c("LDA", "Volumi Variabili (Lk_C)", "QDA ", "Lk_I")

for(k in 1:4) {
  # Addestramento del modello sulla proiezione 2D
  mod_2d <- mixmodLearn(X_viz, Y, models = mixmodGaussianModel(listModels = modelli_plot[k]))
  
  # Calcolo delle probabilità posteriori su ogni punto della griglia
  P_grid <- mixmodPredict(grid_points, mod_2d@bestResult)@proba
  
  # Inizializzazione del plot
  plot(X_viz, type='n', xlim=range(x1_seq), ylim=range(x2_seq),
       main=titoli[k], xlab="Std. Heart Rate", ylab="Std. Skin Cond.")
  
  # Colorazione delle regioni di decisione (massima probabilità a posteriori)
  # Utilizziamo colori pastello per visualizzare le aree di influenza delle classi.
  points(grid_points, pch=16, cex=0.5, 
         col=c(rgb(1, pastel, pastel), 
               rgb(pastel, 1, pastel), 
               rgb(pastel, pastel, 1))[max.col(P_grid)])
  
  # Sovrapposizione delle unità reali per valutare visivamente l'accuratezza
  points(X_viz, pch=19, cex=0.8, col=as.numeric(Y) + 1)
  
  # Evidenziamo il miglior modello selezionato dalla validazione robusta
  if(modelli_plot[k] == "Gaussian_pk_Lk_I") 
    
    box()
}

# Aggiunta della legenda finale e ripristino del layout

if(k == 4) {
  legend("topleft", legend = levels(Y), col = c(2,3,4), pch = 19, 
         bg=rgb(1,1,1,0.8), cex=0.7, title="Stati Emotivi")
}
box()


par(mfrow=c(1,1))

cat("\n--- VISUALIZZAZIONE COMPLETATA ---\n")

# ==============================================================================
# PASSO 5: Classification with MDA (mixture discriminant analysis) models
# ==============================================================================

cat("\n------------------------------------------------\n")
cat(" Classification with MDA (mixture discriminant analysis) models\n")
cat("------------------------------------------------\n")

# Ora utilizziamo MclustDA (Mixture Discriminant Analysis).
# A differenza di EDDA (che assumeva 1 singola gaussiana per classe), qui verifichiamo
# se gli stati emotivi sono composti da più sottogruppi (misture).

mod_mda <- MclustDA(data_scaled, Y)

# Visualizziamo i risultati specifici per ogni classe
# L'output rivela una struttura interna molto complessa e affascinante:
# 1. Disengaged: G=3 componenti (Modello VVI - Volume variabile, Shape variabile, Allineati agli assi)
# 2. Engaged:    G=4 componenti (Modello EEI - Volume uguale, Shape uguale, Allineati agli assi)
# 3. Partially:  G=4 componenti (Modello EEI - Volume uguale, Shape uguale, Allineati agli assi)

print(mod_mda$models) 


# L'analisi MDA ha svelato la reale natura dei dati: ogni classe non è un "blocco unico",
# ma una mistura di più stati fisiologici distinti (3 o 4 sottogruppi per emozione).

# INTERPRETAZIONE:
# Nel Passo 1, Mclust aveva trovato G=4 cluster totali invece dei 3 attesi.
# Ora sappiamo il perché: la densità dei dati è altamente "multimodale". 
# L'algoritmo non supervisionato (Passo 1) cercava di raggruppare questi 
# 11 sottogruppi totali (3+4+4) in 4 macro-blocchi di densità.

# Nonostante questa complessità interna, il modello EDDA (Passo 2) raggiungeva 
# comunque un MER=0. Ciò significa che, sebbene ogni classe sia frammentata al suo interno, 
# i tre "arcipelaghi" (Disengaged, Engaged, Partially) sono tra loro ben distanti 
# e separabili nello spazio delle feature selezionate.
 

# 3.REGRESSION --------------------------------------------------------------

library(flexmix)

# il Cortisolo dipende dalla frequenza cardiaca e dall'attività fisica,la probabilità di trovarsi in un regime di stress o rilassatezza dipenderà dallo stato emotivo

formula_reg <- CortisolLevel ~ HeartRate + ActivityLevel + EEG
concomitante <- FLXPmultinom(~ EmotionalState) 

set.seed(123) # Per riproducibilità

# Testiamo da 1 a 3 componenti (k)
model_selection <- stepFlexmix(formula_reg, 
                               data = emotional_monitoring, 
                               k = 1:3, 
                               concomitant = concomitante,
                               nrep = 5, 
                               verbose = TRUE)

# Visualizzazione della selezione del modello tramite BIC
plot(model_selection)
# Il punto di minimo nel BIC indica il numero ottimale di "regimi" o esperti.
best_model <- getModel(model_selection, "BIC")
summary(best_model)

# Coefficienti delle regressioni per ogni gruppo
parameters(best_model)

# Analisi della Gating Network (Concomitanti)
# Questo ci dice come lo EmotionalState sposta l'individuo da un regime di cortisolo all'altro
summary(refit(best_model))

# Aggiungiamo le probabilità di cluster al dataset originale
emotional_monitoring$Cluster <- clusters(best_model)

ggplot(emotional_monitoring, aes(x = HeartRate, y = CortisolLevel, color = as.factor(Cluster))) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm") +
  theme_minimal() +
  labs(title = "Mixture of Experts: Regimi di Cortisolo",
       subtitle = "Le rette diverse indicano diverse reattività fisiologiche",
       color = "Expert Group")
