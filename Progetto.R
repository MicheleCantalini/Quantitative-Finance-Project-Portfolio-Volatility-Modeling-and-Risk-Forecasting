
install.packages("GGally")

library(quantmod)
library(ggplot2) #per i grafici
library(tidyverse)
library(dplyr)
library(readxl)
library(rugarch) #per i GARCH UNIVARIATI
library(urca)
library(tseries)
library(vrtest)
library(moments)
library(knitr)
library(reshape2) #per manipolare i dati per i grafici
library(rmgarch) #per i GARCH MULTIVARIATI
library(copula) #per l'analisi delle copule
library(gridExtra) # per affiancare i grafici, se installato. Altrimenti plotta in sequenza.
library(knitr) # per tabelle ordinate
library(viridis)
library(plotly)
library(lattice) #per il grafico 3D delle copule
library(GGally) #per la matrice di dipendenza

setwd("C:\\Users\\canta\\Desktop\\Progetto corretto")
dir()

# Estrazione dati da Yahoo Finance per quei tickers (si può skippare dopo averla inizializzata la prima volta in assoluto)
s = read.table("FTSE_MIB_tickers.txt");
tickers =c(s$V1 )  
for (i in 1:length(tickers))
{ 
  q = getSymbols(tickers[i], env = NULL, from = "2009-01-01", to = "2025-11-10", periodicity = "daily", src = "yahoo")
  print(tickers[i])
  head(q)
  write.zoo(q, paste(tickers[i],".csv", sep=""), sep = ",")
}

# Estrazione casuale dei tre numeri come indicato nelle istruzioni
set.seed(0356125)
idx = sample(1:40,3)
#Di seguito è riportata l'indicizzazione corretta per la completezza temporale dei titoli estratti precedentemnte
newidx = num(c(30,17,31))



# Selezionnum()# Selezione da file excel (29, 16, 26) -> cambiati in 30, 17, 31 in quanto presentano osservazioni disponibili dal 2009
Exc = read_xlsx("FTSE_MIB.xlsx")
labels = matrix(               #Creo una matrice in cui ci sono sia i nomi dei titoli che i tickers
  data = c(Exc$Titolo[newidx]),
  nrow = 1,
  ncol = 3,
  byrow= TRUE,
  dimnames = list(
    c("Titolo"),
    Exc$Ticker[newidx]
  )
)

# Importo le serie storiche dei tre titoli:
colnames(labels)      # Estraggo direttamente dalla Console i nomi dei file csv che mi servono
tkrs = c("PRY.MI.csv","G.MI.csv", "REC.MI.csv")
ts = lapply(tkrs, read.csv) 


ts = data.frame(ts)   # Converto il formato del dato da lista a data frame in quanto posso utilizzarvi il pacchetto dplyr
head(ts)              # Così ottengo una visione dei primi 6 valori di ciascuna colonna. Andrò a selezionare la colonna Index insieme ai prezzi di chiusura di ogni titolo.
ts = dplyr::select(ts, c(1,5,12,19)) 
log_price = list()
for (i in 1:4){
  if (i == 1) {
    log_price[[i]]=ts[[i]]
  } else {
    log_price[[i]] = log(ts[[i]]) 
  }
}  
log_price = as.data.frame(log_price)
log_y = list()
dates = (log_price[[1]])  #Selezionandolo attraverso le doppie parantesi quadre genero un vettore e non un data frame
dates = list(dates[-1])
for (i in 1:4){
  if (i == 1) {
    log_y[[i]]=dates
  } else {
    log_y[[i]] = 100*diff(log_price[[i]]) 
  }
} 
log_y = as.data.frame(log_y)
colnames(log_y) = c("Data", "PRY.MI.Close", "G.MI.Close", "REC.MI.Close")

# Verifica plot
plot(log_y[[2]], ylab="Value", main="PRY Logarithmic One-Period Returns", type ="l", col="cornflowerblue")

# Plottiamo anche la densitá spettrale
windows(width = 12, height = 7) 
par(mfrow = c(1, 2))
spec = spectrum(log_y[[2]],method = "pgram", col="darkgreen", 
                spans = c(9, 9),log = "no", #uso spans = c(9, 9) per renderla più consistente rispetto a prima che avevamo usato c(3, 3)  
                main = "Spectral density of PRY log-returns")

# Metodo Parametrico (Autoregressive Spectrum)
# Questo metodo è intrinsecamente perfetto per testare il White Noise
spec_ar = spectrum(log_y[[2]], method = "ar", 
                   col="blue", 
                   main = "AR Spectral Density",
                   sub = "Parametric estimation")
par(mfrow = c(1, 1))
#"La stima parametrica AR della densità spettrale (Figura 2) mostra una leggera pendenza positiva verso le alte frequenze. Sebbene la serie sia stazionaria, questa dinamica suggerisce che i rendimenti non siano un puro White Noise (MDS)"

# ANALISI DENSITÀ SPETTRALE DI yt^2

# Creiamo la serie dei rendimenti al quadrato
y_sq = log_y[[2]]^2

# Apriamo una nuova finestra per il confronto
windows(width = 12, height = 7)
par(mfrow = c(1, 2))

# 1. Periodogramma Smussato di yt^2
spectrum(y_sq, method = "pgram", spans = c(9, 9), 
         col = "darkred", log = "no", 
         main = "Spectral Density of yt^2 (Smoothed)",
         xlab = "Frequency", ylab = "Density (Variance)")

# 2. Stima AR di yt^2
spectrum(y_sq, method = "ar", 
         col = "orange", lwd = 2,
         main = "AR Spectral Density of yt^2",
         xlab = "Frequency", ylab = "Density (Variance)")

# COMMENTO RISULTATI yt^2 
# A differenza di yt, la densità spettrale dei rendimenti al quadrato (yt^2)
# presenta un picco massiccio alle basse frequenze
# questo "fatto stilizzato" è la prova del volatility clustering 
# la varianza non è costante, ma presenta una forte persistenza temporale 
# Questo risultato giustifica empiricamente l'abbandono dell'ipotesi di 
# omoschedasticità a favore di modelli a eteroschedasticità condizionata 
# (GARCH/EGARCH) per modellare correttamente la dinamica del rischio.

# ==============================================================================
# Punto (1.1) - ANALISI DELLA STAZIONARIETÀ E TEST DI MARTINGALA
# ==============================================================================

# TEST ADF (Augmented Dickey-Fuller)
# Verifichiamo prima la non-stazionarietà dei prezzi logaritmici e poi la stazionarietà dei rendimenti.

# Test sui prezzi logaritmici (p_t)
# Usiamo ur.df del pacchetto 'urca' per un'analisi più rigorosa con trend e costante
adf_price = ur.df(log_price[[2]], type = "trend", lags = 1)
summary(adf_price) # Ci aspettiamo di NON rifiutare H0 (p_t è non stazionario)

# Test sui rendimenti (y_t)
# Se i rendimenti sono stazionari, allora p_t è integrato di ordine 1 (I(1))
adf_test_PRY.MI = ur.df(log_y[[2]], type = "drift", lags = 1)
summary(adf_test_PRY.MI) # Ci aspettiamo di rifiutare H0 (y_t è stazionario)

# COCHRANE VARIANCE RATIO TEST
# Obiettivo: Verificare se p_t è una Martingala (MDS).
# H0: V(k) = 1 (Il processo è un MDS)

# Funzione per il calcolo del Variance Ratio (V_k)
cochrane_vr <- function(dy) {
  dy <- as.numeric(dy)
  n <- length(dy)
  # DISCUSSIONE SCELTA K (Richiesta Assignment):
  # Il parametro di troncamento k è scelto secondo la regola empirica floor(n^(1/3))
  # per bilanciare la cattura della dinamica di lungo periodo e la precisione della stima.
  maxK <- floor(n^(1/3)) 
  
  acov <- acf(dy, type = "covariance", lag.max = maxK, plot = FALSE)$acf
  g0 <- acov[1] # Varianza (gamma 0)
  
  Kvec <- 2:maxK
  vVarRatio <- numeric(length(Kvec))
  
  for (i in seq_along(Kvec)) {
    k <- Kvec[i]
    gamma_j <- acov[2:k] 
    j_seq <- 1:(k - 1)
    wj <- (k - j_seq) / k # Pesi di Bartlett
    vVarRatio[i] <- 1 + 2 * sum(wj * gamma_j) / g0
  }
  list(k = Kvec, vr = vVarRatio)
}

# Funzione per l'inferenza robusta all'eteroschedasticità (Hetero-robust Z-stat)
vr_test_hetero <- function(dy, vr, kvalues) {
  dy <- as.numeric(dy)
  n <- length(dy)
  mu <- mean(dy)
  den <- sum((dy - mu)^2)^2 
  maxK <- max(kvalues)
  gamma2 <- numeric(maxK - 1)
  
  for (j in 1:(maxK - 1)) {
    tmp <- (dy[(j + 1):n] - mu)^2 * (dy[1:(n - j)] - mu)^2
    gamma2[j] <- n * sum(tmp) / den 
  }
  
  stat <- numeric(length(kvalues))
  pvalue <- numeric(length(kvalues))
  
  for (i in seq_along(kvalues)) {
    k <- kvalues[i]
    j_seq <- 1:(k - 1)
    weights <- ((k - j_seq) / k)^2 
    theta_k <- 4 * sum(weights * gamma2[j_seq])
    se_vk <- sqrt(theta_k) / sqrt(n) # Standard Error scalato
    stat[i] <- (vr[i] - 1) / se_vk
    pvalue[i] <- 2 * (1 - pnorm(abs(stat[i])))
  }
  list(k = kvalues, stat = stat, p.value = pvalue, se = abs((vr-1)/stat))
}

# Esecuzione e calcolo risultati
res <- cochrane_vr(log_y[[2]])
kvalues = res$k
test_res = vr_test_hetero(log_y[[2]], res$vr, kvalues)

# Calcolo delle bande di confidenza al 95%
se_vk = test_res$se
lower_ci = 1 - 1.96 * se_vk
upper_ci = 1 + 1.96 * se_vk

# VISUALIZZAZIONE RISULTATI VR
windows(width = 12, height = 7)
par(mfrow=c(1,2))

# Plot 1: Variance Ratio con Bande di Confidenza
plot(res$k, res$vr, type = "b", pch = 19, lwd = 2, col = "blue",
     ylim = c(min(lower_ci, 0.8), max(upper_ci, 1.2)),
     xlab = "Lag (k)", ylab = "Variance Ratio V(k)",
     main = "Cochrane Variance Ratio (PRY)")
abline(h = 1, col = "red", lty = 1, lwd = 2) # Linea H0
lines(res$k, lower_ci, col = "red", lty = 2) # Banda inf
lines(res$k, upper_ci, col = "red", lty = 2) # Banda sup
legend("topright", legend=c("V(k) stimato", "H0: MDS (V=1)", "Bande 95%"),
       col=c("blue", "red", "red"), lty=c(1,1,2), pch=c(19,NA,NA), bty="n")

# Plot 2: P-values per ogni lag k
plot(test_res$k, test_res$p.value, type = "p", pch = 8, col = "darkred", 
     ylim = c(0, 1), xlab = "Lag (k)", ylab = "P-value", main = "P-values del Test VR")
abline(h = 0.05, col = "blue", lty = 2) 

# TABELLA RIASSUNTIVA
results_test_VR <- data.frame(
  Lag = test_res$k,
  VR = round(res$vr, 4),
  Z_Stat = round(test_res$stat, 4),
  P_Value = round(test_res$p.value, 4)
)
print(results_test_VR)

# CONCLUSIONE MDS: 
# Poiché i P-value sono sistematicamente inferiori a 0.05 e il rapporto di varianza 
# si discosta significativamente dall'unità (uscendo dalle bande di confidenza), 
# rifiutiamo l'ipotesi nulla: i rendimenti di Prysmian non seguono un processo MDS.

# DIAGNOSTICA AUTOCORRELAZIONE (ACF/PACF)
# Conferma grafica dell'assenza di memoria lineare (ma presenza di dipendenza non lineare)
par(mfrow=c(1,2))
ACF_PRY = acf(log_y[[2]], lag.max = 15, plot = TRUE, main = "ACF di Prysmian")
pacf(log_y[[2]], lag.max = 15, plot = TRUE, main = "PACF di Prysmian")

# Test formale di Ljung-Box sui residui
Box.test(log_y[[2]], lag = 10, type = "Ljung-Box")
# Il fatto che il Lag 1 sia significativo spiega perché il Variance Ratio $V(2)$ sia 0.94 (minore di 1) e perché la densità spettrale di $y_t$ che abbiamo visto prima avesse quella pendenza crescente invece di essere piatta.

# Punto (1.3)
#stimare un modello di heteroschedasticità condizionata per prevedere i rendimenti e la volatilità della serie selezionata:
#y_t = mu_t|t-1 + sqrt(ht)*eps_t
# Stare attenti a: media condizionata, distribuzione del termine di errore, specificazione di h_t 
# tramite modello GARCH(p,q), GJR-GARCH(p,q) ed EGARCH(r,s). Confrontare le specificazioni in termini
# di bontá di adattamento, indicando quale sia la specificazione preferita ed i criteri adottati per
# la sua selezione; commentare i risultati anche con riferimento alla significativitá dell'effetto leverage
# Infine, confrontare previsioni di volatilitá h tilde dai diversi modelli alla fine del campione
# per 1<=l<=15

# Creo una lista per ordinare i 6 modelli

specs = list()

#1° GARCH(1,1)
specs$GARCH_Norm = ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)), 
                              mean.model = list(armaOrder = c(0, 1), include.mean = TRUE), 
                              distribution.model = "norm")
#2° t-GARCH(1,1) 
specs$GARCH_Std = ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)), 
                             mean.model = list(armaOrder = c(0, 1), include.mean = TRUE), 
                             distribution.model = "std")
#3° GJR-GARCH (1,1) 
specs$GJR_Norm = ugarchspec(variance.model = list(model = "gjrGARCH", garchOrder = c(1, 1)),
                            mean.model = list(armaOrder = c(0, 1), include.mean = TRUE),
                            distribution.model = "norm")
#4° t-GJR-GARCH (1,1) 
specs$GJR_Std = ugarchspec(variance.model = list(model = "gjrGARCH", garchOrder = c(1, 1)),
                           mean.model = list(armaOrder = c(0, 1), include.mean = TRUE),
                           distribution.model = "std")
#5° EGARCH (1,1) 
specs$EGARCH_Norm = ugarchspec(variance.model = list(model = "eGARCH", garchOrder = c(1, 1)),
                               mean.model = list(armaOrder = c(0, 1), include.mean = TRUE),
                               distribution.model = "norm")
#6° t-EGARCH(1,1) 
specs$EGARCH_Std = ugarchspec(variance.model = list(model = "eGARCH", garchOrder = c(1, 1)),
                              mean.model = list(armaOrder = c(0, 1), include.mean = TRUE),
                              distribution.model = "std")

#4. STIMA DEI MODELLI E CONFRONTO

fits = list()
GARCH_fittati = data.frame(Model = character(), AIC = numeric(), BIC = numeric(), stringsAsFactors = FALSE)

# Da qui in poi inizia la stima dei modelli

for (name in names(specs)){
  cat(paste("Stimando", name, "... "))
  
  # Il key argument 'solnp' è cruciale per evitare fallimenti con EGARCH
  fit_tmp =  ugarchfit(spec = specs[[name]], data = log_y[[2]], solver = 'solnp', solver.control = list(trace=0))
  # salviamo se ha avuto una convergenza
  if (!is.null(fit_tmp) && convergence(fit_tmp) == 0) {
    fits[[name]] = fit_tmp
    info = infocriteria(fit_tmp)
    GARCH_fittati = rbind(GARCH_fittati,
                          data.frame(Model = name, AIC = info[1], BIC = info[2]))
    cat("OK\n")
  } else {
    cat("FALLITO \n")
  }
}

# AGGIUNGERE ANALISI LEVERAGE
# Testare Ljung Box residui standardizzati t-GARCH(1,1) t-GJR e t-eGARCH e specifiche normali
# Vedere risultati
# Confronto BIC (consigliato dal prof)
# Sulla base del lijung box, applicato ai residui standardizzati e ai 
#quadrati dei residui, che ha scartato l'ipotesi di incorrelazione dei residui abbiamo 
#scartato il MA(1) con distirbi GARCH (1,1)

# Abbiamo preventivamente stimato tutti i modelli possibili. Adesso ci interessa capire quale sia
# il più adatto fra questi a modellare i rendimenti di PRY.
# Innanzitutto, abbiamo escluso un modello ARCH per la volatilitá condizionata in quanto la matrice
# hessiana diventa quasi singolare e l'ottimizzatore non riconosce il massimo raggiunto come locale
# o globale. L'ARCH non cattura bene l'eteroschedasticità e siamo costretti a virare su un GARCH(1,1).

MyARCH1.spec = ugarchspec(variance.model = list(garchOrder = c(1,0)), mean.model = list(armaOrder = c(0,1)))
MyARCH1.fit = ugarchfit(spec = MyARCH1.spec, data = log_y[[2]], solver.control = list(trace = 1))

# A questo punto non rimane che condurre una prima scrematura fra i modelli della famiglia GARCH.
# Nonostante nell'econometria finanziaria si utilizzi il t-GARCH(1,1) come benchmark, testiamo sia 
# il modello con errori normali che con errori t.
# Il fondamento teorico che utilizzeremo per convalidare le nostre ipotesi è il test JB applicato
# sui residui standardizzati del modello MA(1)-GARCH(1,1).

residui_stand_GN = residuals(fits$GARCH_Norm, standardize = TRUE)
jarque.bera.test(residui_stand_GN)  # p-value bassissimo; rifiutiamo fortemente H0 cioè che i residui siano normali

provaGARCH = ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                        mean.model = list(armaOrder = c(0, 0), include.mean = TRUE),
                        distribution.model = "std")
fitGARCHprova = ugarchfit(spec = provaGARCH, data = log_y[[2]], solver.control = list(trace = 1))
fitGARCHprova

# La non ottimalitá della distribuzione normale gaussiana per modellare gli errori può desumersi 
# anche da questo grafico:

t_GARCH_res_std = residuals(fits$GARCH_Std, standardize = TRUE)
gdl_t = fits$GARCH_Std@fit$coef["shape"]    # gradi di libertá allocati in "shape" modello t-GARCH(1,1)
dstd_t = function (x,df){  # Sto standardizzando la t-student!!!
  k = sqrt(df/(df-2))
  dt(x * k, df=df)* k
}
t_GARCH_res_std = as.data.frame(t_GARCH_res_std)

ggplot(t_GARCH_res_std, aes(x = V1))+
  geom_histogram(aes(y=..density..),binwidth=0.05, color = "grey", fill = "skyblue", alpha = 0.6)+
  geom_density(aes(color ="Empirical density"), size = 0.9, )+
  stat_function(aes(color = "Gaussian density"),fun = dnorm, 
                args = list(mean = 0, sd = 1),
                size = 0.6,
                linetype = "dashed")+
  stat_function(aes(color="Student-t density (df = 7.1)"), fun = dstd_t, args = list(df=gdl_t), size = 1)+
  labs(title = "Histogram of standardized GARCH(1,1) residuals: \n Student-t vs Normal fit", x = "Standardized residuals", y = "Density")

# A questo punto viriamo su una distribuzione t-Student in accordo anche al fatto stilizzato
# che vuole si consideri la leptocurtosi delle distribuzioni dei (log)rendimenti degli assets 
# finanziari.
# Stavolta testiamo se un t-GARCH(1,1) sia adeguato. Il test avviene in due steps:
# 1) Utilizziamo Ljung-Box sui residui standardizzati (ma qui c'è comunque il problema che
# asintoticamente la statistica LB non segue alcuna distribuzione standard)
# 2) In accordo al punto precedente, procediamo con una diagnosi grafica attraverso il QQ-Plot
# per accertare che il modello catturi anche l'eteroschedasticitá residua dovuta all'effetto leverage.

fits$GARCH_Std # Se si lancia questo comando si può vedere già da qui il Weighted Ljung-Box Test eseguito.
fits$GJR_Std
fits$EGARCH_Std
Box.test(t_GARCH_res_std^2, lag = 14, type=c("Ljung-Box"), fitdf=3) # Rifiutiamo la nulla!

windows()
par(mfrow=c(3,1))
plot(fits$GARCH_Std, which = 9) # t-GARCH(1,1)
plot(fits$GJR_Std, which = 9) # t-GJR-GARCH(1,1)
plot(fits$EGARCH_Std, which = 9) # eGARCH(1,1). Purtroppo non si possono sovrascrivere i titoli.

# Da un'occhiata ai grafici si nota come l'eGARCH sia quello in cui il comportamento della distribuzione 
# sulle code sia il più aderente alla retta plottata. La coda alta (quella di destra) presenta maggior
# concentrazione all'inizo. La coda bassa (sinistra) quantili che si allontanano gradualmente dalla retta
# senza che vi sia una sorta di salto come in quella del GARCH(1,1).
# A noi pare che il modello catturi meglio l'eteroschedasticitá residua considerando che
# i valori del test Weighted Ljung-Box Test sui residui standardizzati al quadrato.

# Ordiniamo i modelli in base al BIC ( Bayesian information criterion)
# Utilizziamo il Bic perchè penalizza i modelli troppo complessi

GARCH_fittati = GARCH_fittati[order(GARCH_fittati$BIC), ]
print ("--- Model Comparison: Ranking by Increasing BIC ---")
kable(GARCH_fittati, caption = "The first model in the list represents the best-fitting specification")


# Analisi Leverage
best_model = GARCH_fittati$Model[1]
best_fit = fits[[best_model]]

best_fit_nostro = fits$EGARCH_Std
coefs = coef(best_fit_nostro)
mat_coefs = best_fit@fit$matcoef

cat("\n--- ANALISI EFFETTO LEVERAGE ---")

# Controllare file matlab per trovare similaritá
if (grepl("GJR", best_model)) {
  gamma_val = coefs ["gamma1"]
  p_val = mat_coefs["gamma1", "Pr(>|t|)"]
  cat(paste("Gamma1 (GJR):", round(gamma_val, 4), "| P-value:", round(p_val, 4), "\n"))
  
  if (p_val < 0.05 && gamma_val > 0) {
    cat("RISULTATO: Effetto leverage significativo \n")
  }
  else cat("RISULTATO: Nessun effetto leverage significativo \n")
  
} else if (grepl("EGARCH", best_model)){
  lev_coef = coefs["alpha1"]
  p_val = mat_coefs ["alpha1", "Pr(>|t|)"]
  cat(paste("Alpha1 (EGARCH):", round(lev_coef, 4), "| P-value:", round(p_val, 4), "\n"))
  
  if (p_val < 0.05) {
    cat("RISULTATO: Asimmetria (leverage) significativa presente \n")
    
  } else cat("RISULTATO: Asimmetria non significativa \n")
} else {
  cat("Il modello è simmetrico (GARCH Standard) \n")
}

# DIAGNOSTICA
windows(width=10, height=8)
par(mfrow = c(2,2))
plot(best_fit, which=8)
plot(best_fit, which=9)
plot(best_fit, which=10)
plot(best_fit, which=11)
mtext(paste("Diagnostica:", best_model), side = 3, line = 2, outer = TRUE)

# PREVISIONE A 15 GIORNI
forecast_horizon = 15
sigma_forecasts = data.frame(Horizon = 1:forecast_horizon)

cat("\n ---Calcolo previsioni---\n")
for(name in names(fits)){
  forc = ugarchforecast(fits[[name]], n.ahead = forecast_horizon)
  sigma_forecasts[[name]] = as.numeric(sigma(forc))
}

print(head(sigma_forecasts))

sigma_long = melt(sigma_forecasts, id.vars = "Horizon", variable.name = "Model", value.name = "Volatility")

windows()
ggplot(sigma_long, aes(x = Horizon, y = Volatility, color = Model, group = Model)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  theme_minimal() +
  labs (title = "Volatility forecast comparison (15-day horizon) ", y = "Conditional volatility", x = "Forecast Horizon (Days)") +
  theme(legend.position = "bottom")

# ==============================================================================
# PUNTO 2: ANALISI MULTIVARIATA
# ==============================================================================
# Obiettivo: Studiare la struttura di dipendenza e la dinamica delle 
# correlazioni tra i tre titoli (Prysmian, Generali, Recordati) [cite: 27-30].


# Preparazione Dati
dati_completi = (log_y[, 1:4])
vett_time = as.Date(dati_completi[, 1])
multivar_data = dati_completi[, 2:4]
assets_names = colnames(multivar_data)
Y_mat = as.matrix(multivar_data)
T_obs = nrow(Y_mat)
N_assets = ncol(Y_mat)

# ------------------------------------------------------------------------------
# 2a.i - RISK METRICS (EWMA)
# ------------------------------------------------------------------------------
# In questa sede si applica il decadimento esponenziale con costante alpha = 0.06
# (lambda = 0.94) come richiesto dalla traccia.

sigma_rm = matrix(NA, nrow = T_obs, ncol = N_assets)
rho_rm = array(NA, dim = c(T_obs, N_assets, N_assets))
alpha_rm = 0.06 
lambda_rm = 1 - alpha_rm 
H_current = cov(Y_mat)

for (t in 1:T_obs) {
  sigma_rm[t,] = sqrt(diag(H_current))
  D_inv = diag(1/sigma_rm[t, ])
  rho_rm[t, , ] = D_inv %*% H_current %*% D_inv
  y_vec = matrix(Y_mat[t, ], ncol = 1)
  H_current = lambda_rm * H_current + alpha_rm * (y_vec %*% t(y_vec))
}

# ==============================================================================
# 2a - ANALISI MULTIVARIATA: RISKMETRICS vs DCC-GARCH
# ==============================================================================
# In questa sezione confrontiamo la matrice di covarianza condizionata H_t 
# stimata tramite RiskMetrics e DCC-GARCH[cite: 28, 29, 30].

# Preparazione matriciale dei dati
multivar_data = log_y[, 2:4] # PRY, G, REC
assets_names = colnames(multivar_data)
Y_mat = as.matrix(multivar_data)
T_obs = nrow(Y_mat)
N_assets = ncol(Y_mat)

# ------------------------------------------------------------------------------
# 2a.i - RISKMETRICS (EWMA)
# ------------------------------------------------------------------------------
# Come richiesto dall'assignment, usiamo la costante di livellamento alpha = 0.06
# (corrispondente a lambda = 0.94 per il decadimento del passato) [cite: 29].

sigma_rm = matrix(NA, nrow = T_obs, ncol = N_assets)
rho_rm = array(NA, dim = c(T_obs, N_assets, N_assets))
alpha_rm = 0.06 
lambda_rm = 1 - alpha_rm 
H_current = cov(Y_mat) # Inizializzazione con covarianza campionaria

for (t in 1:T_obs) {
  sigma_rm[t,] = sqrt(diag(H_current))
  D_inv = diag(1/sigma_rm[t, ])
  rho_rm[t, , ] = D_inv %*% H_current %*% D_inv
  y_vec = matrix(Y_mat[t, ], ncol = 1)
  # Equazione ricorsiva RiskMetrics [cite: 329]
  H_current = lambda_rm * H_current + alpha_rm * (y_vec %*% t(y_vec))
}

# ------------------------------------------------------------------------------
# 2a.ii - DCC-GARCH (Engle, 2002)
# ------------------------------------------------------------------------------
# RISPOSTA AL PROF: Estrazione dei parametri stimati per la dinamica DCC[cite: 330, 362].

# Utilizziamo il modello eGARCH-t per le marginali come stabilito nel punto 1.3.
uspec = ugarchspec(variance.model = list(model="eGARCH", garchOrder = c(1, 1)), 
                   mean.model = list(armaOrder = c(0, 1), include.mean = TRUE), 
                   distribution.model = "std")

multispec = multispec(replicate(N_assets, uspec))
dccspec = dccspec(uspec = multispec, dccOrder = c(1, 1), distribution = "mvt")
dccfit = dccfit(dccspec, data = multivar_data, solver = "solnp")

# --- OUTPUT RISULTATI NUMERICI (Richiesto dal Professore) ---
# Estraiamo i coefficienti dcca1 (reattività) e dccb1 (persistenza)
cat("\n--- RESULTS DCC (Engle, 2002) ---\n")
dcc_matcoef = dccfit@mfit$matcoef
dcc_params = dcc_matcoef[grep("dcc", rownames(dcc_matcoef)), ]
print(kable(dcc_params, caption = "DCC model parameter estimates"))

# Estrazione serie storiche di volatilità e correlazioni
sigma_dcc = sigma(dccfit)
cor_dcc = rcor(dccfit)

# ------------------------------------------------------------------------------
# VISUALIZZAZIONE E CONFRONTO
# ------------------------------------------------------------------------------

# Grafico 1: Confronto Volatilità Condizionata (Asset: PRY)
df_vol = data.frame(Time = vett_time, RiskMetrics = sigma_rm[,1], DCC = as.numeric(sigma_dcc[,1]))
df_vol_long = melt(df_vol, id.vars="Time", variable.name = "Modello", value.name="Volatilità")

windows(width = 12, height = 6)
print(ggplot(df_vol_long, aes(x = Time, y = Volatilità, color = Modello)) +
        geom_line(linewidth = 0.8) + theme_minimal() +
        labs(title = paste("Conditional Volatility Comparison:", assets_names[1]),
             subtitle = "RiskMetrics vs DCC-GARCH", y = "Sigma", x = "Period"))

# Grafico 2: Dinamica delle Correlazioni Condizionate (Tutte le coppie)
pairs = combn(N_assets, 2, simplify = FALSE)
plot_data_list = list()

for(p in pairs) {
  i = p[1]; j = p[2]
  plot_data_list[[length(plot_data_list)+1]] = data.frame(
    Time = vett_time,
    Coppia = paste(assets_names[i], "vs", assets_names[j]),
    RiskMetrics = rho_rm[, i, j],
    DCC = as.numeric(cor_dcc[i, j, ])
  )
}

df_all_corr = do.call(rbind, plot_data_list)
df_cor_long = melt(df_all_corr, id.vars = c("Time", "Coppia"), variable.name = "Model", value.name = "Correlazione")

windows(width = 12, height = 8)
print(ggplot(df_cor_long, aes(x = Time, y = Correlazione, color = Model)) +
        geom_line(linewidth = 0.6) + facet_wrap(~ Coppia, ncol = 1, scales = "free_y") +
        theme_minimal() + labs(title = "Dynamic Conditional Correlation",
                               subtitle = "RiskMetrics vs DCC-GARCH ", y = "Rho", x = "Period"))

# =============================================================================
# 2b. ANALISI DELLE COPULE
# =============================================================================
# Sostituiamo il grafico 3D statico con una Matrice di Dipendenza (Pairs Plot)
# e un Cubo Interattivo per una chiarezza totale.

# 1. TRASFORMAZIONE PIT (Probability Integral Transform)
mU <- matrix(0, nrow = T_obs, ncol = N_assets)
colnames(mU) <- c("Prysmian", "Generali", "Recordati")

for (i in 1:N_assets) {
  fit_temp <- ugarchfit(uspec, multivar_data[, i], solver = "solnp")
  vDoF_i <- coef(fit_temp)["shape"]
  res_std <- as.numeric(residuals(fit_temp, standardize = TRUE))
  mU[, i] <- pt(res_std, df = vDoF_i) 
}

# 2. CICLO PER I 3 GRAFICI 3D INTERATTIVI (Uno per finestra/tab)
pairs_idx = list(c(1,2), c(1,3), c(2,3)) 
results_copula_final <- data.frame()

for (p in pairs_idx) {
  i <- p[1]; j <- p[2]
  name1 <- colnames(mU)[i]; name2 <- colnames(mU)[j]
  
  # Stima Copula t
  fit_t <- fitCopula(tCopula(dim = 2, dispstr = "un"), data = mU[, c(i, j)], method = "ml")
  rho <- coef(fit_t)["rho.1"]; nu <- coef(fit_t)["df"]
  lambda <- 2 * pt(-sqrt((nu + 1) * (1 - rho) / (1 + rho)), df = nu + 1)
  
  # Preparazione griglia densità teorica
  grid_seq <- seq(0.01, 0.99, length.out = 100)
  grid_mesh <- as.matrix(expand.grid(grid_seq, grid_seq))
  z_mat <- matrix(dCopula(grid_mesh, fit_t@copula), nrow = 100)
  
  # Creazione Grafico Plotly 3D
  fig <- plot_ly(x = ~grid_seq, y = ~grid_seq, z = ~z_mat) %>% 
    add_surface(colorscale = 'Viridis',
                contours = list(z = list(show=TRUE, usecolormap=TRUE, project=list(z=TRUE)))) %>%
    layout(title = paste("Theoretical t-Copula density:", name1, "vs", name2, 
                         "<br><sup>Lambda:", round(lambda, 4), " | Rho:", round(rho, 4), "</sup>"),
           scene = list(xaxis = list(title = paste("U(", name1, ")")),
                        yaxis = list(title = paste("U(", name2, ")")),
                        zaxis = list(title = "Density")))
  
  # Visualizzazione: ogni chiamata print(fig) apre un nuovo grafico nel Viewer/Browser
  print(fig)
  
  results_copula_final <- rbind(results_copula_final, 
                                data.frame(Coppia = paste(name1, "-", name2),
                                           Rho = round(rho, 4), Nu = round(nu, 2), Lambda = round(lambda, 4)))
}

# 3. STRUTTURA DI DIPENDENZA GLOBALE
# Sostituiamo il cubo 3D con la Matrice di Scatterplot (Pairs Plot)
# per una comprensione immediata della dipendenza di coda.
tryCatch({windows(width = 12, height = 10)}, error = function(e) dev.new())
p_global <- ggpairs(as.data.frame(mU),
                    title = "Global Dependence Structure (Empirical Copula Matrix)",
                    lower = list(continuous = wrap("points", alpha = 0.3, size=0.5, color="darkblue")),
                    diag = list(continuous = wrap("densityDiag", fill="steelblue", alpha=0.5)),
                    upper = list(continuous = wrap("cor", size=5, color="black"))) +
  theme_minimal()

print(p_global)

# Output Tabella
print(results_copula_final)

#PUNTO 3 ASSIGNMENT: PREVISIONE DEL VALUE AT RISK E VOLATILITà

# Effettuiamo un esperimento di previsione "Rolling" (a finestra mobile).
# I modelli considerati sono:
# GARCH(1,1) 
# GJR-GARCH(1,1)
# t-GARCH(1,1) 
# t-GJR-GARCH(1,1) 
# Si aggiunge anche livellamento esponenziale con lambda = 0.06

#Finestra Mobile: usiamo 3000 osservazioni passate per prevedere il giorno successivo.
#Non dobbiamo ricalcolare i parametri ogni giorno (ci vorrebbe troppo tempo), ma ogni 22 giorni (circa una volta al mese di borsa aperta)
#Target: Prevedere il VaR al 5% (alpha = 0.05) e la Volatilità per il giorno dopo

#Come valuteremo chi ha vinto?
#Test delle Violazioni (Hit Test):Contiamo quante volte la perdita reale (y_t) è stata peggiore del VaR previsto. Se il VaR è al 5%, ci aspettiamo che il modello sbagli il 5% delle volte. Se sbaglia troppo (es. 10%), il modello sottostima il rischio.
#Funzione di Perdita Asimmetrica (Loss Function):
#È una formula matematica che penalizza gli errori. Chi ha il valore medio di perdita più basso, vince.
#Test di Diebold-Mariano (DM Test):
#È un test statistico vero e proprio. Ci dice: "Il modello GARCH è significativamente migliore del RiskMetrics, o è solo fortuna?".
#Se il valore del test cade nella zona di rifiuto, possiamo dire scientificamente che un modello batte l'altro.

# Utilizziamo la funzione ugarchroll che fa il rolling direttamente e procediamo così:
#Analisi dei Risultati
#Estraiamo il VaR previsto
#Facciamo il grafico Backtest
#Calcoliamo il test di Diebold-Mariano confrontando ogni modello col RiskMetrics.

# Parametri del Backtesting
window_size = 3000   # Ampiezza della finestra per la stima
refit_step   = 22    # Aggiornamento parametri ogni mese di borsa aperta
alpha_var    = 0.05  # Livello di confidenza VaR (5%)
tickers_to_test = colnames(log_y)[2:4] # PRY, G, REC

# 1. DEFINIZIONE SPECIFICHE MODELLI (Benchmark e GARCH)
# Come richiesto dall'assignment, confrontiamo 4 varianti GARCH e RiskMetrics.
specs_list = list()

specs_list[["GARCH_Norm"]] = ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "norm"
)

specs_list[["GJR_Norm"]] = ugarchspec(
  variance.model = list(model = "gjrGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "norm"
)

specs_list[["tGARCH_Std"]] = ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std" 
)

specs_list[["tGJR_Std"]] = ugarchspec(
  variance.model = list(model = "gjrGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std"
)

# 2. FUNZIONI DI VALUTAZIONE
# Funzione di perdita asimmetrica per il VaR
loss_function = function(y, q, alpha=0.05) {
  hit = ifelse(y < q, 1, 0)
  return((alpha - hit)*(y - q))
}

# 3. CICLO DI BACKTESTING PER OGNI TITOLO
for (ticker in tickers_to_test){
  cat(paste("\n", paste(rep("=", 50), collapse=""), "\n"))
  cat(paste("BACKTESTING ROLLING PER:", ticker, "\n"))
  
  # Preparazione serie corrente
  series_current = na.omit(log_y[[ticker]])
  T_total = length(series_current)
  
  if (T_total <= window_size) {
    cat("Dati insufficienti per:", ticker, "\n"); next
  }
  
  # --- A. STIMA MODELLI GARCH (ROLLING) ---
  VaR_forecasts = data.frame(Date = index(series_current)[(window_size+1):T_total])
  roll_results_list = list() 
  
  for (mod_name in names(specs_list)){
    cat(paste("Esecuzione", mod_name, "... "))
    tryCatch({
      roll = ugarchroll(specs_list[[mod_name]], data = series_current,
                        n.start = window_size, refit.every = refit_step,
                        refit.window = "moving", solver = "hybrid",
                        calculate.VaR = TRUE, VaR.alpha = alpha_var)
      
      VaR_forecasts[[mod_name]] = roll@forecast$VaR[, "alpha(5%)"]
      roll_results_list[[mod_name]] = roll 
      cat("OK\n")
    }, error = function(e){ cat("[FALLITO]\n") })
  }
  
  # --- B. CALCOLO BENCHMARK RISKMETRICS ---
  y_vec = as.numeric(series_current)
  sigma2_rm = numeric(T_total)
  sigma2_rm[1] = var(y_vec[1:30])
  alpha_rm = 0.06 # Peso dello shock recente
  lambda_rm = 0.94 # Peso del passato
  
  for(t in 2:T_total) {
    sigma2_rm[t] = lambda_rm * sigma2_rm[t-1] + alpha_rm * y_vec[t-1]^2
  }
  
  sigma_rm_out = sqrt(sigma2_rm[(window_size+1):T_total])
  VaR_forecasts$RiskMetrics = sigma_rm_out * qnorm(alpha_var)
  VaR_forecasts$Realized = y_vec[(window_size+1):T_total]
  
  # --- C. CREAZIONE TABELLE RISULTATI ---
  model_names = c(names(specs_list), "RiskMetrics")
  results_var = data.frame(Modello = model_names, Violazioni_Perc = NA, 
                           Loss_VaR = NA, DM_Stat = NA, DM_Pval = NA)
  results_vol = data.frame(Modello = model_names, MSFE_Vol = NA)
  
  y_real = VaR_forecasts$Realized
  y_sq_real = y_real^2
  loss_bmk_var = loss_function(y_real, VaR_forecasts$RiskMetrics)
  
  for(k in 1:length(model_names)){
    mod = model_names[k]
    var_pred = VaR_forecasts[[mod]]
    if(is.null(var_pred) || all(is.na(var_pred))) next
    
    # 1. Violazioni VaR (%)
    viol = sum(y_real < var_pred, na.rm = TRUE)
    results_var$Violazioni_Perc[k] = round(viol / length(y_real) * 100, 2)
    
    # 2. Loss Function e Diebold-Mariano
    losses_mod = loss_function(y_real, var_pred)
    results_var$Loss_VaR[k] = mean(losses_mod, na.rm = TRUE)
    
    if(mod != "RiskMetrics") {
      dm_res = dm_test_hac(losses_mod, loss_bmk_var)
      results_var$DM_Stat[k] = round(dm_res["dm_stat"], 4)
      results_var$DM_Pval[k] = round(dm_res["p_value"], 4)
    }
    
    # 3. MSFE Volatilità
    sigma_pred = if(mod == "RiskMetrics") sigma_rm_out else as.data.frame(roll_results_list[[mod]])$Sigma
    results_vol$MSFE_Vol[k] = mean((y_sq_real - sigma_pred^2)^2, na.rm = TRUE)
  }
  
  # --- STAMPA TABELLE (Risposta alla tua domanda) ---
  print(kable(results_var, caption = paste("Risultati VaR 5% -", ticker)))
  print(kable(results_vol, caption = paste("Risultati Volatilità (MSFE) -", ticker), digits = 10))
}
