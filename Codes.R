#install.packages("readxl")
#install.packages("xtable")
#install.packages("dplyr")
#install.packages("forcats")
#install.packages("broom")
#install.packages("car")

library(car)
library(broom)
library(dplyr)  
library(forcats)
library(readxl)
library(ggplot2)
library(xtable)
dataall <- file.choose()
dataall <- read_excel(dataall, sheet = 2)
# Erster Plot
plot(dataall$C_SOLL[-73670],dataall$C_IST[-73670], xlab = "Sollwert Kohlenstoff",
     ylab = "Istwert Kohlenstoff", main = "Vergleich der Soll- und Istwerte",
     pch = 16, col = rgb(0.2, 0.2, 0.8, 0.3), cex = 0.6)
abline(a = 0, b = 1, col = "red", lty = 2, lwd = 2)

# Erstes Modell schaetzen
model <- lm(C_IST ~ C_SOLL, data = dataall)
summary(model)

linearHypothesis(model, "C_SOLL = 1")


# Erster Plot aber nach (sinvollen) Farben
# Kleine Gruppen rausfiltern
data_clean <- dataall %>%
  filter(!is.na(STAHLGRUPPE) & STAHLGRUPPE != "Keine definierte Stahlgruppe")

gruppenanteile <- data_clean %>%
  count(STAHLGRUPPE) %>%
  mutate(anteil = n / sum(n))

relevante_gruppen <- gruppenanteile %>%
  filter(anteil >= 0.1 %>%
  pull(STAHLGRUPPE)
data_clean$STAHLGRUPPEN <- ifelse(data_clean$STAHLGRUPPE %in% relevante_gruppen,
                                      data_clean$STAHLGRUPPE, "Sonstige")
data_clean$STAHLGRUPPEN <- fct_infreq(data_clean$STAHLGRUPPEN)

farben <- c("red", "blue", "brown", "orange", "purple", "pink",
            "cyan", "lightgreen", "darkgreen", "gold")
ggplot(data_clean, aes(x = C_SOLL, y = C_IST, color = STAHLGRUPPEN)) +
  geom_point(alpha = 0.3, size = 0.8) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black") +
  scale_color_manual(values = farben)
  labs(title = "Soll- Istwerte nach Stahlgruppe", 
     x = "C-Soll", y = "C-Ist", color = "STAHLGRUPPEN") +
  theme_minimal()+
  guides(color = guide_legend(override.aes = list(size = 4)))
  
  
  
# gruppenspezifische regressionen
gruppen <- unique(data_clean$STAHLGRUPPEN)  
ergebnisse <- data.frame()
for(g in gruppen){
  dat <- data_clean %>% filter(STAHLGRUPPEN == g)
  model <- lm(C_IST ~ C_SOLL, data = dat)
  tidy_res <- tidy(model)
  glance_res <- glance(model)
  
  hyp_test <- linearHypothesis(model, "C_SOLL = 1")
  p_h1 <- hyp_test$`Pr(>F)`[2]
  
  ergebnisse <- rbind(ergebnisse, data.frame(
    Gruppe = g,
    Intercept = tidy_res$estimate[1],
    Intercept_p = tidy_res$p.value[1],
    Slope = tidy_res$estimate[2],
    Slope_p = p_h1,
    Adj_R2 = glance_res$adj.r.squared,
    N = nrow(dat)
  ))
}
ergebnisse <- ergebnisse %>% arrange(Gruppe)
print(ergebnisse)
xtable(print(ergebnisse), digits = c(4))


# Plot der  vier auffaelligen Gruppen
auffaellig <- data_clean %>%
  filter(STAHLGRUPPEN %in% c("Nb-IF", "Ti-IF", "Si-legierter Baustahl", "Weichstahl unlegiert"))
# Scatterplot
ggplot(auffaellig, aes(x = C_SOLL, y = C_IST, color = STAHLGRUPPEN)) +
  geom_point(alpha = 0.5) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  labs(
    x = "Sollwert Kohlenstoff (C)",
    y = "Istwert Kohlenstoff (C)",
    color = "Stahlgruppe"
  ) +
  theme_minimal() +
  theme(legend.position = "right")


# Multiples Regressionsmodell mit Gruppenindikatoren
data_clean$STAHLGRUPPEN <- as.factor(data_clean$STAHLGRUPPEN)
multi_model <- lm(C_IST ~ C_SOLL * STAHLGRUPPEN, data = data_clean)
summary(multi_model)
model_summary <- tidy(multi_model)
glance_summary <- glance(multi_model)
xtable(model_summary, digits = c(4))

# linearität überprüfen
# Liste der auffälligen Gruppen
auffaellig <- c("Nb-IF", "Si-legierter Baustahl", "Weichstahl unlegiert")
daten_subset <- data_clean %>% filter(STAHLGRUPPEN %in% auffaellig)
#Filtere in Ti-IF die extremwerte
ti_if_data <- subset(data_clean, STAHLGRUPPEN == "Ti_IF")
model_TiIF <- lm(C_IST ~ C_SOLL, data = ti_if_data)
res <- residuals(model)
filtered_ind <- which(abs(res) <= 0.2)

windows(width = 8, height = 7)
par(mfrow = c(2,2))
plot(fitted(model)[filtered_ind], res[filtered_ind], cex = 0.5,
     main = paste("Residuenplot:", gruppe),
     xlab = "Fitted Values", ylab = "Residuals")
abline(h = 0, col = "red")
for (gruppe in auffaellig) {
  model <- lm(C_IST ~ C_SOLL, data = daten_subset %>% filter(STAHLGRUPPEN == gruppe))
  plot(model$fitted.values, model$residuals, cex = 0.5,
       main = paste("Residuenplot:", gruppe),
       xlab = "Fitted Values", ylab = "Residuals")
  abline(h = 0, col = "red")
}
par(mfrow = c(1,1))

# 3.5
auffaellig <- c("Nb-IF", "Si-legierter Baustahl", "Weichstahl unlegiert", "Ti-IF")
df_filtered <- data_clean %>% 
  filter(STAHLGRUPPE %in% auffaellig) %>% 
  filter(!(STAHLGRUPPE == "Ti-IF" & C_IST >= 0.2))

ggplot(df_filtered, aes(x = C_SOLL, y = C_IST)) +
  geom_point(alpha = 0.3, size =0.5) +
  geom_smooth(method = "lm", se = FALSE, color = "blue", linetype = "dashed")+
  geom_smooth(method = "loess", se = FALSE, color = "red") +
  facet_wrap(~STAHLGRUPPEN, scales = "free") +
  labs(
    title = "Ist- vs Soll nach Gruppe",
    caption = "Blaue Linie: lineare Reg; Rote Linie: LOESS") +
  theme_minimal(base_size = 12) +
  theme(
    strip.text = element_text(face = "bold"),
    plot.caption = element_text(hjust = 0, size = 12)
  )

#-------------------------------------------------------------------------------
# Code für die Erweiterung zur Bachelorarbeit
#-------------------------------------------------------------------------------

target_groups <- c("Nb-IF", "Si-legierter Baustahl", "Weichstahl unlegiert", "Ti-IF")
dataall$STAHLGRUPPE <- as.factor(dataall$STAHLGRUPPE)
missing <- setdiff(target_groups, levels(dataall$STAHLGRUPPE))
if(length(missing) > 0){
  warning("Diese Gruppe(n) fehlen im Datensatz: ", paste(missing, collapse = ", "))
}

fits_res <- lapply(target_groups, function(g){
  dat <- subset(dataall, STAHLGRUPPE == g)
  if (nrow(dat) == 0) return(NULL)
  mod <- lm(C_IST ~ C_SOLL, data = dat)
  f <- fitted(mod)
  r <- resid(mod)
  if (g == "Ti-IF"){
    keep <- abs(r) <= 0.2
    f <- f[keep]; r <- r[keep]
  }
  list(group = g, fitted = f, resid = r)
})


op <- par(mfrow = c(2,2), pty ="m")
on.exit(par(op), add = TRUE)


for (fr in fits_res) {
  if(is.null(fr)) {
    plot.new(); title(main = "Gruppe nicht vohanden")
    next
  }
  xlim_i <- range(fr$fitted, na.rm = TRUE)
  ylim_i <- range(fr$resid, na.rm = TRUE)
  
  plot(fr$fitted, fr$resid,
       pch = 16, cex = 0.5, xlab = "Fitted Values",
       ylab = "Residuals", main = paste("Residuenplot:", fr$group),
       ylim = ylim_i, xlim = xlim_i)
  abline(h=0, col= "red", lwd = 1.5)
}

mod_Nb <- lm(NB_IST ~ NB_SOLL, data = dataall)
sN <- summary(mod_Nb)
car::linearHypothesis(mod_Nb, "NB_SOLL = 1")
sN


# Niobplot nach Stahlgruppen
ggplot(data_clean, aes(x = NB_SOLL, y = NB_IST, color = STAHLGRUPPEN)) +
  geom_point(alpha = 0.3, size = 0.8) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black") +
  scale_color_manual(values = farben)
labs(title = "Soll- Istwerte nach Stahlgruppe", 
     x = "C-Soll", y = "C-Ist", color = "STAHLGRUPPEN") +
  theme_minimal()+
  guides(color = guide_legend(override.aes = list(size = 4)))

#gruppenspez reg niob
gruppen <- unique(data_clean$STAHLGRUPPEN)  
ergebnisse <- data.frame()
for(g in gruppen){
  dat <- data_clean %>% filter(STAHLGRUPPEN == g)
  model <- lm(NB_IST ~ NB_SOLL, data = dat)
  tidy_res <- tidy(model)
  glance_res <- glance(model)
  
  hyp_test <- linearHypothesis(model, "NB_SOLL = 1")
  p_h1 <- hyp_test$`Pr(>F)`[2]
  
  ergebnisse <- rbind(ergebnisse, data.frame(
    Gruppe = g,
    Intercept = tidy_res$estimate[1],
    Intercept_p = tidy_res$p.value[1],
    Slope = tidy_res$estimate[2],
    Slope_p = p_h1,
    Adj_R2 = glance_res$adj.r.squared,
    N = nrow(dat)
  ))
}
ergebnisse <- ergebnisse %>% arrange(Gruppe)
print(ergebnisse)
xtable(print(ergebnisse), digits = c(4))


# plot der auffälligen für niob

auffaellig <- data_clean %>%
  filter(STAHLGRUPPEN %in% c("Ti-IF", "Si-legierter Baustahl", "Weichstahl unlegiert"))
# Scatterplot
ggplot(auffaellig, aes(x = NB_SOLL, y = NB_IST, color = STAHLGRUPPEN)) +
  geom_point(alpha = 0.5) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  xlim(0, 0.005) +
  ylim(0 , 0.005) +
  labs(
    x = "Sollwert Niob (Nb)",
    y = "Istwert Niob (Nb)",
    color = "Stahlgruppe"
  ) +
  theme_minimal() +
  theme(legend.position = "right")


auffaellig <- data_clean %>%
  filter(STAHLGRUPPEN %in% c("Si-legierter Baustahl"))
# Scatterplot
ggplot(auffaellig, aes(x = NB_SOLL, y = NB_IST, color = STAHLGRUPPEN)) +
  geom_point(alpha = 0.5, color = "lightblue") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  xlim(0.0009, 0.0021) +
  ylim(0, 0.003) +
  labs(
    x = "Sollwert Niob (Nb)",
    y = "Istwert Niob (Nb)",
    color = "Stahlgruppe"
  ) +
  theme_minimal() +
  theme(legend.position = "right")

# Multiples Regressionsmodell mit Gruppenindikatoren für Niob 
data_clean$STAHLGRUPPEN <- as.factor(data_clean$STAHLGRUPPEN)
multi_model <- lm(NB_IST ~ NB_SOLL * STAHLGRUPPEN, data = data_clean)
summary(multi_model)
model_summary <- tidy(multi_model)
glance_summary <- glance(multi_model)
xtable(model_summary, digits = c(4))

# 3.4 prüfen auf nichtlinearität
par(mfrow = c(2, 2), mar = c(4,4,2.5,1), oma = c(0,0,0,0))
plot_group_nb <- function(grp){
  d <- subset(dataall, STAHLGRUPPE == grp & !is.na(NB_IST) & !is.na(NB_SOLL))
  fit <- lm(NB_IST ~ NB_SOLL, data = d)
  fr <- data.frame(fitted = fitted(fit), resid = resid(fit))
  fr <- fr[is.finite(fr$fitted) & is.finite(fr$resid), ]
 # fr <- subset(fr, abs(resid) <= 0.2)
  
  xlim <- range(fr$fitted, na.rm = TRUE)
  ylim <- range(fr$resid, na.rm = TRUE)
  
  plot(fr$fitted, factor = 0.5, 
       fr$resid, factor = 0.5,
       pch = 16, cex = 0.5,
       main = paste("Residuenplot:", grp),
       xlab = "Fitted Values",
       ylab = "Residuals",
       xlim = xlim, ylim = ylim)
  abline(h= 0, col = "red", lwd = 1)
}

groups_nb <- c("Nb-IF", "Si-legierter Baustahl", "Weichstahl unlegiert", "Ti-IF")
invisible(lapply(groups_nb, plot_group_nb))

# neu für C
par(mfrow = c(2, 2), mar = c(4,4,2.5,1), oma = c(0,0,0,0))
plot_group_nb <- function(grp){
  d <- subset(dataall, STAHLGRUPPE == grp & !is.na(C_IST) & !is.na(C_SOLL))
  fit <- lm(C_IST ~ C_SOLL, data = d)
  fr <- data.frame(fitted = fitted(fit), resid = resid(fit))
  fr <- fr[is.finite(fr$fitted) & is.finite(fr$resid), ]
  # fr <- subset(fr, abs(resid) <= 0.2)
  
  xlim <- range(fr$fitted, na.rm = TRUE)
  ylim <- range(fr$resid, na.rm = TRUE)
  
  plot(fr$fitted, factor = 0.5, 
       fr$resid, factor = 0.5,
       pch = 16, cex = 0.5,
       main = paste("Residuenplot:", grp),
       xlab = "Fitted Values",
       ylab = "Residuals",
       xlim = xlim, ylim = ylim)
  abline(h= 0, col = "red", lwd = 1)
}

groups_nb <- c("Nb-IF", "Si-legierter Baustahl", "Weichstahl unlegiert", "Ti-IF")
invisible(lapply(groups_nb, plot_group_nb))


# 3.5 äquivalent
auffaellig <- c("Nb-IF", "Si-legierter Baustahl", "Weichstahl unlegiert", "Ti-IF")
df_filtered <- data_clean %>% 
  filter(STAHLGRUPPE %in% auffaellig) %>% 
  filter(!(STAHLGRUPPE == "Ti-IF" & NB_IST >= 0.1))

ggplot(df_filtered, aes(x = NB_SOLL, y = NB_IST)) +
  geom_point(alpha = 0.3, size =0.5) +
  geom_smooth(method = "lm", se = FALSE, color = "blue", linetype = "dashed")+
  geom_smooth(method = "loess", span = 1.2, se = FALSE, color = "red") +
  facet_wrap(~STAHLGRUPPEN, scales = "free") +
  labs(
    title = "Ist- vs Soll nach Gruppe",
    caption = "Blaue Linie: lineare Reg; Rote Linie: LOESS") +
  theme_minimal(base_size = 12) +
  theme(
    strip.text = element_text(face = "bold"),
    plot.caption = element_text(hjust = 0, size = 12)
  )

# 3.6 


library(dplyr)
library(ggplot2)
library(mgcv)
# Helper: quantil-basierte Achsgrenzen (ohne Punkte zu verwerfen)
q_limits <- function(x, probs = c(0.01, 0.99)) {
  rng <- quantile(x, probs = probs, na.rm = TRUE)
  if (!is.finite(rng[1]) || !is.finite(rng[2]) || rng[1] == rng[2]) {
    rng <- range(x, na.rm = TRUE)
  }
  rng
}
# Kernplotter: element = "C" oder "NB"; gruppen = Vektor von STAHLGRUPPE-Namen; zoom=TRUE macht 1–99%-Zoom
plot_models_element <- function(data, element = "C", gruppen = NULL, zoom = TRUE) {
  stopifnot(element %in% c("C","NB"))
  xcol <- if (element == "C") "C_SOLL" else "NB_SOLL"
  ycol <- if (element == "C") "C_IST"  else "NB_IST"
  dat <- data %>%
    filter(!is.na(.data[[xcol]]), !is.na(.data[[ycol]])) %>%
    { if (!is.null(gruppen)) filter(., STAHLGRUPPE %in% gruppen) else . }
  # sinnvolle, robuste Achsgrenzen pro Element (global über alle gewählten Gruppen)
  xlim <- if (zoom) q_limits(dat[[xcol]]) else range(dat[[xcol]], na.rm = TRUE)
  ylim <- if (zoom) q_limits(dat[[ycol]]) else range(dat[[ycol]], na.rm = TRUE)
  ggplot(dat, aes(x = .data[[xcol]], y = .data[[ycol]])) +
    geom_point(size = 0.4, alpha = 0.35) +
    # Linear
    geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "dashed") +
    # Polynom 2. Ordnung
    geom_smooth(method = "lm", formula = y ~ poly(x, 2), se = FALSE, color = "darkorange2") +
    # GAM (Splines); k klein halten, um Overfitting zu vermeiden
    geom_smooth(method = "gam", formula = y ~ s(x, k = 5), se = FALSE, color = "red3", method.args = list(family = gaussian())) +
    facet_wrap(~ STAHLGRUPPE, scales = "free") +  # wenn du absolute Vergleichbarkeit willst: scales = "fixed"
    coord_cartesian(xlim = xlim, ylim = ylim) +
    labs(
      x = if (element == "C") "Sollwert Kohlenstoff (C_SOLL)" else "Sollwert Niob (NB_SOLL)",
      y = if (element == "C") "Istwert Kohlenstoff (C_IST)" else "Istwert Niob (NB_IST)",
      title = if (element == "C") "C: Linear vs. Polynom (2) vs. GAM" else "Nb: Linear vs. Polynom (2) vs. GAM",
      subtitle = "Blau: linear (gestrichelt) · Orange: Polynom (2) · Rot: GAM"
    ) +
    theme_minimal(base_size = 11)
}
gruppen_C <- c("Nb-IF","Ti-IF","Weichstahl unlegiert","Si-legierter Baustahl")  # anpassen, falls andere Gruppen gewünscht
plot_models_element(dataall, element = "C", gruppen = gruppen_C, zoom = TRUE)

gruppen_Nb <- c("Nb-IF","Ti-IF","Weichstahl unlegiert","Si-legierter Baustahl")  # symmetrisch zu C
plot_models_element(dataall, element = "NB", gruppen = gruppen_Nb, zoom = TRUE)








