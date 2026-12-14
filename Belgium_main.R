##Belgium
#Descriptive data analyses and economic model

library(tidyverse)
library(countrycode)
library(modelsummary)
library(fixest)
library(giscoR)

tax_rev.df <- read_csv("data/belgium.csv") 
wap.df <- read_csv("data/WAP_adj.csv")
tobacco_tax.df <- read_csv("data/tax_belgium16_26.csv")
d_nb <- readRDS("data/dnb.RDS")  ##Erklären wie der Datensatz in Analyse_CC_Eurostat.R zustande kam.


#wap2024
geo.data <- gisco_get_nuts(nuts_level = 0) #no UK included
map.df <- geo.data %>%
  left_join(
    d_nb %>%
      filter(year == 2024) %>%  
      mutate(NUTS_ID = case_when(iso2c == "GR" ~ "EL",
                                 TRUE          ~ iso2c)),
    by = "NUTS_ID"
  )

ggplot(data = map.df %>% drop_na(wap_pkg)) +
  geom_sf(aes(fill = wap_pkg), color = "white", linewidth = 0.2) +
  scale_fill_gradient(low = "#FDB863", high = "#542788",
                      name = "WAP price per pack (2024)") +
  coord_sf(xlim = c(-12, 32), ylim = c(35, 71), expand = FALSE) +
  theme_void(base_size = 20) +
  theme(legend.position = "bottom",
        legend.title = element_text(margin = margin(r = 10))) +
  guides(fill = guide_colorbar(direction = "horizontal",
                               title.position = "left",
                               title.vjust = 0.8,
                               barwidth = unit(8, "cm"),
                               barheight = unit(0.5, "cm")))
#ggsave("Results/wap24.pdf", width = 16, height = 9)

#CC25.df <- geo.data %>%
  #left_join(
   # d_nb %>%
    #  filter(year == 2025) %>% 
     # mutate(NUTS_ID = case_when(iso2c == "GR" ~ "EL",
      #                           TRUE          ~ iso2c)),
   # by = "NUTS_ID"
  #)

#ggplot(data = CC25.df) +
 # geom_sf(aes(fill = CC)) + 
  #scale_fill_distiller(palette = "YlOrRd", direction = 1 ) +
  #coord_sf(    xlim = c(-12, 32), ylim = c(35, 71), expand = FALSE ) +
  #theme_void()
#ggsave(filename = "Results/CC2025.pdf", width = 16, height = 9)  #Wird nicht im Text verwendet


#Descriptiv Belgium specific
be.df <- wap.df %>%
  filter(iso2c == "BE", Year > 2018) %>%
  transmute(year = Year, wap_pkg = wap_eur_per_1000 / 50) %>%
  left_join(select(tax_rev.df, year = Year, tobacco_tax_revenue_mio_eur), by = "year") %>%
  drop_na()

scale_factor <- max(be.df$tobacco_tax_revenue_mio_eur, na.rm = TRUE) /
  max(be.df$wap_pkg, na.rm = TRUE)

ggplot(be.df %>% filter(., year > 2018),  aes(x = year)) +
  geom_line(aes(y = tobacco_tax_revenue_mio_eur, color = "Tobacco tax revenue"), linewidth = 1.2 ) +  
  geom_point(aes(y = tobacco_tax_revenue_mio_eur, color = "Tobacco tax revenue" ), size = 3) +
  geom_line(aes(y = wap_pkg * scale_factor, color = "Weighted average price"), linewidth = 1.2) +
  geom_point(aes(y = wap_pkg * scale_factor, color = "Weighted average price"), size = 3 ) +
  scale_y_continuous(
    name = "Tobacco tax revenue (million EUR)",
    labels = scales::label_number(big.mark = ",", decimal.mark = "." ),
    sec.axis = sec_axis(transform = ~ . / scale_factor,
    name = "Weighted average price (EUR per pack)" ) ) + 
  scale_x_continuous(breaks = sort(unique(be.df$year)) ) +
  scale_color_manual(values = c(
      "Tobacco tax revenue" = "#0072B2",
      "Weighted average price" = "#D55E00" ) ) +  
  labs(x = "Year", color = NULL ) +  
  theme_minimal(base_size = 20) +
  theme(
    axis.title.y.left = element_text(color = "#0072B2"),
    axis.text.y.left = element_text(color = "#0072B2"),
    axis.title.y.right = element_text(color = "#D55E00"),
    axis.text.y.right = element_text(color = "#D55E00"),
    legend.position = "bottom"
  )
#ggsave("Results/belgiumpic.pdf", width = 12, height = 6.5, dpi = 300, bg = "white")

#Comparison CC, tob.prev, wap_pkg
des.df <- d_nb %>%
  filter(iso2c == "BE") %>%
  select(year, CC, tob.prev, wap_pkg) %>%
  pivot_longer(cols = c(CC, tob.prev, wap_pkg),
               names_to = "variable", values_to = "value") %>%
  mutate(variable = factor(variable, levels = c("CC", "tob.prev", "wap_pkg")))

ggplot(des.df, aes(x = year, y = value)) +
  geom_line(color = "red") +
  facet_wrap(~ variable, scales = "free_y", nrow = 1,
             labeller = as_labeller(c(CC       = "Illicit cigarette share",
                                      tob.prev = "WHO tobacco\nsmoking prevalence",
                                      wap_pkg  = "Weighted average\nprice"))) +
  scale_x_continuous(breaks = seq(2017, 2025, by = 2)) +
  theme_bw(base_size = 20)

#ggsave("Results/belgiumCCTWAP.pdf", width = 12, height = 6.5, dpi = 300, bg = "white")


###Black market development
# convert to a panel object to include a time lag
df.pnl <- fixest::panel(d_nb, panel.id = ~ Country + year )
###########################################
main.lm     <- feols(CC ~ log(wap_pkg / wap_nb) + log(market_size) | Country + year, 
                      data = df.pnl, vcov = ~Country )
main.loglog <- feols(log(CC) ~ log(wap_pkg / wap_nb) + log(market_size) | Country + year, 
                        data = df.pnl, vcov= ~Country)
main.tlag   <- feols(CC ~ l(log(wap_pkg / wap_nb), 2) + log(market_size) | Country + year, 
                        data = df.pnl, vcov = ~Country)
##########################################################################################
##Robustnesschecks
robust.lm  <- feols(CC ~ log(wap_pkg) + log(wap_nb) + log(market_size) | Country + year, 
                      data = df.pnl, vcov = ~Country )
robust.t1lag <- feols(CC ~ l(log(wap_pkg / wap_nb), 1) + log(market_size) | Country + year, 
                        data = df.pnl, vcov = ~Country)
robust.t3lag <- feols(CC ~ l(log(wap_pkg / wap_nb), 3) + log(market_size) | Country + year, 
                        data = df.pnl, vcov = ~Country)

# Gemeinsamer Wald-Test: H0: beta_log(wap_pkg) = beta_log(wap_nb) = 0
#Preise erklären den Schwarzmarktanteil signifiant
wald(robust.lm, keep = "wap_pkg|wap_nb")

wald.lm  <- feols(CC ~ log(wap_pkg) + log(wap_nb) + log(market_size) | Country + year,
                    data = d_nb, vcov = ~Country )

# Wald-Test: H0: beta_log(wap_pkg) + beta_log(wap_nb) = 0  (relativen Preis begründen)
nm  <- c("log(wap_pkg)", "log(wap_nb)")
est <- sum(coef(wald.lm)[nm])
se  <- sqrt(sum(vcov(wald.lm)[nm, nm]))   # Var1 + Var2 + 2*Cov
dof <- fixest::degrees_freedom(wald.lm, type = "t")
c(F = (est / se)^2, df = dof, p = 2 * pt(-abs(est / se), df = dof))


## Display Results
# 1. Rename coefficient names
cm <- c(
  "log(wap_pkg/wap_nb)" = "Relative Log-Price",
   "log(market_size)" = "Market size (log)",
  "l(log(wap_pkg/wap_nb), 2)" = "Relative Log-Price"
)

modelsummary(
  models = list("Main" = main.lm, "TimeLag" = main.tlag, "LogLog" = main.loglog),
  coef_map = cm,
  gof_omit = "AIC|BIC|RMSE", stars = T
)

## Result visualisation
modelplot(
  models = list("Main" = main.lm, "TimeLag" = main.tlag),
  coef_map = cm
) + theme_bw(base_size = 20) +
  geom_vline(xintercept = 0, linetype = "dashed") 

##Anwendung auf Belgien für das Jahr 2024, im Paper mit 2025 CC Wert
belgium24 <- d_nb %>% filter(., iso2c == "BE") %>% dplyr::select(c("year", "CC", "wap_pkg")) %>% distinct(.)
coef_wap <- coef(main.lm)[1]
CC_24 <- belgium24$CC[belgium24$year==2024]
WAP_24 <- belgium24$wap_pkg[belgium24$year==2024]
x <- 0.1   ### Prozentuale Erhöhung des Preises
delta_WAP <- log((WAP_24*(1+x))/WAP_24)
diff_CC  <- coef_wap * delta_WAP
delta_CC <- diff_CC / CC_24   # Prozentualer Anstieg des Schwarzmarktes bei einer x-prozentigen Erhöhung
delta_CC



#################################################################################################
-----------------------------------------------------------------------------------------------------
#################################################################################################
#GitHub code
###############################################################################
# Replication script: Regulation of smoking products and the black market in Belgium
#
# This script replicates:
#   Figure 1:  Map of weighted average prices (WAP) in Europe, 2024
#   Figure 2:  Tobacco tax revenue vs. weighted average price, Belgium
#   Figure 3:  Belgium: illicit cigarette share (CC), WHO smoking prevalence
#              and weighted average price
#   Table 1:   Regression results (Main, TimeLag, LogLog)
#   Robustness: domestic/foreign prices separately, lags 1 and 3, Wald test
#
# Required data (folder "data/"):
#   belgium.csv            Tobacco tax revenue for Belgium, Source: FOD Financiën
#   WAP_adj.csv            Weighted average prices (WAP) by country and year, Source European Commission
#                          IMPORTANT NOTICE: Data for GB 2021-2025 from ONS (brit statist office), regarding switzerland: data taken from the swiss statistical office
#   dnb.RDS                Country panel (CC, WAP, market size, etc.); this
#                          dataset includes
#                          - CC (share of illicit cigarette consumption), Source: KPMG Reports
#                          - tob.prev (smoking prevalence): WHO Global Health
#                            Observatory, age-standardised estimate of current
#                            tobacco use, both sexes
#                          - wap_pkg (weighted average price per pack):
#                            Eurostat
#                          - wap_nb (foreign price): weighted average of the
#                            wap_pkg of all other countries in the sample,
#                            weights = 1 / squared population-weighted distance
#                            (CEPII GeoDist, R package cepiigeodist): Eurostat
#                          - market_size: population size (Eurostat) x tob.prev (WHO)
#                            (scaled by 0.00001)
###############################################################################


# 0. Packages and data ---------------------------------------------------------

library(tidyverse)
library(countrycode)
library(modelsummary)
library(fixest)
library(giscoR)

tax_rev.df        <- read_csv("data/belgium.csv")
wap.df            <- read_csv("data/WAP_adj.csv")
d_nb              <- readRDS("data/dnb.RDS")


# 1. Figure 1: Map of weighted average prices, 2024 ----------------------------

# Geodata at country level (the UK is not included)
geo.data <- gisco_get_nuts(nuts_level = 0)

# Merge 2024 prices into the geodata (Greece has the code "EL" in GISCO)
map.df <- geo.data %>%
  left_join(
    d_nb %>%
      filter(year == 2024) %>%
      mutate(NUTS_ID = case_when(iso2c == "GR" ~ "EL",
                                 TRUE          ~ iso2c)),
    by = "NUTS_ID"
  )

ggplot(data = map.df %>% drop_na(wap_pkg)) +
  geom_sf(aes(fill = wap_pkg), color = "white", linewidth = 0.2) +
  scale_fill_gradient(low = "#FDB863", high = "#542788",
                      name = "WAP price per pack (2024)") +
  coord_sf(xlim = c(-12, 32), ylim = c(35, 71), expand = FALSE) +
  theme_void(base_size = 20) +
  theme(legend.position = "bottom",
        legend.title = element_text(margin = margin(r = 10))) +
  guides(fill = guide_colorbar(direction = "horizontal",
                               title.position = "left",
                               title.vjust = 0.8,
                               barwidth = unit(8, "cm"),
                               barheight = unit(0.5, "cm")))

# 2. Figure 2: Tobacco tax revenue vs. WAP in Belgium --------------------------

# Belgium from 2019: WAP per pack (price per 1000 sticks / 50) and tax revenue
be.df <- d_nb %>%
  filter(iso2c == "BE" , year > 2018) %>%  
  left_join(
    tax_rev.df %>% select(tobacco_tax_revenue_mio_eur),
    by = "year"
  ) 


# Scaling factor for the secondary y-axis (WAP)
scale_factor <- max(be.df$tobacco_tax_revenue_mio_eur, na.rm = TRUE) /
  max(be.df$wap_pkg, na.rm = TRUE)

ggplot(be.df %>% filter(., year > 2018),  aes(x = year)) +
  geom_line(aes(y = tobacco_tax_revenue_mio_eur, color = "Tobacco tax revenue"), linewidth = 1.2 ) +
  geom_point(aes(y = tobacco_tax_revenue_mio_eur, color = "Tobacco tax revenue" ), size = 3) +
  geom_line(aes(y = wap_pkg * scale_factor, color = "Weighted average price"), linewidth = 1.2) +
  geom_point(aes(y = wap_pkg * scale_factor, color = "Weighted average price"), size = 3 ) +
  scale_y_continuous(
    name = "Tobacco tax revenue (million EUR)",
    labels = scales::label_number(big.mark = ",", decimal.mark = "." ),
    sec.axis = sec_axis(transform = ~ . / scale_factor,
                        name = "Weighted average price (EUR per pack)" ) ) +
  scale_x_continuous(breaks = sort(unique(be.df$year)) ) +
  scale_color_manual(values = c(
    "Tobacco tax revenue" = "#0072B2",
    "Weighted average price" = "#D55E00" ) ) +
  labs(x = "Year", color = NULL ) +
  theme_minimal(base_size = 20) +
  theme(
    axis.title.y.left = element_text(color = "#0072B2"),
    axis.text.y.left = element_text(color = "#0072B2"),
    axis.title.y.right = element_text(color = "#D55E00"),
    axis.text.y.right = element_text(color = "#D55E00"),
    legend.position = "bottom"
  )


# 3. Figure 3: Belgium: CC, smoking prevalence and WAP -------------------------

des.df <- d_nb %>%
  filter(iso2c == "BE") %>%
  select(year, CC, tob.prev, wap_pkg) %>%
  pivot_longer(cols = c(CC, tob.prev, wap_pkg),
               names_to = "variable", values_to = "value") %>%
  mutate(variable = factor(variable, levels = c("CC", "tob.prev", "wap_pkg")))

ggplot(des.df, aes(x = year, y = value)) +
  geom_line(color = "red") +
  facet_wrap(~ variable, scales = "free_y", nrow = 1,
             labeller = as_labeller(c(CC       = "Illicit cigarette share",
                                      tob.prev = "WHO tobacco\nsmoking prevalence",
                                      wap_pkg  = "Weighted average\nprice"))) +
  scale_x_continuous(breaks = seq(2017, 2025, by = 2)) +
  theme_bw(base_size = 20)


# 4. Econometric model: black market development -------------------------------

# Create panel object (required for lags in feols)
df.pnl <- fixest::panel(d_nb, panel.id = ~ Country + year )

# 4.1 Main specifications (Table 1)
#     Dependent variable: illicit cigarette share (CC)
#     Regressors: relative log price (domestic/foreign), log market size
#     Country and year fixed effects, standard errors clustered by country
main.lm     <- feols(CC ~ log(wap_pkg / wap_nb) + log(market_size) | Country + year,
                     data = df.pnl, vcov = ~Country )
main.loglog <- feols(log(CC) ~ log(wap_pkg / wap_nb) + log(market_size) | Country + year,
                     data = df.pnl, vcov= ~Country)
main.tlag   <- feols(CC ~ l(log(wap_pkg / wap_nb), 2) + log(market_size) | Country + year,
                     data = df.pnl, vcov = ~Country)

# 4.2 Robustness checks
#     Domestic and foreign price separately, lags of 1 and 3 years
robust.lm    <- feols(CC ~ log(wap_pkg) + log(wap_nb) + log(market_size) | Country + year,
                      data = df.pnl, vcov = ~Country )
robust.t1lag <- feols(CC ~ l(log(wap_pkg / wap_nb), 1) + log(market_size) | Country + year,
                      data = df.pnl, vcov = ~Country)
robust.t3lag <- feols(CC ~ l(log(wap_pkg / wap_nb), 3) + log(market_size) | Country + year,
                      data = df.pnl, vcov = ~Country)

# 4.3 Wald tests

# Joint Wald test: H0: beta_log(wap_pkg) = beta_log(wap_nb) = 0
# (prices significantly explain the black market share)
wald(robust.lm, keep = "wap_pkg|wap_nb")

# Wald test: H0: beta_log(wap_pkg) + beta_log(wap_nb) = 0
# (justifies using the relative price in the main model)
wald.lm  <- feols(CC ~ log(wap_pkg) + log(wap_nb) + log(market_size) | Country + year,
                  data = d_nb, vcov = ~Country )

nm  <- c("log(wap_pkg)", "log(wap_nb)")
est <- sum(coef(wald.lm)[nm])
se  <- sqrt(sum(vcov(wald.lm)[nm, nm]))   # Var1 + Var2 + 2*Cov
dof <- fixest::degrees_freedom(wald.lm, type = "t")
c(F = (est / se)^2, df = dof, p = 2 * pt(-abs(est / se), df = dof))


# 5. Display of results ---------------------------------------------------------

# Coefficient labels
cm <- c(
  "log(wap_pkg/wap_nb)"       = "Relative Log-Price",
  "log(market_size)"          = "Market size (log)",
  "l(log(wap_pkg/wap_nb), 2)" = "Relative Log-Price"
)

# Table 1: Regression results
modelsummary(
  models = list("Main" = main.lm, "TimeLag" = main.tlag, "LogLog" = main.loglog),
  coef_map = cm,
  gof_omit = "AIC|BIC|RMSE", stars = T
)
