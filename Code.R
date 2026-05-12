
##=============================================================================
##
## Analysis of WNGERII/NORED supervisor data.
## Academic seniority and attendance in PhD supervision
## seminars.
##
## Written in RStudio 2025.09.2 Build 418
##
##=============================================================================

##=============================================================================
##
## Library dependencies
##
##=============================================================================

## Libraries
pkgs <- c(
  "readxl", "dplyr", "ggplot2", "MASS", "boot"
  )
for (p in pkgs) {
  if (!require(p, character.only = TRUE)) {
    install.packages(p)
    library(p, character.only = TRUE)
    }
  }

##=============================================================================
##
## Descriptive statistics
##
##=============================================================================

data <- read_excel("Data.xlsx")
data %>% count(data$Seniority)
## Administrative  8
## Associate prof 98
## Professor      47
## Researcher      5

##=============================================================================
## 
## Simple plots
##
##=============================================================================

## Remove admin and researchers
new_df <- subset(data, data$Seniority != "Administrative" & 
                   data$Seniority     != "Researcher")

## Plot
ggplot(new_df, aes(x = Seniority, fill = Gender)) +
  geom_bar() +
  scale_fill_manual(values = c("darkorange", "cyan4")) +
  xlab("Academic seniority") +
  ylab(bquote(N[Participants])) +
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        panel.background = element_blank(), 
        axis.line = element_line(colour = "black")) +
  guides(fill = guide_legend(title = "Gender"))

##=============================================================================
##
## GLM
##
##=============================================================================

new_df$Gender <- factor(new_df$Gender)
model <- glm(Gender ~ Seniority + factor(Year), data = new_df, 
             family = binomial)
summary(model)

##=============================================================================
##
## CIs and bootstrapping stability
##
##=============================================================================

exp(cbind(OR = coef(model), confint(model)))
exp(confint(model)["(Intercept)", ])
exp(coef(model)   ["(Intercept)"])

boot_res <- boot(new_df, function(data, i) {
  fit <- glm(Gender ~ Seniority + factor(Year),
             data = data[i, ],
             family = binomial)
  coef(fit)
  }, R = 1000)

str(boot_res)
boot_res$t
apply(boot_res$t, 2, sd)
apply(boot_res$t, 2, quantile, probs = c(0.025, 0.975))

##=============================================================================
##
## End
##
##=============================================================================
