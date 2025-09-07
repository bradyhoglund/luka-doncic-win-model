luka <- read_xls(sportsref_download2)
str(sportsref_download2)
head(sportsref_download2)
sportsref_download2$Result <- ifelse(sportsref_download2$Win $Loss == "W", 1, 0)

sportsref_download2 $Win <- ifelse(grepl("^W", sportsref_download2 $Result)1,0)

sportsref_download2$MP <- as.numeric(sub(":.*","",sportsref_download2$MP)) + as.numeric(sub(".*:","",sportsref_download2$MP))/ 60

summary(sportsref_download2[,c("GmSc","BPM","AST%","TRB%","TOV%","USG%","ORtg","DRtg")])
library(ggplot2)
ggplot(sportsref_download2, aes(x = Gtm, y = GmSc)) + geom_line() + labs(title = "Luka's Game Score Over Time",x = "Game Number", y = "Game Score")

t.test(GMSc ~ Win, data = sportsref_download2)
t.test(`AST%` ~ Win, data = sportsref_download2)

sportsref_download2$Win <- ifelse(grepl("^W", sportsref_download2$Result), 1, 0)
t.test(`AST%` ~ Win, data = sportsref_download2)
table(sportsref_download2$Win)
t.test(`TRB%` ~ Win, data = sportsref_download2)
t.test(`TOV%` ~ Win, data = sportsref_download2)

sportsref_download2$Win <- ifelse(grepl("^W", sportsref_download2$Result), 1, 0)
table(sportsref_download2$Win)

cor(sportsref_download2[, c("GmSc", "BPM", "AST%", "TRB%", "TOV%", "USG%", "ORtg", "DRtg", "Win")], use = "complete.obs")

model <- glm(Win ~ GmSc + `AST%` + `TRB%` + `TOV%` + ORtg + DRtg + BPM,
             data = sportsref_download2,
             family = "binomial")
summary(model)
colnames(sportsref_download2)
model <- glm(Win ~ GmSc + `AST%` + `TRB%` + `TOV%` + ORtg + DRtg + BPM, data = sportsref_download2,family = "binomial") 
          
summary(model)
ggplot(sportsref_download2, aes(x = factor(Win), y = `AST%`)) +
  geom_boxplot() +
  labs(title = "Assist % by Win/Loss", x = "Win (1) / Loss (0)", y = "AST%")

ggplot(sportsref_download2, aes(x = factor(Win), y = `AST%`)) +
  geom_boxplot() +
  labs(title = "GmSc % by Win/Loss", x = "Win (1) / Loss (0)", y = "GmSc")

summary(sportsref_download2$`AST%`)
summary(sportsref_download2$GmSc)

ggplot(na.omit(sportsref_download2), aes(x = factor(Win), y = `AST%`)) +
  geom_boxplot() +
  labs(title = "Assist % by Win/Loss", x = "Win (1) / Loss (0)", y = "AST%")

ggplot(na.omit(sportsref_download2), aes(x = factor(Win), y = `GmSc`)) +
  geom_boxplot() +
  labs(title = "GameScore by Win/Loss", x = "Win (1) / Loss (0)", y = "GmSc")

ggplot(na.omit(sportsref_download2), aes(x = factor(Win), y = `TRB%`)) +
  geom_boxplot() +
  labs(title = "Total Rebound % by Win/Loss", x = "Win (1) / Loss (0)", y = "TRB%")

ggplot(na.omit(sportsref_download2), aes(x = factor(Win), y = `TOV%`)) +
  geom_boxplot() +
  labs(title = "Turnover % by Win/Loss", x = "Win (1) / Loss (0)", y = "TOV%")

ggplot(na.omit(sportsref_download2), aes(x = factor(Win), y = `BPM`)) +
  geom_boxplot() +
  labs(title = "Box Score Plus Minus by Win/Loss", x = "Win (1) / Loss (0)", y = "BPM")


library(corrplot)
num_data <- sportsref_download2[, c("GmSc", "AST%", "TRB%", "TOV%", "ORtg", "DRtg", "BPM", "Win")]
cor_matrix <- cor(num_data, use = "complete.obs")
corrplot(cor_matrix, method = "color", addCoef.col = "black", tl.col = "black")

install.packages("corrplot")
library(corrplot)

library(corrplot)
num_data <- sportsref_download2[, c("GmSc", "AST%", "TRB%", "TOV%", "ORtg", "DRtg", "BPM", "Win")]
cor_matrix <- cor(num_data, use = "complete.obs")
corrplot(cor_matrix, method = "color", addCoef.col = "black", tl.col = "black")

install.packages("corrplot")
library(corrplot)
num_data <- sportsref_download2[, c("GmSc", "AST%", "TRB%", "TOV%", "ORtg", "DRtg", "BPM", "Win")]
num_data <- na.omit(num_data)
num_data <- as.data.frame(lapply(num_data, as.numeric))
cor_matrix <- cor(num_data, use = "complete.obs")
corrplot(cor_matrix, method = "color", addCoef.col = "black", tl.col = "black")
str(sportsref_download2)

install.packages("corrplot"); library(corrplot); num_data <- na.omit(sportsref_download2[, c("GmSc", "AST%", "TRB%", "TOV%", "ORtg", "DRtg", "BPM", "Win")]); cor_matrix <- cor(num_data); corrplot(cor_matrix, method = "color", addCoef.col = "black", tl.col = "black")

ggplot(sportsref_download2, aes(x = `AST%`, y = Win)) +
  geom_jitter(width = 0.2, height = 0.05, alpha = 0.5) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"), se = FALSE) +
  labs(title = "Win Probability by Assist %", x = "AST%", y = "Probability of Win")

install.packages("ggplot2")
library(ggplot2)
ggplot(sportsref_download2, aes(x = `AST%`, y = Win)) +
  geom_jitter(width = 0.2, height = 0.05, alpha = 0.5) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"), se = FALSE) +
  labs(title = "Win Probability by Assist %", x = "AST%", y = "Win (0 or 1)")

ggplot(sportsref_download2, aes(x = `GmSc`, y = Win)) +
  geom_jitter(width = 0.2, height = 0.05, alpha = 0.5) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"), se = FALSE) +
  labs(title = "Win Probability by GameScore", x = "GmSc", y = "Win (0 or 1)")

ggplot(sportsref_download2, aes(x = `TRB%`, y = Win)) +
  geom_jitter(width = 0.2, height = 0.05, alpha = 0.5) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"), se = FALSE) +
  labs(title = "Win Probability by Total Rebound %", x = "TRB%", y = "Win (0 or 1)")

ggplot(sportsref_download2, aes(x = `TOV%`, y = Win)) +
  geom_jitter(width = 0.2, height = 0.05, alpha = 0.5) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"), se = FALSE) +
  labs(title = "Win Probability by Turnover %", x = "TOV%", y = "Win (0 or 1)")

ggplot(sportsref_download2, aes(x = `USG%`, y = Win)) +
  geom_jitter(width = 0.2, height = 0.05, alpha = 0.5) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"), se = FALSE) +
  labs(title = "Win Probability by Usage Rate  %", x = "USG%", y = "Win (0 or 1)")

ggplot(sportsref_download2, aes(x = `BPM`, y = Win)) +
  geom_jitter(width = 0.2, height = 0.05, alpha = 0.5) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"), se = FALSE) +
  labs(title = "Win Probability by Box Score Plus Minus", x = "BPM", y = "Win (0 or 1)")

ggplot(sportsref_download2, aes(x = Gtm, y = `AST%`, color = factor(Win))) +
  geom_line() +
  geom_point() +
  labs(title = "Assist % Over 2023–24 Season", x = "Game Number", y = "AST%") +
  scale_color_manual(values = c("0" = "red", "1" = "green"), name = "Win")

ggplot(sportsref_download2, aes(x = Gtm, y = `GmSc`, color = factor(Win))) +
  geom_line() +
  geom_point() +
  labs(title = "GameScore Over 2023–24 Season", x = "Game Number", y = "GmSc") +
  scale_color_manual(values = c("0" = "red", "1" = "green"), name = "Win")

ggplot(sportsref_download2, aes(x = Gtm, y = `TRB%`, color = factor(Win))) +
  geom_line() +
  geom_point() +
  labs(title = "Total Rebound % Over 2023–24 Season", x = "Game Number", y = "TRB%") +
  scale_color_manual(values = c("0" = "red", "1" = "green"), name = "Win")

ggplot(sportsref_download2, aes(x = Gtm, y = `TOV%`, color = factor(Win))) +
  geom_line() +
  geom_point() +
  labs(title = "Turnover % Over 2023–24 Season", x = "Game Number", y = "TOV%") +
  scale_color_manual(values = c("0" = "red", "1" = "green"), name = "Win")

ggplot(sportsref_download2, aes(x = Gtm, y = `USG%`, color = factor(Win))) +
  geom_line() +
  geom_point() +
  labs(title = "Usage Rate % Over 2023–24 Season", x = "Game Number", y = "USG%") +
  scale_color_manual(values = c("0" = "red", "1" = "green"), name = "Win")

ggplot(sportsref_download2, aes(x = Gtm, y = `BPM`, color = factor(Win))) +
  geom_line() +
  geom_point() +
  labs(title = "Box Score Plus Minues Over 2023–24 Season", x = "Game Number", y = "BPM") +
  scale_color_manual(values = c("0" = "red", "1" = "green"), name = "Win")

library(effects)
plot(allEffects(model))

install.packages("effects")
library(effects)
plot(allEffects(model))

names(sportsref_download2)[names(sportsref_download2) == "AST%"] <- "AST_pct"
names(sportsref_download2)[names(sportsref_download2) == "TRB%"] <- "TRB_pct"
names(sportsref_download2)[names(sportsref_download2) == "TOV%"] <- "TOV_pct"
names(sportsref_download2)[names(sportsref_download2) == "USG%"] <- "USG_pct"
model <- glm(Win ~ GmSc + AST_pct + TRB_pct + TOV_pct + ORtg + DRtg + BPM, data = sportsref_download2, family = "binomial")

colnames(sportsref_download2)
colnames(sportsref_download2)[colnames(sportsref_download2) == "AST%"] <- "AST_pct"
colnames(sportsref_download2)[colnames(sportsref_download2) == "TRB%"] <- "TRB_pct"
colnames(sportsref_download2)[colnames(sportsref_download2) == "TOV%"] <- "TOV_pct"
colnames(sportsref_download2)[colnames(sportsref_download2) == "USG%"] <- "USG_pct"

colnames(sportsref_download2)
model <- glm(Win ~ GmSc + AST_pct + TRB_pct + TOV_pct + ORtg + DRtg + BPM, data = luka, family = "binomial")
summary(model)
library(effects)
plot(allEffects(model))
names(sportsref_download2) <- gsub("AST%", "AST_pct", names(sportsref_download2))
names(sportsref_download2) <- gsub("TRB%", "TRB_pct", names(sportsref_download2))
names(sportsref_download2) <- gsub("TOV%", "TOV_pct", names(sportsref_download2))
names(sportsref_download2) <- gsub("USG%", "USG_pct", names(sportsref_download2))
colnames(sportsref_download2)
model <- glm(Win ~ GmSc + AST_pct + TRB_pct + TOV_pct + ORtg + DRtg + BPM, data = sportsref_download2, family = "binomial")
summary(model)
library(effects)
plot(allEffects(model))

t_test_result <- t.test(group1, group2) 
print(t_test_result)


t.test(GMSc ~ Win, data = sportsref_download2)
t.test(GMSc ~ Win, data = sportsref_download2)
str(sportsref_download2)
t.test(GMSc ~ Win, data = sportsref_download2)
head(sportsref_download2)
t.test(GmSc ~ Win, data = sportsref_download2)
summary(sportsref_download2[,c("GmSc","BPM","AST%","TRB%","TOV%","USG%","ORtg","DRtg")])
sportsref_download2 $Win <- ifelse(grepl("^W", sportsref_download2 $Result)1,0)
sportsref_download2$Win <- ifelse(grepl("^W", sportsref_download2$Result), 1, 0)
model <- glm(Win ~ GmSc + AST_percent + TRB_percent + TOV_percent + ORtg + DRtg + BPM,
             data = sportsref_download2, family = "binomial")
colnames(sportsref_download2)
colnames(sportsref_download2)[colnames(sportsref_download2) == "AST%"] <- "AST_percent"
colnames(sportsref_download2)[colnames(sportsref_download2) == "TRB%"] <- "TRB_percent"
colnames(sportsref_download2)[colnames(sportsref_download2) == "TOV%"] <- "TOV_percent"
colnames(sportsref_download2)
model <- glm(Win ~ GmSc + AST_percent + TRB_percent + TOV_percent + ORtg + DRtg + BPM,
             data = sportsref_download2, family = "binomial")
summary(model)
exp(cbind(Odds_Ratio = coef(model), confint(model)))
predicted_probs <- predict(model, type = "response")
predicted_classes <- ifelse(predicted_probs > 0.5, 1, 0)
misclassification_rate <- mean(predicted_classes != sportsref_download2$Win)
print(misclassification_rate)
predicted_probs <- predict(model, type = "response")
predicted_classes <- ifelse(predicted_probs > 0.5, 1, 0)
misclassification_rate <- mean(predicted_classes != sportsref_download2$Win)
predicted_probs <- predict(model, newdata = sportsref_download2, type = "response")
colnames(sportsref_download2)[colnames(sportsref_download2) == "AST%"] <- "AST_percent"
colnames(sportsref_download2)[colnames(sportsref_download2) == "TRB%"] <- "TRB_percent"
colnames(sportsref_download2)[colnames(sportsref_download2) == "TOV%"] <- "TOV_percent"
colnames(sportsref_download2)
predicted_probs <- predict(model, newdata = sportsref_download2, type = "response")
predicted_classes <- ifelse(predicted_probs > 0.5, 1, 0)
misclassification_rate <- mean(predicted_classes != sportsref_download2$Win)
print(paste("Misclassification Rate:", round(misclassification_rate, 4)))
table(Predicted = predicted_classes, Actual = sportsref_download2$Win)

