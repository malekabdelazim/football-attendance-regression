
if(!require("olsrr")) install.packages("olsrr")
if(!require("MASS")) install.packages("MASS")

sink("figures/output.txt", split=TRUE)

d0 = read.csv("MalekAhmeddat.csv", header=TRUE, stringsAsFactors=FALSE)
head(d0, 3)
str(d0)

# Matches whose home or away club-season has 10 or fewer players
key_home = paste(d0$season, d0$home_club_name)
key_away = paste(d0$season, d0$away_club_name)
away_used = d0$home_players_used[match(key_away, key_home)]
sum(d0$home_players_used <= 10)
sum(away_used <= 10, na.rm=TRUE)
sum(is.na(away_used))
bad = d0$home_players_used <= 10 | (!is.na(away_used) & away_used <= 10)
sum(bad)
unique(d0[d0$home_players_used <= 10, c("season","league","home_club_name","home_players_used","home_squad_value_eur")])
d1 = d0[!bad, ]
dim(d1)

# The 11 small leagues as Others
table(d1$league)
small = c("A1","BRA1","C1","KR1","MLS1","NO1","PL1","RO1","SE1","SER1","TS1")
d1$league2 = d1$league
d1$league2[d1$league %in% small] = "Others"
table(d1$league2)

df = d1[, c("attendance","home_stadium_seats","home_squad_value_eur",
            "home_top_player_value_eur","away_squad_value_eur","away_top_player_value_eur")]
cat("\nThe column means are:\n")
print(colMeans(df))
cat("\nThe correlation matrix of the columns is:\n")
print(cor(df))

dfs = as.data.frame(scale(df))
names(dfs) = c("attend","seats","h_squad","h_top","a_squad","a_top")
windows(width=10, height=6)
boxplot(dfs, pch=".")
savePlot("figures/01_boxplots_standardized.png", type="png")
windows(width=14, height=8)
op <- par(mfrow = c(2,3))
for(j in 1:6) hist(df[,j], breaks=60, xlab=names(df)[j], main=paste("Histogram of", names(df)[j]))
par(op)
savePlot("figures/02_histograms.png", type="png")
windows(); source("Panel.cor.R")
pairs(dfs, pch=".", lower.panel=panel.cor, gap=0)
savePlot("figures/03_scatterplot_matrix.png", type="png")

windows(width=14, height=7)
op <- par(mar=c(9,4,2,1), mfrow=c(1,3))
boxplot(d1$attendance ~ d1$league2, las=2, pch=".", xlab="", ylab="attendance")
boxplot(d1$attendance ~ d1$weekday, las=2, pch=".", xlab="", ylab="attendance")
boxplot(d1$attendance ~ d1$month,   las=2, pch=".", xlab="", ylab="attendance")
par(op)
savePlot("figures/04_attendance_by_category.png", type="png")


# Indicators: GB1, Saturday and February are the base categories
levL = levels(factor(d1$league2)); levL = levL[levL != "GB1"]
for(L in levL){
  df = cbind(df, as.numeric(d1$league2 == L))
  names(df)[ncol(df)] = L
}
levW = levels(factor(d1$weekday)); levW = levW[levW != "Saturday"]
for(L in levW){
  df = cbind(df, as.numeric(d1$weekday == L))
  names(df)[ncol(df)] = L
}
levM = levels(factor(d1$month)); levM = levM[levM != "February"]
for(L in levM){
  df = cbind(df, as.numeric(d1$month == L))
  names(df)[ncol(df)] = L
}
dim(df)

# Model 1
reg1 = lm(attendance ~ ., data=df)
summary(reg1)
anova(reg1)

n = nrow(df)
p = reg1$rank - 1
yhat = fitted(reg1)
e = reg1$resid
IStudRes = rstandard(reg1)
EStudRes = rstudent(reg1)
sum(yhat <= 0)

windows()
op <- par(mfrow = c(2,2))
hist(IStudRes, xlab="IStudRes", breaks=60)
qqnorm(IStudRes, ylab="IStudRes", pch=".")
qqline(IStudRes, datax=FALSE, distribution=qnorm, probs=c(0.25,0.75), qtype=7)
plot(rstandard(reg1), pch=".", xlab="Index", ylab="IStudRes")
plot(reg1$fitted, IStudRes, pch=".", xlab="Fitted Values", ylab="IStudres")
par(op)
savePlot("figures/05_model1_residuals.png", type="png")

windows(width=14, height=8)
op <- par(mfrow = c(2,3))
for(j in 1:5){
  plot(df[,j+1], IStudRes, pch=".", xlab=names(df)[j+1],
       main=paste("Plot of IStudRes v.", names(df)[j+1]), ylab="IStudRes")
}
par(op)
savePlot("figures/06_model1_resid_vs_x.png", type="png")

# Ladder of transformation for attendance
lambda = c(-2,-1.5,-1,-0.5,0,0.5,1,1.5,2)
s = {}
windows(width=12, height=12)
op <- par(mfrow = c(3,3))
for(i in 1:length(lambda)){
  df1 = df
  df1$attendance = df$attendance^lambda[i]
  if(lambda[i]==0) df1$attendance = log(df$attendance)
  reg = lm(attendance ~ ., data=df1)
  plot(reg$fitted, rstandard(reg), pch=".", main=lambda[i], xlab="Fitted Values", ylab="IStudRes")
  s[i] = cor(df1$attendance, reg$fitted)
}
par(op)
savePlot("figures/07_ladder_attendance.png", type="png")
cbind(lambda, s)

# Model 2: square root of attendance
df2 = df
df2$attendance = sqrt(df$attendance)
names(df2)[1] = "sqrtAtt"
reg2 = lm(sqrtAtt ~ ., data=df2)
summary(reg2)

IStudRes2 = rstandard(reg2)
windows()
op <- par(mfrow = c(2,2))
hist(IStudRes2, xlab="IStudRes", breaks=60)
qqnorm(IStudRes2, ylab="IStudRes", pch=".")
qqline(IStudRes2, datax=FALSE, distribution=qnorm, probs=c(0.25,0.75), qtype=7)
plot(rstandard(reg2), pch=".", xlab="Index", ylab="IStudRes")
plot(reg2$fitted, IStudRes2, pch=".", xlab="Fitted Values", ylab="IStudres")
par(op)
savePlot("figures/08_model2_residuals.png", type="png")

windows(width=14, height=8)
op <- par(mfrow = c(2,3))
for(j in 1:5){
  plot(df2[,j+1], IStudRes2, pch=".", xlab=names(df2)[j+1],
       main=paste("Plot of IStudRes v.", names(df2)[j+1]), ylab="IStudRes")
}
par(op)
savePlot("figures/09_model2_resid_vs_x.png", type="png")

# Ladder of transformation for each predictor
s = matrix(0, length(lambda), 5)
for(i in 1:length(lambda)){   # I asked AI to help me with this line
  for(j in 1:5){
    x = df[,j+1]^lambda[i]
    if(lambda[i]==0) x = log(df[,j+1])
    s[i,j] = abs(cor(df2$sqrtAtt, x))
  }
}
colnames(s) = c("seats","h_squad","h_top","a_squad","a_top")
round(cbind(lambda, s), 3)
windows(width=14, height=8)
op <- par(mfrow = c(2,3))
for(j in 1:5) plot(lambda, s[,j], pch=19, main=colnames(s)[j], ylab="|r|")
par(op)
savePlot("figures/10_ladder_predictors.png", type="png")

# Model 3: square root of seats, log of the four value variables
df3 = df2
df3$home_stadium_seats        = sqrt(df2$home_stadium_seats)
df3$home_squad_value_eur      = log(df2$home_squad_value_eur)
df3$home_top_player_value_eur = log(df2$home_top_player_value_eur)
df3$away_squad_value_eur      = log(df2$away_squad_value_eur)
df3$away_top_player_value_eur = log(df2$away_top_player_value_eur)
reg3 = lm(sqrtAtt ~ ., data=df3)
summary(reg3)
sum(reg3$fitted <= 0)

IStudRes3 = rstandard(reg3)
windows()
op <- par(mfrow = c(2,2))
hist(IStudRes3, xlab="IStudRes", breaks=60)
qqnorm(IStudRes3, ylab="IStudRes", pch=".")
qqline(IStudRes3, datax=FALSE, distribution=qnorm, probs=c(0.25,0.75), qtype=7)
plot(rstandard(reg3), pch=".", xlab="Index", ylab="IStudRes")
plot(reg3$fitted, IStudRes3, pch=".", xlab="Fitted Values", ylab="IStudres")
par(op)
savePlot("figures/11_model3_residuals.png", type="png")

windows(width=14, height=8)
op <- par(mfrow = c(2,3))
for(j in 1:5){
  plot(df3[,j+1], IStudRes3, pch=".", xlab=names(df3)[j+1],
       main=paste("Plot of IStudRes v.", names(df3)[j+1]), ylab="IStudRes")
}
par(op)
savePlot("figures/12_model3_resid_vs_x.png", type="png")

u = d1$league == "UKR1"
windows(width=14, height=6)
op <- par(mfrow = c(1,2))
plot(d1$season, IStudRes3, pch=".", xlab="Season", ylab="IStudRes")
plot(d1$season[u], IStudRes3[u], pch=19, cex=0.5, xlab="Season (UKR1 only)", ylab="IStudRes")
par(op)
savePlot("figures/13_model3_resid_by_season.png", type="png")

# Model 4: indicators for seasons 2020 and 2021 and for UKR1 from 2023
S2020 = as.numeric(d1$season == 2020)
S2021 = as.numeric(d1$season == 2021)
UKR1_late = df3[,"UKR1"] * as.numeric(d1$season >= 2023)
sum(S2020); sum(S2021); sum(UKR1_late)
df4 = cbind(df3, S2020, S2021, UKR1_late)
reg4 = lm(sqrtAtt ~ ., data=df4)
summary(reg4)

SSE_RM = sum(reg3$resid^2); SSE_FM = sum(reg4$resid^2); q = reg3$df - reg4$df
F = ((SSE_RM - SSE_FM)/q)/(SSE_FM/reg4$df); F
pv = pf(F, q, reg4$df, lower.tail=FALSE)
cat("P-Value for the F-test is:", pv, "\n")

IStudRes4 = rstandard(reg4)
windows()
op <- par(mfrow = c(2,2))
hist(IStudRes4, xlab="IStudRes", breaks=60)
qqnorm(IStudRes4, ylab="IStudRes", pch=".")
qqline(IStudRes4, datax=FALSE, distribution=qnorm, probs=c(0.25,0.75), qtype=7)
plot(rstandard(reg4), pch=".", xlab="Index", ylab="IStudRes")
plot(reg4$fitted, IStudRes4, pch=".", xlab="Fitted Values", ylab="IStudres")
par(op)
savePlot("figures/14_model4_residuals.png", type="png")
windows()
plot(d1$season, IStudRes4, pch=".", xlab="Season", ylab="IStudRes")
savePlot("figures/15_model4_resid_by_season.png", type="png")

# Weekday x month: residuals against the weekday-month combination
table(d1$weekday, d1$month)
Cell = factor(paste(d1$weekday, d1$month))
levels(Cell)
windows(width=16, height=7)
plot(as.numeric(Cell), IStudRes4, pch=".", xlab="Weekday-month combination (coded 1-82)", ylab="IStudRes")
abline(h=0)
savePlot("figures/16_weekday_month.png", type="png")


# Model 5: league x square root of seats, both value and seats centered
df5 = df4
df5$home_stadium_seats = df4$home_stadium_seats - mean(df4$home_stadium_seats)   # I asked AI to help me with this line
df5$home_squad_value_eur = df4$home_squad_value_eur - mean(df4$home_squad_value_eur)   # I asked AI to help me with this line
for(L in levL){
  df5 = cbind(df5, df4[,L] * df5$home_stadium_seats)
  names(df5)[ncol(df5)] = paste(L, "_seats", sep="")
}
reg5 = lm(sqrtAtt ~ ., data=df5)
summary(reg5)

SSE_RM = sum(reg4$resid^2); SSE_FM = sum(reg5$resid^2); q = reg4$df - reg5$df
F = ((SSE_RM - SSE_FM)/q)/(SSE_FM/reg5$df); F
pv = pf(F, q, reg5$df, lower.tail=FALSE)
cat("P-Value for the F-test is:", pv, "\n")

# Model 6: league x log home squad value
df6 = df5
for(L in levL){
  df6 = cbind(df6, df4[,L] * df5$home_squad_value_eur)
  names(df6)[ncol(df6)] = paste(L, "_hsquad", sep="")
}
reg6 = lm(sqrtAtt ~ ., data=df6)
summary(reg6)

SSE_RM = sum(reg5$resid^2); SSE_FM = sum(reg6$resid^2); q = reg5$df - reg6$df
F = ((SSE_RM - SSE_FM)/q)/(SSE_FM/reg6$df); F
pv = pf(F, q, reg6$df, lower.tail=FALSE)
cat("P-Value for the F-test is:", pv, "\n")

# Residual spread of Model 6 by league, with seasons 2020 and 2021 as their own groups
# I asked AI to help me with this block
IStudRes6 = rstandard(reg6)
Group = d1$league2
Group[d1$season == 2020] = "2020"
Group[d1$season == 2021] = "2021"
table(Group)
windows(width=14, height=6)
op <- par(mar=c(6,4,2,1))
boxplot(IStudRes6 ~ Group, las=2, pch=".", xlab="", ylab="IStudRes")
abline(h=0)
par(op)
savePlot("figures/17_model6_resid_by_group.png", type="png")

# Weights (book Section 8.4): c^2 = group residual variance / overall residual variance
# I asked AI to help me with this block
n = nrow(df6)
e6 = reg6$resid
levG = levels(factor(Group))
c2 = rep(0, length(levG))
for(i in 1:length(levG)){
  eg = e6[Group == levG[i]]
  c2[i] = (sum(eg^2)/(length(eg)-1)) / (sum(e6^2)/(n-1))
}
names(c2) = levG
round(cbind(c=sqrt(c2), weight=1/c2), 3)
w = 1/c2[Group]

# Model 7: Model 6 fitted by weighted least squares
reg7 = lm(sqrtAtt ~ ., data=df6, weights=w)   # I asked AI to help me with this line
summary(reg7)

# Top-player values in the weighted model
# I asked AI to help me with this block
tops = c("home_top_player_value_eur","away_top_player_value_eur","home_squad_value_eur","away_squad_value_eur")
df8 = df6[, !(names(df6) %in% c("home_top_player_value_eur","away_top_player_value_eur"))]
reg8 = lm(sqrtAtt ~ ., data=df8, weights=w)
SSE_RM = sum(w*reg8$resid^2); SSE_FM = sum(w*reg7$resid^2); q = reg8$df - reg7$df
F = ((SSE_RM - SSE_FM)/q)/(SSE_FM/reg7$df); F
pv = pf(F, q, reg7$df, lower.tail=FALSE)
cat("P-Value for the F-test is:", pv, "\n")
summary(reg7)$r.squared - summary(reg8)$r.squared

quiet = Group %in% names(c2)[c2 < 1]
regQ = lm(sqrtAtt ~ ., data=df6[quiet, ])
regN = lm(sqrtAtt ~ ., data=df6[!quiet, ])
round(cbind(summary(reg6)$coef[tops,1:2], summary(reg7)$coef[tops,1:2]), 3)
round(cbind(summary(regQ)$coef[tops,1:2], summary(regN)$coef[tops,1:2]), 3)
round(cbind(summary(reg8)$coef[3:4,1:2]), 3)

# Final model: weighted, without the top-player values
summary(reg8)
anova(reg8)
sum(reg8$fitted <= 0)
1 - sum(reg8$resid^2)/sum((df8$sqrtAtt - mean(df8$sqrtAtt))^2)   # I asked AI to help me with this line

b = reg8$coef
slopes = cbind(b["home_stadium_seats"] + c(0, b[paste(levL, "_seats", sep="")]),   # I asked AI to help me with this line
               b["home_squad_value_eur"] + c(0, b[paste(levL, "_hsquad", sep="")]))
rownames(slopes) = c("GB1", levL)
round(slopes, 3)

# Each group dropped from the final model
# I asked AI to help me with this block
SSE_FM = sum(w*reg8$resid^2)
dropL = c(levL, paste(levL, "_seats", sep=""), paste(levL, "_hsquad", sep=""))
regRM = lm(sqrtAtt ~ ., data=df8[, !(names(df8) %in% dropL)], weights=w)
SSE_RM = sum(w*regRM$resid^2); q = regRM$df - reg8$df
F = ((SSE_RM - SSE_FM)/q)/(SSE_FM/reg8$df); F
pv = pf(F, q, reg8$df, lower.tail=FALSE)
cat("P-Value for the F-test is:", pv, "\n")

regRM = lm(sqrtAtt ~ ., data=df8[, !(names(df8) %in% paste(levL, "_seats", sep=""))], weights=w)
SSE_RM = sum(w*regRM$resid^2); q = regRM$df - reg8$df
F = ((SSE_RM - SSE_FM)/q)/(SSE_FM/reg8$df); F
pv = pf(F, q, reg8$df, lower.tail=FALSE)
cat("P-Value for the F-test is:", pv, "\n")

regRM = lm(sqrtAtt ~ ., data=df8[, !(names(df8) %in% paste(levL, "_hsquad", sep=""))], weights=w)
SSE_RM = sum(w*regRM$resid^2); q = regRM$df - reg8$df
F = ((SSE_RM - SSE_FM)/q)/(SSE_FM/reg8$df); F
pv = pf(F, q, reg8$df, lower.tail=FALSE)
cat("P-Value for the F-test is:", pv, "\n")

regRM = lm(sqrtAtt ~ ., data=df8[, !(names(df8) %in% levW)], weights=w)
SSE_RM = sum(w*regRM$resid^2); q = regRM$df - reg8$df
F = ((SSE_RM - SSE_FM)/q)/(SSE_FM/reg8$df); F
pv = pf(F, q, reg8$df, lower.tail=FALSE)
cat("P-Value for the F-test is:", pv, "\n")

regRM = lm(sqrtAtt ~ ., data=df8[, !(names(df8) %in% levM)], weights=w)
SSE_RM = sum(w*regRM$resid^2); q = regRM$df - reg8$df
F = ((SSE_RM - SSE_FM)/q)/(SSE_FM/reg8$df); F
pv = pf(F, q, reg8$df, lower.tail=FALSE)
cat("P-Value for the F-test is:", pv, "\n")

regRM = lm(sqrtAtt ~ ., data=df8[, !(names(df8) %in% c("S2020","S2021","UKR1_late"))], weights=w)
SSE_RM = sum(w*regRM$resid^2); q = regRM$df - reg8$df
F = ((SSE_RM - SSE_FM)/q)/(SSE_FM/reg8$df); F
pv = pf(F, q, reg8$df, lower.tail=FALSE)
cat("P-Value for the F-test is:", pv, "\n")

# Collinearity
ols_coll_diag(reg4)$vif_t[1:5, ]   # I asked AI to help me with this line
reg8u = lm(sqrtAtt ~ ., data=df8)   # I asked AI to help me with this line
coll = ols_coll_diag(reg8u)
coll$vif_t
x = df8[,-1]; x = as.matrix(x)
R = cor(x); e = eigen(R)
round(e$val, 5)
round(sqrt(e$val[1]/e$val), 1)
sum(sqrt(e$val[1]/e$val) > 10); sum(sqrt(e$val[1]/e$val) > 30)

# Principal components regression
dfz = scale(df8)
dfz = as.data.frame(dfz)
reg8z = lm(sqrtAtt ~ ., data=dfz)
x = dfz[,-1]; x = as.matrix(x)
R = cor(x); e = eigen(R)
V = e$vec
C = x %*% V
regpc = lm(dfz[,1] ~ C)
summary(regpc)
k = sum(sqrt(e$val[1]/e$val) <= 10); k   # I asked AI to help me with this line
alpha = regpc$coef[2:(k+1)]
beta = V[,1:k] %*% alpha
yhat = x %*% beta
round(cbind(reg8z$coef[-1], beta), 4)
summary(reg8z)$r.squared
cor(dfz[,1], yhat)^2

# Final model: verifying assumptions
p = reg8$rank - 1
IStudRes8 = rstandard(reg8)
windows()
op <- par(mfrow = c(2,2))
hist(IStudRes8, xlab="IStudRes", breaks=60)
qqnorm(IStudRes8, ylab="IStudRes", pch=".")
qqline(IStudRes8, datax=FALSE, distribution=qnorm, probs=c(0.25,0.75), qtype=7)
plot(rstandard(reg8), pch=".", xlab="Index", ylab="IStudRes")
plot(reg8$fitted, IStudRes8, pch=".", xlab="Fitted Values", ylab="IStudres")
par(op)
savePlot("figures/18_final_residuals.png", type="png")

xs = c("home_stadium_seats","home_squad_value_eur","away_squad_value_eur")
windows(width=14, height=5)
op <- par(mfrow = c(1,3))
for(j in 1:3){
  plot(df4[,xs[j]], IStudRes8, pch=".", xlab=xs[j],
       main=paste("Plot of IStudRes v.", xs[j]), ylab="IStudRes")
}
par(op)
savePlot("figures/19_final_resid_vs_x.png", type="png")

League = as.numeric(factor(d1$league2))
Weekday = as.numeric(factor(d1$weekday))
Month = as.numeric(factor(d1$month))
levels(factor(d1$league2)); levels(factor(d1$weekday)); levels(factor(d1$month))
windows(width=14, height=10)
op <- par(mfrow = c(2,2))
plot(League, IStudRes8, pch=".", xlab="League (coded 1-15)", ylab="IStudRes")
plot(Weekday, IStudRes8, pch=".", xlab="Weekday (coded 1-7)", ylab="IStudRes")
plot(Month, IStudRes8, pch=".", xlab="Month (coded 1-12)", ylab="IStudRes")
plot(d1$season, IStudRes8, pch=".", xlab="Season", ylab="IStudRes")
par(op)
savePlot("figures/20_final_resid_by_category.png", type="png")

windows(width=14, height=6)
op <- par(mar=c(6,4,2,1))
boxplot(IStudRes8 ~ Group, las=2, pch=".", xlab="", ylab="IStudRes")   # I asked AI to help me with this line
abline(h=0)
par(op)
savePlot("figures/21_final_resid_by_group.png", type="png")

# Influence (Hadi's measure from the weighted residuals)
# I asked AI to help me with this block
h = ols_leverage(reg8)
ew = weighted.residuals(reg8)
dd = ew/sqrt(sum(ew^2))
pot = h/(1-h)
res = (p+1)/(1-h) * dd^2/(1-dd^2)
hadi = pot + res

windows()
op <- par(mfrow = c(2,2))
plot(cooks.distance(reg8), pch=".", xlab="Index", ylab="Cook's Distance")
plot(h, pch=".", xlab="Index", ylab="Leverage Values")
abline(h=2*(p+1)/n)
plot(hadi, pch=".", ylab="Hadi's Influence")
plot(res, pot, pch=".", xlab="Residuals", ylab="Potential")
title("Potential-Residual Plot")
par(op)
savePlot("figures/22_final_influence.png", type="png")

2*(p+1)/n
max(cooks.distance(reg8))
table(h > 2*(p+1)/n, abs(IStudRes8) > 3)

windows()
plot(res, pot, pch=".", xlab="Residuals", ylab="Potential")
idx = identify(res, pot, labels=1:n)
savePlot("figures/23_final_PR_identified.png", type="png")
d1[idx, c("date","league","home_club_name","away_club_name","attendance","home_stadium_seats")]

# Same club over time
# I asked AI to help me with this block
o = order(d1$home_club_name, d1$date)
r = IStudRes8[o]
club = d1$home_club_name[o]
same = club[-1] == club[-n]
cor(r[-1][same], r[-n][same])
clubs = c("Celtic FC","Ajax Amsterdam","Galatasaray","Olympique Lyon")
windows(width=14, height=10)
op <- par(mfrow = c(4,1))
for(k in clubs){
  m = club == k
  plot(r[m], type="b", pch=20, cex=0.5, xlab="Home matches in date order", ylab="IStudRes", main=k)
  abline(h=0)
  abline(v=which(diff(d1$season[o][m]) != 0) + 0.5, col="grey")
}
par(op)
savePlot("figures/24_club_runs.png", type="png")

# Seats and valuation dates
# I asked AI to help me with this block
length(unique(d1$home_club_name))
nrow(unique(d1[, c("home_club_name","home_stadium_seats")]))
sum(d1$attendance > d1$home_stadium_seats)
sum(d1$attendance > 1.1*d1$home_stadium_seats)
aggregate(attendance ~ season, data=d1[d1$home_club_name == "Tottenham Hotspur", ], max)
early = d1$month == "July" | (d1$month == "August" & substr(d1$date, 9, 10) < "31")
sum(early)

# Outliers kept vs removed
# I asked AI to help me with this block
out = abs(IStudRes8) > 3
sum(out)
table(d1$season[out])
table(d1$league2[out])
df8o = df8[!out, ]
Go = Group[!out]
reg8ou = lm(sqrtAtt ~ ., data=df8o)
eo = reg8ou$resid
no = nrow(df8o)
c2o = rep(0, length(levG))
for(i in 1:length(levG)){
  eg = eo[Go == levG[i]]
  c2o[i] = (sum(eg^2)/(length(eg)-1)) / (sum(eo^2)/(no-1))
}
names(c2o) = levG
wo = 1/c2o[Go]
reg8o = lm(sqrtAtt ~ ., data=df8o, weights=wo)
summary(reg8o)
se = summary(reg8)$coef[,2]
round(cbind(reg8$coef, se, reg8o$coef, summary(reg8o)$coef[,2], (reg8o$coef - reg8$coef)/se), 3)

IStudRes8o = rstandard(reg8o)
windows()
op <- par(mfrow = c(2,2))
hist(IStudRes8o, xlab="IStudRes", breaks=60)
qqnorm(IStudRes8o, ylab="IStudRes", pch=".")
qqline(IStudRes8o, datax=FALSE, distribution=qnorm, probs=c(0.25,0.75), qtype=7)
plot(rstandard(reg8o), pch=".", xlab="Index", ylab="IStudRes")
plot(reg8o$fitted, IStudRes8o, pch=".", xlab="Fitted Values", ylab="IStudres")
par(op)
savePlot("figures/25_no_outliers_residuals.png", type="png")

sink()
