###Morphometrics-----
Ele_Morph <- read.csv('~/Morphometrics Query.txt')

Ele_Morph$Sex[Ele_Morph$Sex==""] <- NA
Ele_Morph$est <- as.factor(Ele_Morph$Estimated)

library(dplyr)
Ele_Morph <- Ele_Morph %>% filter(ele_id != '?')
Ele_Morph <- Ele_Morph %>% filter(ele_id != 'UB11')
Ele_Morph <- Ele_Morph %>% filter(ele_id != 'UB12')
Ele_Morph <- Ele_Morph %>% filter(ele_id != 'UB13')
Ele_Morph <- Ele_Morph %>% filter(ele_id != 'UB14')
Ele_Morph <- Ele_Morph %>% filter(ele_id != 'UB15')
Ele_Morph <- Ele_Morph %>% filter(ele_id != 'UB16')
Ele_Morph <- Ele_Morph %>% filter(ele_id != 'UID23')
Ele_Morph <- Ele_Morph %>% filter(Age != 'NA')


library(ggplot2)
###Back Length Growth Curve----
female<- function(x)95.34 + (245.5 - 95.34) * (1 - exp(-0.1408*x))
f_2 <- function(x)245.5 - (245.5 - 95.34) * (exp(-0.1408*x))
male<- function(x)106.2 + (307.0 - 106.2) * (1 - exp(-0.078*x))

bl_d <- ggplot(data=Ele_Morph, aes(x=Age,y=b_length_cm, fill=Sex, color=Sex)) +
  geom_point(size = 2.5, aes(shape=est)) +
  geom_smooth(alpha=0.1, linewidth=.5, method="glm", formula=y~log(x), fullrange=FALSE)+
  geom_function(fun = female, color="red", linetype=2)+
  geom_function(fun = male, color="blue", linetype=2)+
  scale_x_continuous(limit=c(0,60))+
  scale_y_continuous(limit=c(100,400))+
  labs(x="Age (years)", y="Back Length (cm)")+
  scale_color_manual(values=c("red3","blue3"),labels=c("Female","Male"))+
  scale_fill_manual(values=c("red","blue"),labels=c("Female","Male"))+
  scale_shape_manual(values = c(20, 18), name = "Age Estimated", labels =c("No", "Yes")) +
  theme_classic()
bl_d

ggplot(data=Ele_Morph, aes(x=Age,y=b_length_cm, fill=Sex, color=Sex)) +
  geom_point(size = 2.5, aes(shape=est)) +
  geom_smooth(alpha=0.1, linewidth=.5, method="glm", formula=y~x, fullrange=FALSE)+
  scale_x_continuous(trans = "log10")+
  scale_y_continuous(trans = "log10")+
  labs(x="Age (years)", y="Back Length (cm)")+
  scale_color_manual(values=c("red3","blue3"),labels=c("Female","Male"))+
  scale_fill_manual(values=c("red","blue"),labels=c("Female","Male"))+
  scale_shape_manual(values = c(20, 18), name = "Age Estimated", labels =c("No", "Yes")) +
  theme_classic() 

###Shoulder Height Growth Curve----
f_s<- function(x)96.9 + (230.2 - 96.9) * (1 - exp(-0.15*x))
m_s<- function(x)105.4 + (316.6 - 105.4) * (1 - exp(-0.066*x))
f_x<- function(x)x

sh_s <- ggplot(data=Ele_Morph, aes(x=Age,y=s_height_cm, color=Sex, fill=Sex)) +
  geom_point(size=2) +
  geom_smooth(alpha=0.1, linewidth=.5, method="glm", formula = y ~ log(x), fullrange=FALSE)+
  geom_function(fun = f_s, color="red", linetype=2)+
  geom_function(fun = m_s, color="blue", linetype=2)+
  scale_x_continuous(limit=c(0,60))+
  scale_y_continuous(limit=c(100,400))+
  labs(x="Age (years)", y="Shoulder Height (cm)")+
  scale_color_manual(values=c("red3","blue3"),labels=c("Female","Male"))+
  scale_fill_manual(values=c("red","blue"),labels=c("Female","Male"))+
  theme_classic()
sh_s

###Back Length vs. Shoulder Length----
ggplot(data = Ele_Morph, aes (x=s_height_cm, y=bl_side_cm)) +
  geom_point(size=2, color="black") +
  geom_smooth(alpha=0.1, linewidth=.5, method="glm", color="black", fill="black")+
  geom_function(fun = f_x, color="black", linetype=2) +
  labs(x="Shoulder Height (cm)", y="Back Length (cm)")+
  theme_bw()

###Back Length vs. Shoulder Height----
ggplot(data = Ele_Morph, aes (x=s_height_cm, y=b_length_cm)) +
  geom_point(size=2, color="black") +
  geom_smooth(alpha=0.1, linewidth=.5, method="glm", color="black", fill="black")+
  geom_function(fun = f_x, color="black", linetype=2) +
  labs(x="Shoulder Height (cm)", y="Back Length (cm)")+
  theme_classic()

###Back Length vs. Back Length----
ggplot(data = Ele_Morph, aes (x=b_length_cm, y=bl_side_cm)) +
  geom_point(size=2, color="black") +
  geom_smooth(alpha=0.1, linewidth=.5, method="glm", color="black", fill="black")+
  geom_function(fun = f_x, color="black", linetype=2) +
  labs(x="Back Length (cm)", y="Back Length Side (cm)")+
  theme_classic()

M_mean <- Ele_Morph %>%
  group_by(ele_id) %>%
  summarise(length = mean(b_length_cm),
            age = mean(Age),
            height = mean(s_height_cm),
            b_side = mean(bl_side_cm),
            n = n(),
            sex = first(Sex),
            est = first(est))

ggplot(data = M_mean, aes (x=length, y=b_side)) +
  geom_point(size=2, color="black") +
  geom_smooth(alpha=0.1, linewidth=.5, method="glm", color="black", fill="black")+
  geom_function(fun = f_x, color="black", linetype=2) +
  labs(x="Back Length (cm)", y="Back Length Side (cm)")+
  theme_classic()

###Back Length from Side----
bl_s <- ggplot(data=Ele_Morph, aes(x=Age,y=bl_side_cm, color=Sex, fill=Sex)) +
  geom_point(size=2) +
  geom_smooth(alpha=0.1, linewidth=.5, method="glm", formula=y~log(x), fullrange=TRUE)+
  geom_function(fun = female, color="red", linetype=2)+
  geom_function(fun = male, color="blue", linetype=2)+
  scale_x_continuous(limit=c(0,60))+
  scale_y_continuous(limit=c(100,400))+
  labs(x="Age (years)", y="Back Leghth Side (cm)")+
  scale_color_manual(values=c("red3","blue3"),labels=c("Female","Male"))+
  scale_fill_manual(values=c("red","blue"),labels=c("Female","Male"))+
  theme_classic()
bl_s

library(ggpubr)
ggarrange(bl_d, sh_s, nrow=1, common.legend = TRUE, legend="right")

library(dplyr)
bl_mean <- Ele_Morph %>%
  group_by(ele_id) %>%
  summarise(length = mean(b_length_cm),
            age = mean(Age),
            n = n(),
            sd = sd(b_length_cm),
            sex = first(Sex),
            est = first(est))

bl_mean

bl2 <- ggplot(data=bl_mean, aes(x=age,y=length, fill=sex, color=sex)) +
  geom_point(size=2.5, aes(shape=est)) +
  geom_smooth(alpha=0.1, linewidth=.5, method="glm", formula=y~log(x), fullrange=TRUE)+
  geom_function(fun = female, color="red", linetype=2)+
  geom_function(fun = male, color="blue", linetype=2)+
  scale_x_continuous(limit=c(0,60))+
  scale_y_continuous(limit=c(100,400))+
  labs(x="Age (years)", y="Back Length (cm)")+
  scale_color_manual(values=c("red3","blue3"),labels=c("Female","Male"))+
  scale_fill_manual(values=c("red","blue"),labels=c("Female","Male"))+ 
  scale_shape_manual(values = c(20, 18), name = "Age Estimated", labels =c("No", "Yes")) +
  geom_errorbar(linewidth = 0.8, aes(ymin = length-sd/sqrt(n), ymax = length+sd/sqrt(n),  width=0.4)) +
  theme_classic()
bl2
bl_d

sh_mean <- Ele_Morph %>%
  group_by(ele_id) %>%
  summarise(height = mean(s_height_cm),
            age = mean(Age),
            n = n(),
            sd = sd(s_height_cm),
            sex = first(Sex),
            est = first(est))
sh_mean

sh2 <- ggplot(data=sh_mean, aes(x=age,y=height, color=sex, fill=sex)) +
  geom_point(size=2) +
  geom_smooth(alpha=0.1, linewidth=.5, method="glm", formula = y ~ log(x), fullrange=TRUE)+
  geom_function(fun = f_s, color="red", linetype=2)+
  geom_function(fun = m_s, color="blue", linetype=2)+
  scale_x_continuous(limit=c(0,60))+
  scale_y_continuous(limit=c(100,400))+
  labs(x="Age (years)", y="Shoulder Height (cm)")+
  scale_color_manual(values=c("red3","blue3"),labels=c("Female","Male"))+
  scale_fill_manual(values=c("red","blue"),labels=c("Female","Male"))+
  geom_errorbar(linewidth = 0.8, aes(ymin = height-sd/sqrt(n), ymax = height+sd/sqrt(n),  width=0.4)) +
  theme_classic()
sh2
sh_s

by <- Ele_Morph %>%
  group_by(ele_id)
by

lh_mean <- Ele_Morph %>%
  group_by(ele_id) %>%
  summarise(length = mean(b_length_cm),
            height = mean(s_height_cm),
            age = mean(Age),
            n = n(),
            sd_h = sd(s_height_cm),
            sd_l = sd(b_length_cm),
            sex = first(Sex))
lh_mean

ggplot(data = lh_mean, aes (x=height, y=length)) +
  geom_point(size=2, color="black") +
  geom_smooth(alpha=0.1, linewidth=.5, method="glm", color="black", fill="black")+
  geom_function(fun = f_x, color="black", linetype=2) +
  labs(x="Shoulder Height (cm)", y="Back Length (cm)")+
  theme_classic()


###Growth Curves ----
library(FSA)
library(FSAdata)
EM_m <- subset(Ele_Morph, Ele_Morph$Sex=="M")
EM_m <- subset(EM_m, !is.na(EM_m$b_length_cm))
EM_f <- subset(Ele_Morph, Ele_Morph$Sex=="F")
EM_f <- subset(EM_f, !is.na(EM_f$b_length_cm))

plot(EM_m$b_length_cm~EM_m$Age)
plot(EM_f$b_length_cm~EM_f$Age)


library(car)
vbmod <- b_length_cm ~ Linf * (1 - exp(-K * (Age - t0)))
f.starts <- vbStarts(b_length_cm~Age, data=EM_f)
m.starts <- vbStarts(b_length_cm~Age, data=EM_m)
mymod.f <- nls(vbmod, data = EM_f, start = f.starts)
mymod.m <- nls(vbmod, data = EM_m, start = m.starts)
summary(mymod.f)
summary(mymod.m)
pred.f <- predict(mymod.f)
pred.m <- predict(mymod.m)

vbO <- vbFuns("typical")
vb_fit_f <- nls(b_length_cm~vbO(Age,Linf,K, t0), data=EM_f, start=f.starts)
vb_fit_m <- nls(b_length_cm~vbO(Age,Linf,K, t0), data=EM_m, start=m.starts)

library(nlstools)
boot_fit_f <- nlsBoot(vb_fit_f)
boot_fit_m <- nlsBoot(vb_fit_m)
boot_fit_f$estiboot

boot_preds_f <- data.frame(
  predict(boot_fit_f, vbO, t = sort(unique(EM_f$Age))))
boot_preds_m <- data.frame(
  predict(boot_fit_m, vbO, t = sort(unique(EM_m$Age))))
names(boot_preds_f) <- c("Age", "fit", "lwr", "upr")
names(boot_preds_m) <- c("Age", "fit", "lwr", "upr")
EMf_preds <- merge(EM_f, boot_preds_f, by = "Age")
EMm_preds <- merge(EM_m, boot_preds_m, by = "Age")

library(ggplot2)
EMf <- ggplot(EMf_preds, aes(x = Age, y = b_length_cm)) +
  geom_jitter(width = 0.1, alpha = 0.15, size = 2) +
  geom_line(aes(y = fit)) +
  geom_ribbon(
    aes(x = Age, ymin = lwr, ymax = upr, color = NULL), alpha = 0.3) +
  xlab("Age (years)") +
  ylab("Total length (mm)") +
  theme_bw()

Emm <- ggplot(EMm_preds, aes(x = Age, y = b_length_cm)) +
  geom_jitter(width = 0.1, alpha = 0.15, size = 2) +
  geom_line(aes(y = fit)) +
  geom_ribbon(
    aes(x = Age, ymin = lwr, ymax = upr, color = NULL), alpha = 0.3) +
  xlab("Age (years)") +
  ylab("Total length (mm)") +
  theme_bw()

library(ggpubr)
ggarrange(EMf, Emm)

makeVBEqnLabel <- function(fit) {
  # Isolate coefficients (and control decimals)
  cfs <- coef(fit)
  Linf <- formatC(cfs[["Linf"]],format="f",digits=1)
  K <- formatC(cfs[["K"]],format="f",digits=3)
  # Handle t0 differently because of minus in the equation
  t0 <- cfs[["t0"]]
  t0 <- paste0(ifelse(t0<0,"+","-"),formatC(abs(t0),format="f",digits=3))
  # Put together and return
  paste0("L(a)==",Linf,"-(",Linf,"-",L0,")~bgroup('('e^{-",K,"~(a)},')')")
}

library(ggplot2)
ggplot() +
  geom_jitter(EMf_preds, width = 0.1, size = 2, stroke = 1, mapping = aes(x = Age, y = length, color = Sex, shape = est)) +
  geom_jitter(EMm_preds, width = 0.1, size = 2, stroke = 1, mapping = aes(x = Age, y = length, color = Sex, shape = est)) +
  geom_line(EMf_preds, mapping = aes(x = Age, y = fit, color = Sex)) +
  geom_line(EMm_preds, mapping = aes(x = Age, y = fit, color = Sex)) +
  geom_ribbon(EMf_preds, 
    mapping = aes(x = Age, ymin = lwr, ymax = upr, color = NULL, fill=Sex), alpha = 0.3) +
  geom_ribbon(EMm_preds, 
              mapping = aes(x = Age, ymin = lwr, ymax = upr, color = NULL, fill=Sex), alpha = 0.3) +
  geom_function(fun = female, color="red", linetype=2)+
  geom_function(fun = male, color="blue", linetype=2)+
  scale_color_manual(values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_shape_manual(values = c(16, 1), name = "Age Estimated", labels =c("No", "Yes")) +
  xlab("Age (years)") +
  ylab("Back Length (cm)") +
  #annotate(geom="text",label=makeVBEqnLabel(vb_fit_f),parse=TRUE,
  #         size=4,x=Inf,y=-Inf,hjust=1.1,vjust=-1.8, color = "red3") + 
  #annotate(geom="text",label=makeVBEqnLabel(vb_fit_m),parse=TRUE,
  #         size=4,x=Inf,y=-Inf,hjust=1.17,vjust=-0.5, color = "blue3") + 
  theme_bw()


###Summary
Ele_bl <- subset(Ele_Morph, !is.na(Ele_Morph$b_length_cm))
bl_mean <- Ele_bl %>%
  group_by(ele_id) %>%
  summarise(length = mean(b_length_cm),
            age = mean(Age),
            n = n(),
            sd = sd(b_length_cm),
            se = se(b_length_cm),
            sex = first(Sex),
            est = first(est))

bl_mean

table(bl_mean$sex)

EM_m <- subset(bl_mean, bl_mean$sex=="M")
EM_m <- subset(EM_m, !is.na(EM_m$length))
EM_f <- subset(bl_mean, bl_mean$sex=="F")
EM_f <- subset(EM_f, !is.na(EM_f$length))

plot(EM_m$length~EM_m$age)
plot(EM_f$length~EM_f$age)

library(car)
vbmod <- length ~ Linf * (1 - exp(-K * (age - t0)))
f.starts <- vbStarts(length~age, data=EM_f)
m.starts <- vbStarts(length~age, data=EM_m)
mymod.f <- nls(vbmod, data = EM_f, start = f.starts)
mymod.m <- nls(vbmod, data = EM_m, start = m.starts)
summary(mymod.f)
summary(mymod.m)
pred.f <- predict(mymod.f)
pred.m <- predict(mymod.m)

vbO <- vbFuns("typical")
vb_fit_f <- nls(length~vbO(age,Linf,K, t0), data=EM_f, start=f.starts)
vb_fit_m <- nls(length~vbO(age,Linf,K, t0), data=EM_m, start=m.starts)

library(nlstools)
boot_fit_f <- nlsBoot(vb_fit_f)
boot_fit_m <- nlsBoot(vb_fit_m)
boot_fit_f$estiboot

boot_preds_f <- data.frame(
  predict(boot_fit_f, vbO, t = sort(unique(EM_f$age))))
boot_preds_m <- data.frame(
  predict(boot_fit_m, vbO, t = sort(unique(EM_m$age))))
names(boot_preds_f) <- c("age", "fit", "lwr", "upr")
names(boot_preds_m) <- c("age", "fit", "lwr", "upr")
EMf_preds <- merge(EM_f, boot_preds_f, by = "age")
EMm_preds <- merge(EM_m, boot_preds_m, by = "age")

library(ggplot2)
EMf <- ggplot(EMf_preds, aes(x = age, y = length)) +
  geom_jitter(width = 0.1, alpha = 0.15, size = 2) +
  geom_line(aes(y = fit)) +
  geom_ribbon(
    aes(x = age, ymin = lwr, ymax = upr, color = NULL), alpha = 0.3) +
  xlab("Age (years)") +
  ylab("Total length (mm)") +
  theme_bw()

Emm <- ggplot(EMm_preds, aes(x = age, y = length)) +
  geom_jitter(width = 0.1, alpha = 0.15, size = 2) +
  geom_line(aes(y = fit)) +
  geom_ribbon(
    aes(x = age, ymin = lwr, ymax = upr, color = NULL), alpha = 0.3) +
  xlab("Age (years)") +
  ylab("Total length (mm)") +
  theme_bw()

library(ggpubr)
ggarrange(EMf, Emm)

makeVBEqnLabel <- function(fit) {
  # Isolate coefficients (and control decimals)
  cfs <- coef(fit)
  Linf <- formatC(cfs[["Linf"]],format="f",digits=1)
  K <- formatC(cfs[["K"]],format="f",digits=3)
  # Handle t0 differently because of minus in the equation
  t0 <- cfs[["t0"]]
  t0 <- paste0(ifelse(t0<0,"+","-"),formatC(abs(t0),format="f",digits=3))
  # Put together and return
  paste0("L(a)==",Linf,"~bgroup('(',1-e^{-",K,"~(a",t0,")},')')")
}

library(ggplot2)
BL_graph <- ggplot() +
  geom_point(EMf_preds, size = 1.8, stroke = 1.2, mapping = aes(x = age, y = length, color = sex, shape = est)) +
  geom_point(EMm_preds, size = 1.8, stroke = 1.2, mapping = aes(x = age, y = length, color = sex, shape = est)) +
  #geom_errorbar(EMf_preds, width = 0.2, linewidth = 0.8, mapping = aes(x = age, ymin = length-(sd/sqrt(n)), ymax = length+(sd/sqrt(n)), color = sex)) +
  #geom_errorbar(EMm_preds, width = 0.2, linewidth = 0.8, mapping = aes(x = age, ymin = length-(sd/sqrt(n)), ymax = length+(sd/sqrt(n)), color = sex)) +
  geom_line(EMf_preds, mapping = aes(x = age, y = fit, color = sex)) +
  geom_line(EMm_preds, mapping = aes(x = age, y = fit, color = sex)) +
  geom_ribbon(EMf_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_ribbon(EMm_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_function(fun = female, color="red", linetype=2)+
  geom_function(fun = male, color="blue", linetype=2)+
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_shape_manual(values = c(16, 1), name = "Age Estimated", labels =c("No", "Yes")) +
  scale_y_continuous(limits = c(90,320)) +
  xlab("Age (years)") +
  ylab("Back Length (cm)") +
  #annotate(geom="text",label=makeVBEqnLabel(vb_fit_f),parse=TRUE,
  #         size=4,x=Inf,y=-Inf,hjust=1.1,vjust=-1.8, color = "red3") + 
  #annotate(geom="text",label=makeVBEqnLabel(vb_fit_m),parse=TRUE,
  #         size=4,x=Inf,y=-Inf,hjust=1.1,vjust=-0.5, color = "blue3") + 
  theme_bw()

BL_graph

###SH Mean----
Ele_sh <- subset(Ele_Morph, !is.na(Ele_Morph$s_height_cm))
sh_mean <- Ele_sh %>%
  group_by(ele_id) %>%
  summarise(height = mean(s_height_cm),
            age = mean(Age),
            n = n(),
            sd = sd(s_height_cm),
            sex = first(Sex),
            est = first(est))

sh_mean

sh_mean$sex <- replace(sh_mean$sex, sh_mean$ele_id=="M63.91", "F")

table(sh_mean$sex)

bl_sh <- merge(bl_mean, sh_mean, by.x = "ele_id", by.y = "ele_id")

ggplot(bl_sh, mapping = aes(x = height, y = length)) +
  #geom_smooth(alpha=0, linewidth=.5, method="glm", linetype = 2, color = "black", fullrange =TRUE) +
  geom_point(size=1,stroke=1, aes(color=sex.x, fill=sex.x)) + 
  geom_smooth(alpha=0.3, linewidth=.5, method="glm", aes(color=sex.x, fill=sex.x))+
  #geom_function(fun = f_x, color="black", linetype=2) +
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_x_continuous(limits = c(100,310)) + 
  scale_y_continuous(limits = c(100,310)) + 
  labs(x="Shoulder Height (cm)", y="Back Length (cm)")+
  theme_bw()


f1<- function(x)1.017*x-5.31
f2<- function(x)0.787*x+42.2

ggplot(bl_sh, mapping = aes(x = length, y = height, color=sex.x, fill=sex.x)) +
  geom_point(size=1, stroke =1) + 
  geom_smooth(alpha=0.3, linewidth=.5, method="glm")+
  geom_function(fun = f1, color="blue3", linetype=2) +
  geom_function(fun = f2, color="red3", linetype=2) +
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_x_continuous(limits = c(100,310)) + 
  scale_y_continuous(limits = c(100,310)) + 
  labs(x="Back Length (cm)", y="Shoulder Height (cm)", )+
  theme_bw()

M1 <- lm(formula = height ~ length * sex.x, data = bl_sh)
summary(M1)

library(sjPlot)
plot_model(M1, type = "pred", terms = c("length", "sex.x"), show.data = TRUE, colors = c("red3", "blue3")) + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(x="Back Length (cm)", y="Shoulder Height (cm)", )+
  scale_x_continuous(limits = c(100,310)) + 
  scale_y_continuous(limits = c(100,310)) + 
  theme_bw()

library(jtools)
effect_plot(M1, length)
effect_plot(M1, sex.x)

###SH Preds-----
SH_m <- subset(sh_mean, sh_mean$sex=="M")
SH_m <- subset(SH_m, !is.na(SH_m$height))
SH_f <- subset(sh_mean, sh_mean$sex=="F")
SH_f <- subset(SH_f, !is.na(SH_f$height))


library(car)
sh_vbmod <- height ~ Linf * (1 - exp(-K * (age - t0)))
shf.starts <- vbStarts(height~age, data=SH_f)
shm.starts <- vbStarts(height~age, data=SH_m)
sh.mymod.f <- nls(sh_vbmod, data = SH_f, start = shf.starts)
sh.mymod.m <- nls(sh_vbmod, data = SH_m, start = shm.starts)
summary(sh.mymod.f)
summary(sh.mymod.m)
sh.pred.f <- predict(sh.mymod.f)
sh.pred.m <- predict(sh.mymod.m)

vbO <- vbFuns("typical")
sh_vb_fit_f <- nls(height~vbO(age,Linf,K, t0), data=SH_f, start=shf.starts)
sh_vb_fit_m <- nls(height~vbO(age,Linf,K, t0), data=SH_m, start=shm.starts)

library(nlstools)
sh_boot_fit_f <- nlsBoot(sh_vb_fit_f)
sh_boot_fit_m <- nlsBoot(sh_vb_fit_m)
sh_boot_fit_f$estiboot

sh_boot_preds_f <- data.frame(
  predict(sh_boot_fit_f, vbO, t = sort(unique(SH_f$age))))
sh_boot_preds_m <- data.frame(
  predict(sh_boot_fit_m, vbO, t = sort(unique(SH_m$age))))
names(sh_boot_preds_f) <- c("age", "fit", "lwr", "upr")
names(sh_boot_preds_m) <- c("age", "fit", "lwr", "upr")
SHf_preds <- merge(SH_f, sh_boot_preds_f, by = "age")
SHm_preds <- merge(SH_m, sh_boot_preds_m, by = "age")

library(ggplot2)
SHf <- ggplot(SHf_preds, aes(x = age, y = height)) +
  geom_jitter(width = 0.1, alpha = 0.15, size = 2) +
  geom_line(aes(y = fit)) +
  geom_ribbon(
    aes(x = age, ymin = lwr, ymax = upr, color = NULL), alpha = 0.3) +
  xlab("Age (years)") +
  ylab("Total height (mm)") +
  theme_bw()

SHm <- ggplot(SHm_preds, aes(x = age, y = height)) +
  geom_jitter(width = 0.1, alpha = 0.15, size = 2) +
  geom_line(aes(y = fit)) +
  geom_ribbon(
    aes(x = age, ymin = lwr, ymax = upr, color = NULL), alpha = 0.3) +
  xlab("Age (years)") +
  ylab("Total height (mm)") +
  theme_bw()

library(ggpubr)
ggarrange(SHf, SHm)

makeVBEqnLabel <- function(fit) {
  # Isolate coefficients (and control decimals)
  cfs <- coef(fit)
  Linf <- formatC(cfs[["Linf"]],format="f",digits=1)
  K <- formatC(cfs[["K"]],format="f",digits=3)
  # Handle t0 differently because of minus in the equation
  t0 <- cfs[["t0"]]
  t0 <- paste0(ifelse(t0<0,"+","-"),formatC(abs(t0),format="f",digits=3))
  # Put together and return
  paste0("L(a)==",Linf,"~bgroup('(',1-e^{-",K,"~(a",t0,")},')')")
}

library(ggplot2)
SH_graph <- ggplot() +
  geom_jitter(SHf_preds, width = 0.1, size = 2, stroke = 1, mapping = aes(x = age, y = height, color = sex, shape = est)) +
  geom_jitter(SHm_preds, width = 0.1, size = 2, stroke = 1, mapping = aes(x = age, y = height, color = sex, shape = est)) +
  geom_line(SHf_preds, mapping = aes(x = age, y = fit, color = sex)) +
  geom_line(SHm_preds, mapping = aes(x = age, y = fit, color = sex)) +
  geom_ribbon(SHf_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_ribbon(SHm_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_function(fun = f_s, color="red", linetype=2)+
  geom_function(fun = m_s, color="blue", linetype=2)+
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_shape_manual(values = c(16, 1), name = "Age Estimated", labels =c("No", "Yes")) +
  scale_y_continuous(limits = c(90,320)) +
  xlab("Age (years)") +
  ylab("Shoulder Height (cm)") +
  #geom_hline(yintercept = 339.6, color = "blue3", linetype =2) +  
  #geom_hline(yintercept = 234.5, color = "red3", linetype =2) +
  #annotate(geom="text",label=makeVBEqnLabel(sh_vb_fit_f),parse=TRUE,
  #         size=4,x=Inf,y=-Inf,hjust=1.1,vjust=-1.8, color = "red3") + 
  #annotate(geom="text",label=makeVBEqnLabel(sh_vb_fit_m),parse=TRUE,
  #         size=4,x=Inf,y=-Inf,hjust=1.1,vjust=-0.5, color = "blue3") + 
  theme_bw()

SH_graph
BL_graph

ggarrange(BL_graph, SH_graph, ncol = 1, common.legend = TRUE, legend="right", labels = "AUTO")
?ggarrange

BL_graph

aa <- lm(length ~ log(age) * sex, data = bl_mean)
summary(aa)
plot(aa)

library(jtools)
plot_summs(aa)

plot_summs(aa)
effect_plot(aa, pred=sex, interval = TRUE) +
  scale_x_discrete(name = "Sex") +
  scale_y_continuous(name = "Back Length (cm)") +
  theme_bw()

effect_plot(aa, pred=age, plot.points = TRUE, interval = TRUE, facet.by = sex) +
  scale_x_continuous(name = "Age (Years)") +
  scale_y_continuous(name = "Back Length (cm)") +
  theme_bw()


###Calibration----
SHCal <- read.csv("~/SH Calibration.csv")
library(ggplot2)
ggplot(data = SHCal, aes(x = Distance, y = Resolution, color= Camera, fill = Camera)) +
  geom_smooth() + 
  geom_point()

library(dplyr)
SHC <- SHCal %>%
  group_by(Distance, Camera) %>%
  summarise(mean = mean(Resolution),
            sd = sd(Resolution),
            n = n(),
            se = sd/sqrt(n))

my_y_title <- expression(Resolution~("cm"/"px"))

library(scales)
Cal1 <- ggplot() +
  geom_rect(aes(xmin = 109, xmax = 126, ymin = .6, ymax = .9), fill = "transparent", color = "black", linewidth = .7) +
  annotate("text", label = "paste(bold(B))", parse = TRUE, x = 117.5, y = 1.1, size = 3, colour = "black") + 
  geom_smooth(data = SHCal, method = "lm", formula = "y ~ x", alpha = 0.3, linewidth = .7, aes(x = Distance, y = Resolution, color= Camera, fill = Camera)) +
  geom_point(data = SHC, aes(x = Distance, y = mean, color= Camera)) +
  geom_errorbar(data = SHC, linewidth = .8,  width = 1, aes(x = Distance, ymin = mean-se, ymax = mean+se, color= Camera)) +
  scale_color_manual(values = c("red3", "blue3")) +
  scale_fill_manual(values = c("red3", "blue3")) + 
  scale_x_continuous(name = "Distance (m)") +
  scale_y_continuous(labels = label_number(accuracy = 0.1), name = my_y_title, breaks = c(0.0, 1.0, 2.0, 3.0, 4.0, 5.0)) + 
  theme_bw()

Cal <- read.csv("~/Calibration.csv")
library(dplyr)
BLC <- Cal %>%
  group_by(Height) %>%
  summarise(mean = mean(Resolution),
            sd = sd(Resolution),
            n = n(),
            se = sd/sqrt(n))

Cal2 <- ggplot() +
  geom_smooth(data = Cal, method = "lm", formula = "y ~ x", alpha = 0.3, linewidth = .7, color = "blue3", fill = "blue3", aes(x = Height, y = Resolution)) +
  geom_point(data = BLC, color = "blue3", aes(x = Height, y = mean)) +
  geom_errorbar(data = BLC, color = "blue3", linewidth = .8, width = .2, aes(x = Height, ymin = mean-se, ymax = mean+se)) +
  scale_y_continuous(name = "", breaks = c(0.70, 0.72, 0.74, 0.76, 0.78, 0.80)) + 
  theme_bw()


library(ggpubr)
ggarrange(Cal1, Cal2, common.legend = TRUE, legend = "right", labels = "AUTO")

Cal1 <- ggplot() +
  geom_rect(aes(xmin = 109, xmax = 126, ymin = .55, ymax = .95), fill = "transparent", color = "black", linewidth = .3, linetype = 2) +
  #annotate("text", label = "paste(bold(B))", parse = TRUE, x = 117.5, y = 1.05, size = 3, colour = "black") + 
  geom_smooth(data = SHCal, method = "lm", formula = "y ~ x", alpha = 0.3, linewidth = .7, aes(x = Distance, y = Resolution, color= Camera, fill = Camera)) +
  geom_point(data = SHC, aes(x = Distance, y = mean, color= Camera)) +
  geom_errorbar(data = SHC, linewidth = .8,  width = 1, aes(x = Distance, ymin = mean-se, ymax = mean+se, color= Camera)) +
  scale_color_manual(labels = c("Wide Angle", "Zoom (5.0x)"), values = c("red3", "blue3")) +
  scale_fill_manual(labels = c("Wide Angle", "Zoom (5.0x)"), values = c("red3", "blue3")) + 
  scale_x_continuous(name = "Distance (m)", limits = c(0,220)) +
  scale_y_continuous(labels = label_number(accuracy = 0.1), name = my_y_title, breaks = c(0.0, 1.0, 2.0, 3.0, 4.0, 5.0)) + 
  theme_bw()

Cal2 <- ggplot() +
  geom_smooth(data = Cal, method = "lm", formula = "y ~ x", alpha = 0.3, linewidth = .7, color = "blue3", fill = "blue3", aes(x = Height, y = Resolution)) +
  geom_point(data = BLC, color = "blue3", aes(x = Height, y = mean)) +
  geom_errorbar(data = BLC, color = "blue3", linewidth = .8, width = .2, aes(x = Height, ymin = mean-se, ymax = mean+se)) +
  scale_x_continuous(name = "Distance (m)") + 
  scale_y_continuous(name = my_y_title, breaks = c(0.70, 0.75, 0.80)) + 
  theme_bw() +
  theme(plot.background = element_rect(fill=NA),
        axis.text=element_text(size=7),
        axis.title.x=element_text(size=8, face="bold"),
        axis.title.y=element_text(size=8, face="bold"))

library(patchwork)
Cal1 + inset_element(Cal2, 0.6, 0.35, .99, .75)


###VB Original----
library(FSA)
library(FSAdata)
library(nlstools)

library(car)
vbmod <- length ~ Linf - (Linf - L0) * (exp(-K * age))
f.starts <- vbStarts(length~age, data=EM_f, type="original")
m.starts <- vbStarts(length~age, data=EM_m, type="original")
mymod.f <- nls(vbmod, data = EM_f, start = f.starts)
mymod.m <- nls(vbmod, data = EM_m, start = m.starts)
summary(mymod.f)
summary(mymod.m)
pred.f <- predict(mymod.f)
pred.m <- predict(mymod.m)

vbO <- vbFuns("original")
vb_fit_f <- nls(length~vbO(age,Linf,K, L0), data=EM_f, start=f.starts)
vb_fit_m <- nls(length~vbO(age,Linf,K, L0), data=EM_m, start=m.starts)

library(nlstools)
boot_fit_f <- nlsBoot(vb_fit_f)
boot_fit_m <- nlsBoot(vb_fit_m)

boot_fit_m$estiboot
confint(boot_fit_m)
boot_fit_f$estiboot
confint(boot_fit_f)

boot_preds_f <- data.frame(
  predict(boot_fit_f, vbO, t = sort(unique(EM_f$age))))
boot_preds_m <- data.frame(
  predict(boot_fit_m, vbO, t = sort(unique(EM_m$age))))
names(boot_preds_f) <- c("age", "fit", "lwr", "upr")
names(boot_preds_m) <- c("age", "fit", "lwr", "upr")
EMf_preds <- merge(EM_f, boot_preds_f, by = "age")
EMm_preds <- merge(EM_m, boot_preds_m, by = "age")

library(ggplot2)
EMf <- ggplot(EMf_preds, aes(x = age, y = length)) +
  geom_jitter(width = 0.1, alpha = 0.15, size = 2) +
  geom_line(aes(y = fit)) +
  geom_ribbon(
    aes(x = age, ymin = lwr, ymax = upr, color = NULL), alpha = 0.3) +
  xlab("Age (years)") +
  ylab("Total length (mm)") +
  theme_bw()

Emm <- ggplot(EMm_preds, aes(x = age, y = length)) +
  geom_jitter(width = 0.1, alpha = 0.15, size = 2) +
  geom_line(aes(y = fit)) +
  geom_ribbon(
    aes(x = age, ymin = lwr, ymax = upr, color = NULL), alpha = 0.3) +
  xlab("Age (years)") +
  ylab("Total length (mm)") +
  theme_bw()

library(ggpubr)
ggarrange(EMf, Emm)

makeVBEqnLabel <- function(fit) {
  # Isolate coefficients (and control decimals)
  cfs <- coef(fit)
  Linf <- formatC(cfs[["Linf"]],format="f",digits=1)
  K <- formatC(cfs[["K"]],format="f",digits=3)
  # Handle t0 differently because of minus in the equation
  L0 <- formatC(cfs[["L0"]],format="f",digits=1)
  # Put together and return
  paste0("L(a)==",L0,"+(",Linf,"-",L0,")~bgroup('(',1-e^{-",K,"~a},')')")
}

library(ggplot2)
BL_graph <- ggplot() +
  geom_point(EMf_preds, size = 1, stroke = 1, mapping = aes(x = age, y = length, color = sex, shape = est)) +
  geom_point(EMm_preds, size = 1, stroke = 1, mapping = aes(x = age, y = length, color = sex, shape = est)) +
  #geom_errorbar(EMf_preds, width = 0.2, linewidth = 0.8, mapping = aes(x = age, ymin = length-(sd/sqrt(n)), ymax = length+(sd/sqrt(n)), color = sex)) +
  #geom_errorbar(EMm_preds, width = 0.2, linewidth = 0.8, mapping = aes(x = age, ymin = length-(sd/sqrt(n)), ymax = length+(sd/sqrt(n)), color = sex)) +
  geom_line(EMf_preds, mapping = aes(x = age, y = fit, color = sex)) +
  geom_line(EMm_preds, mapping = aes(x = age, y = fit, color = sex)) +
  geom_ribbon(EMf_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_ribbon(EMm_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_function(fun = female, color="red", linetype=2)+
  geom_function(fun = male, color="blue", linetype=2)+
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_shape_manual(values = c(19, 1), name = "Age Estimated", labels =c("No", "Yes")) +
  scale_y_continuous(limits = c(90,340)) +
  xlab("Age (years)") +
  ylab("Back Length (cm)") +
  annotate(geom="text",label=makeVBEqnLabel(vb_fit_f),parse=TRUE,
           size=3,x=Inf,y=-Inf,hjust=1.1,vjust=-1.8, color = "red3") + 
  annotate(geom="text",label=makeVBEqnLabel(vb_fit_m),parse=TRUE,
           size=3,x=Inf,y=-Inf,hjust=1.1,vjust=-0.5, color = "blue3") + 
  #geom_hline(yintercept = 251.1, color = 'red3', linetype=2) +
  #geom_hline(yintercept = 334.2, color = 'blue3', linetype=2) +
  #geom_hline(yintercept = 108.4, color = 'red3', linetype=2) +
  #geom_hline(yintercept = 120.8, color = 'blue3', linetype=2) +
  theme_bw()

BL_graph

###SH Original----
library(FSA)
library(FSAdata)
library(nlstools)

library(car)

SH_m <- subset(sh_mean, sh_mean$sex=="M")
SH_m <- subset(SH_m, !is.na(SH_m$height))
SH_f <- subset(sh_mean, sh_mean$sex=="F")
SH_f <- subset(SH_f, !is.na(SH_f$height))

sh_vbmod <- height ~ L0 + (Linf - L0) * (1 - exp(-K * age))
shf.starts <- vbStarts(height~age, data=SH_f, type="original")
shm.starts <- vbStarts(height~age, data=SH_m, type="original")
shmod.f <- nls(sh_vbmod, data = SH_f, start = shf.starts)
shmod.m <- nls(sh_vbmod, data = SH_m, start = shm.starts)
summary(shmod.f)
summary(shmod.m)
sh_pred.f <- predict(shmod.f)
sh_pred.m <- predict(shmod.m)

vbO <- vbFuns("original")
sh_vb_fit_f <- nls(height~vbO(age,Linf,K, L0), data=SH_f, start=shf.starts)
sh_vb_fit_m <- nls(height~vbO(age,Linf,K, L0), data=SH_m, start=shm.starts)

library(nlstools)
sh_boot_fit_f <- nlsBoot(sh_vb_fit_f)
sh_boot_fit_m <- nlsBoot(sh_vb_fit_m)
sh_boot_fit_f$estiboot
confint(sh_boot_fit_f)
sh_boot_fit_m$estiboot
confint(sh_boot_fit_m)

sh_boot_preds_f <- data.frame(
  predict(sh_boot_fit_f, vbO, t = sort(unique(SH_f$age))))
sh_boot_preds_m <- data.frame(
  predict(sh_boot_fit_m, vbO, t = sort(unique(SH_m$age))))
names(sh_boot_preds_f) <- c("age", "fit", "lwr", "upr")
names(sh_boot_preds_m) <- c("age", "fit", "lwr", "upr")
SHf_preds <- merge(SH_f, sh_boot_preds_f, by = "age")
SHm_preds <- merge(SH_m, sh_boot_preds_m, by = "age")

library(ggplot2)
SHf <- ggplot(SHf_preds, aes(x = age, y = height)) +
  geom_jitter(width = 0.1, alpha = 0.15, size = 2) +
  geom_line(aes(y = fit)) +
  geom_ribbon(
    aes(x = age, ymin = lwr, ymax = upr, color = NULL), alpha = 0.3) +
  xlab("Age (years)") +
  ylab("Total height (cm)") +
  theme_bw()

SHm <- ggplot(SHm_preds, aes(x = age, y = height)) +
  geom_jitter(width = 0.1, alpha = 0.15, size = 2) +
  geom_line(aes(y = fit)) +
  geom_ribbon(
    aes(x = age, ymin = lwr, ymax = upr, color = NULL), alpha = 0.3) +
  xlab("Age (years)") +
  ylab("Total height (cm)") +
  theme_bw()

library(ggpubr)
ggarrange(SHf, SHm)

makeSHEqnLabel <- function(fit) {
  # Isolate coefficients (and control decimals)
  cfs <- coef(fit)
  Hinf <- formatC(cfs[["Linf"]],format="f",digits=1)
  K <- formatC(cfs[["K"]],format="f",digits=3)
  # Handle t0 differently because of minus in the equation
  H0 <- formatC(cfs[["L0"]],format="f",digits=1)
  # Put together and return
  paste0("H(a)==",H0,"+(",Hinf,"-",H0,")~bgroup('(',1-e^{-",K,"~a},')')")
}

library(ggplot2)
SH_graph <- ggplot() +
  geom_point(SHf_preds, size = 1, stroke = 1, mapping = aes(x = age, y = height, color = sex, shape = est)) +
  geom_point(SHm_preds, size = 1, stroke = 1, mapping = aes(x = age, y = height, color = sex, shape = est)) +
  #geom_errorbar(EMf_preds, width = 0.2, linewidth = 0.8, mapping = aes(x = age, ymin = length-(sd/sqrt(n)), ymax = length+(sd/sqrt(n)), color = sex)) +
  #geom_errorbar(EMm_preds, width = 0.2, linewidth = 0.8, mapping = aes(x = age, ymin = length-(sd/sqrt(n)), ymax = length+(sd/sqrt(n)), color = sex)) +
  geom_line(SHf_preds, mapping = aes(x = age, y = fit, color = sex)) +
  geom_line(SHm_preds, mapping = aes(x = age, y = fit, color = sex)) +
  geom_ribbon(SHf_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_ribbon(SHm_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_function(fun = f_s, color="red", linetype=2)+
  geom_function(fun = f_sam, color="red", linetype=3)+
  geom_function(fun = m_s, color="blue", linetype=2)+
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_shape_manual(values = c(19, 1), name = "Age Estimated", labels =c("No", "Yes")) +
  scale_y_continuous(limits = c(90,340)) +
  xlab("Age (years)") +
  ylab("Shoulder Height (cm)") +
  annotate(geom="text",label=makeSHEqnLabel(sh_vb_fit_f),parse=TRUE,
           size=3,x=Inf,y=-Inf,hjust=1.1,vjust=-1.8, color = "red3") + 
  annotate(geom="text",label=makeSHEqnLabel(sh_vb_fit_m),parse=TRUE,
           size=3,x=Inf,y=-Inf,hjust=1.1,vjust=-0.5, color = "blue3") + 
  #geom_hline(yintercept = 251.1, color = 'red3', linetype=2) +
  #geom_hline(yintercept = 334.2, color = 'blue3', linetype=2) +
  #geom_hline(yintercept = 108.4, color = 'red3', linetype=2) +
  #geom_hline(yintercept = 120.8, color = 'blue3', linetype=2) +
  theme_bw()
SH_graph

ggarrange(BL_graph, SH_graph, nrow = 2, ncol = 1, labels = "AUTO", common.legend = TRUE, legend = "right")

BL_2 <- ggplot() +
  geom_point(EMf_preds, size = 1, stroke = 1, mapping = aes(x = age, y = length, color = sex, shape = est)) +
  geom_point(EMm_preds, size = 1, stroke = 1, mapping = aes(x = age, y = length, color = sex, shape = est)) +
  geom_line(EMf_preds, linewidth = 1, mapping = aes(x = age, y = fit, color = sex)) +
  geom_line(EMm_preds, linewidth = 1, mapping = aes(x = age, y = fit, color = sex)) +
  geom_ribbon(EMf_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_ribbon(EMm_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_function(fun = female, color="red", linetype=2)+
  geom_function(fun = male, color="blue", linetype=2)+
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_shape_manual(values = c(19, 1), name = "Age Estimated", labels =c("No", "Yes")) +
  scale_y_continuous(limits = c(90,320), expand = FALSE) +
  scale_x_continuous(limits = c(0,53), expand = FALSE) +
  xlab("") +
  ylab("Back Length (cm)") +
  theme_classic() +
  theme(panel.border = element_rect(color = "black", linewidth = 1),
        axis.line = element_blank(), 
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14, face = "bold"),
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 14, face = "bold")
        )

BL_2

SH_2 <- ggplot() +
  geom_point(SHf_preds, size = 1, stroke = 1, mapping = aes(x = age, y = height, color = sex, shape = est)) +
  geom_point(SHm_preds, size = 1, stroke = 1, mapping = aes(x = age, y = height, color = sex, shape = est)) +
  geom_line(SHf_preds, linewidth = 1, mapping = aes(x = age, y = fit, color = sex)) +
  geom_line(SHm_preds, linewidth = 1, mapping = aes(x = age, y = fit, color = sex)) +
  geom_ribbon(SHf_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_ribbon(SHm_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_function(fun = m_s, color="blue", linetype=2)+
  geom_function(fun = f_s, color="red", linetype=2)+
  geom_function(fun = f_sam, color="red", linetype = 3)+
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_shape_manual(values = c(19, 1), name = "Age Estimated", labels =c("No", "Yes")) +
  scale_x_continuous(expand = FALSE) +
  scale_y_continuous(expand = FALSE) +
  coord_cartesian(
    xlim = c(0,55),
    ylim = c(90,340),
    clip = "off"
  ) +
  xlab("Age (years)") +
  ylab("Shoulder Height (cm)") +
  theme_classic() +
  theme(panel.border = element_rect(color = "black", linewidth = 0.5),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14, face = "bold"),
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 14, face = "bold"),
        legend.position = "right"
  )

SH_2

f_sam<- function(x)240.135 * (1 - exp(-0.198*(x+2.166)))

f_hanks <- function(x)249 * (1 - exp(-0.097*(x+6.39)))
f_short <- function(x)274 * (1 - exp(-0.122*(x+3.82)))
f_laws1 <- function(x)252 * (1 - exp(-0.099*(x+6.00)))
f_laws2 <- function(x)252 * (1 - exp(-0.159*(x+2.62)))
f_lee <- function(x)232 * (1 - exp(-0.128*(x+3.98)))
f_lang <- function(x)268 * (1 - exp(-0.124*(x+3.38)))
f_lindeque1 <- function(x)262 * (1 - exp(-0.11*(x+4.99)))
f_lindeque2 <- function(x)263 * (1 - exp(-0.13*(x+4.05)))
f_whyte1 <- function(x)250 * (1 - exp(-0.124*(x+4.56)))
f_whyte2 <- function(x)246 * (1 - exp(-0.138*(x+4.51)))

m_hanks <- function(x)451 * (1 - exp(-0.025*(x+11.84)))
m_benedict <- function(x)409 * (1 - exp(-0.053*(x+4.46)))
m_laws1 <- function(x)265 * (1 - exp(-0.114*(x+3.95)))
m_laws2 <- function(x)307 * (1 - exp(-0.166*(x-10.48)))
m_lee <- function(x)304 * (1 - exp(-0.071*(x+5.34)))
m_lang <- function(x)331 * (1 - exp(-0.096*(x+3.44)))
m_lindeque1 <- function(x)345 * (1 - exp(-0.05*(x+8.86)))
m_lindeque2 <- function(x)337 * (1 - exp(-0.07*(x+6.67)))
m_whyte1 <- function(x)323 * (1 - exp(-0.064*(x+7.03)))
m_whyte2 <- function(x)275 * (1 - exp(-0.124*(x+4.23)))

curve_m <- data.frame(
  height = c(
    m_s(52.5),
    m_laws2(52.5),
    m_lee(52.5),
    m_lindeque1(52.5),
    m_whyte1(52.5)
  ), 
  end = c(315,
          305,
          295,
          335,
          325),
  label = c(
    "C",
    "D",
    "E",
    "A",
    "B"
  )
)

curve_f <- data.frame(
  height = c(
    f_s(52.5),
    f_sam(52.5),
    f_laws2(52.5),
    f_lee(52.5),
    f_lindeque1(52.5),
    f_whyte1(52.5)
    ), 
  end = c(220,
          240,
          260,
          230,
          270,
          250),
  label = c(
    "C",
    "F",
    "D",
    "E",
    "A",
    "B"
  )
)

SH_3 <- ggplot() +
  #geom_point(SHf_preds, size = 1, stroke = 1, mapping = aes(x = age, y = height, color = sex, shape = est)) +
  #geom_point(SHm_preds, size = 1, stroke = 1, mapping = aes(x = age, y = height, color = sex, shape = est)) +
  geom_line(SHf_preds, linewidth = 1, mapping = aes(x = age, y = fit, color = sex)) +
  geom_line(SHm_preds, linewidth = 1, mapping = aes(x = age, y = fit, color = sex)) +
  geom_ribbon(SHf_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_ribbon(SHm_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_function(fun = f_s, color="red", xlim = c(0, 55), linewidth = 0.2)+
  geom_function(fun = f_sam, color="red", xlim = c(0, 55), linewidth = 0.2)+
  #geom_function(fun = f_hanks, color="red", xlim = c(0, 55), linewidth = 0.2)+
  #geom_function(fun = f_short, xlim = c(0,27), color="red", linetype=3)+
  #geom_function(fun = f_laws1, color="red", linewidth = 0.2)+
  geom_function(fun = f_laws2, color="red", xlim = c(0, 55), linewidth = 0.2)+
  geom_function(fun = f_lee, color="red", xlim = c(0, 55), linewidth = 0.2)+
  #geom_function(fun = f_lang, xlim = c(0,26), color="red", linetype=3)+
  geom_function(fun = f_lindeque1, color="red", xlim = c(0, 55), linewidth = 0.2)+
  #geom_function(fun = f_lindeque2, color="red", linewidth = 0.2)+
  geom_function(fun = f_whyte1, color="red", xlim = c(0, 55), linewidth = 0.2)+
  #geom_function(fun = f_whyte2, color="red", linewidth = 0.2)+
  geom_function(fun = m_s, color="blue", xlim = c(0, 55), linewidth = 0.2)+
  #geom_function(fun = m_hanks, color="blue", linewidth = 0.2)+
  #geom_function(fun = m_benedict, xlim = c(0, 28), color="blue", linetype=3)+
  geom_function(fun = m_laws1, xlim = c(0, 20), color="blue", linewidth = 0.2)+
  geom_function(fun = m_laws2, xlim = c(20, 55),color="blue", linewidth = 0.2)+
  geom_function(fun = m_lee, color="blue", xlim = c(0, 55), linewidth = 0.2)+
  #geom_function(fun = m_lang, xlim = c(0, 21), color="blue", linetype=3)+
  geom_function(fun = m_lindeque1, color="blue", xlim = c(0, 55), linewidth = 0.2)+
  #geom_function(fun = m_lindeque2, color="blue", linewidth = 0.2)+
  geom_function(fun = m_whyte1, color="blue", xlim = c(0, 55), linewidth = 0.2)+
  #geom_function(fun = m_whyte2, color="blue", linewidth = 0.2)+

  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_shape_manual(values = c(19, 1), name = "Age Estimated", labels =c("No", "Yes")) +
  scale_x_continuous(expand = FALSE) +
  scale_y_continuous(expand = FALSE) +
  coord_cartesian(
    xlim = c(0,55),
    ylim = c(90,340),
    clip = "off"
  ) +
  xlab("Age (years)") +
  ylab("Shoulder Height (cm)") +
  theme_classic() +
  theme(panel.border = element_rect(color = "black", linewidth = 0.5),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14, face = "bold"),
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 14, face = "bold"),
        legend.position = "right"
        ) +
  geom_segment(
    data = curve_m,
    aes(
      x = 52.5,
      xend = 53.5,
      y = height,
      yend = end
    ),
    linewidth = 0.3,
    linetype = 2,
    color = "blue3"
  ) +
  geom_text(
    data = curve_m,
    aes(54, end, label = label, hjust = "center"),
    size = 4,
    fontface = "bold",
    color = "blue3"
  ) +
  geom_segment(
    data = curve_f,
    aes(
      x = 52.5,
      xend = 53.5,
      y = height,
      yend = end
    ),
    linewidth = 0.3,
    linetype = 2,
    color = "red3"
  ) +
  geom_text(
    data = curve_f,
    aes(54, end, label = label, hjust = "center"),
    size = 4,
    fontface = "bold",
    color = "red3"
  )

SH_3

ggsave(SH_3, filename = "~/Documents/R/FigSI2.png", width = 8, height = 5, units = c("in"), dpi = 600, bg = "white")

fig3 <- ggarrange(BL_2, SH_2, nrow = 2, ncol = 1, labels = "AUTO", font.label = list(size = 18), common.legend = TRUE, legend = "right")

ggsave(fig3, filename = "~/Documents/R/Fig3.png", width = 8, height = 8, units = c("in"), dpi = 600, bg = "white")

Ele_Info <- read.csv("~/Individual Information Query.txt")
Ele_SH <- subset(Ele_Info, Ele_Info$s_height_cm>0)
summary(Ele_SH$distance_m)

###Head Width and Body Area
Morph <- read.csv("~/Morph.csv")

ggplot(Morph, aes(x = back, y = head, color=sex, fill=sex)) +
  geom_point(size=1, stroke =1) + 
  geom_smooth(alpha=0.3, linewidth=.5, method="lm", formula = y ~ x)+
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_x_continuous(limits = c(100,310)) + 
  #scale_y_continuous(limits = c(100,310)) + 
  labs(x="Back Length (cm)", y="Head Width (cm)", )+
  theme_bw()

ggplot(Morph, aes(x = back, y = body, color=sex, fill=sex)) +
  geom_point(size=1, stroke =1) + 
  geom_smooth(alpha=0.3, linewidth=.5, method="glm")+
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_x_continuous(limits = c(100,310)) + 
  #scale_y_continuous(limits = c(100,310)) + 
  labs(x="Back Length (cm)", y="Body Area (cm)^2", )+
  theme_bw()

ggplot(Morph, aes(x = head, y = body, color=sex, fill=sex)) +
  geom_point(size=1, stroke =1) + 
  geom_smooth(alpha=0.3, linewidth=.5, method="glm")+
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_x_continuous(limits = c(100,310)) + 
  #scale_y_continuous(limits = c(100,310)) + 
  labs(x="Head Width (cm)", y="Body Area (cm)^2", )+
  theme_bw()


Morph_pre <- subset(Morph, Morph$age<15)
Morph_post <- subset(Morph, Morph$age>15)

A<- ggplot(Morph_pre, aes(x = back, y = head, color=sex, fill=sex)) +
  geom_point(size=1, stroke =1) + 
  geom_smooth(alpha=0.3, linewidth=.5, method="lm")+
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_x_continuous(limits = c(100,250)) + 
  scale_y_continuous(limits = c(25,100), breaks = c(25,50,75,100)) + 
  labs(x="Back Length (cm)", y="Head Width (cm)", )+
  theme_bw()

B<- ggplot(Morph_post, aes(x = back, y = head, color=sex, fill=sex)) +
  geom_point(size=1, stroke =1) + 
  geom_smooth(alpha=0.3, linewidth=.5, method="lm")+
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_x_continuous(limits = c(200,300), breaks = c(200,250,300)) + 
  scale_y_continuous(limits = c(25,100), breaks = c(25,50,75,100)) + 
  labs(x="Back Length (cm)", y="", )+
  theme_bw()

ggarrange(A,B, ncol=2, nrow=1, common.legend = TRUE, legend="right", labels = "AUTO")



D<- ggplot(Morph_post, aes(x = back, y = body, color=sex, fill=sex)) +
  geom_point(size=1, stroke =1) + 
  geom_smooth(alpha=0.3, linewidth=.5, method="glm")+
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_x_continuous(limits = c(100,310)) + 
  #scale_y_continuous(limits = c(100,310)) + 
  labs(x="Back Length (cm)", y="Body Area (cm)^2", )+
  theme_bw()

F<- ggplot(Morph_post, aes(x = head, y = body, color=sex, fill=sex)) +
  geom_point(size=1, stroke =1) + 
  geom_smooth(alpha=0.3, linewidth=.5, method="glm")+
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_x_continuous(limits = c(100,310)) + 
  #scale_y_continuous(limits = c(100,310)) + 
  labs(x="Head Width (cm)", y="Body Area (cm)^2", )+
  theme_bw()



C<- ggplot(Morph_pre, aes(x = back, y = body, color=sex, fill=sex)) +
  geom_point(size=1, stroke =1) + 
  geom_smooth(alpha=0.3, linewidth=.5, method="glm")+
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_x_continuous(limits = c(100,310)) + 
  #scale_y_continuous(limits = c(100,310)) + 
  labs(x="Back Length (cm)", y="Body Area (cm)^2", )+
  theme_bw()

E<- ggplot(Morph_pre, aes(x = head, y = body, color=sex, fill=sex)) +
  geom_point(size=1, stroke =1) + 
  geom_smooth(alpha=0.3, linewidth=.5, method="glm")+
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_x_continuous(limits = c(100,310)) + 
  #scale_y_continuous(limits = c(100,310)) + 
  labs(x="Head Width (cm)", y="Body Area (cm)^2")+
  theme_bw()

ggarrange(A,B,C,D,E,F, ncol=2, nrow=3, common.legend = TRUE)



###Head Width | Back
pre <- lm(log(head)~log(back) + sex, data = Morph_pre)
summary(pre)
head_pre <- plot_model(pre, type = "pred", terms = c("back", "sex"), show.data = TRUE, colors = c("red3", "blue3"), legend.title = "Sex") + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(title = "", x="Back Length (cm)", y="Head Width(cm)")+
  scale_y_continuous(limits = c(25,100), breaks = c(25,50,75,100)) +
  scale_x_continuous(limits = c(100,200)) +
  theme_bw()

post <- lm(log(head)~log(back) + sex, data = Morph_post)
summary(post)
head_post<- plot_model(post, type = "pred", terms = c("back", "sex"), show.data = TRUE, colors = c("red3", "blue3"), legend.title = "Sex") + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(title = "", x="Back Length (cm)", y="")+
  scale_y_continuous(limits = c(25,100), breaks = c(25,50,75,100)) +
  scale_x_continuous(limits = c(200,300)) +
  theme_bw()

all <- lm(log(head)~log(back) + sex, data = Morph)
summary(all)
plot_model(all, type = "pred", terms = c("back", "sex"), show.data = TRUE, colors = c("red3", "blue3")) + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(title = "", x="Back Length (cm)", y="Head Width(cm)") +
  theme_bw()

ggarrange(head_pre, head_post, labels = "AUTO", common.legend = TRUE, legend = "right")



###Body Area | Back
body_pre <- lm(body~back + sex, data = Morph_pre)
summary(body_pre)
plot_model(body_pre, type = "pred", terms = c("back", "sex"), show.data = TRUE, colors = c("blue3", "red3")) + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(x="Back Length (cm)", y="Body Area (m^2)", )+
  theme_bw()

body_post <- lm(body~back + sex, data = Morph_post)
summary(body_post)
plot_model(body_post, type = "pred", terms = c("back", "sex"), show.data = TRUE, colors = c("blue3", "red3")) + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(x="Back Length (cm)", y="Body Area (m^2)", )+
  theme_bw()

###Body Area | Head
bh_pre <- lm(body~head + sex, data = Morph_pre)
summary(bh_pre)
plot_model(bh_pre, type = "pred", terms = c("head", "sex"), show.data = TRUE, colors = c("blue3", "red3")) + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(x="Head Width (cm)", y="Body Area (m^2)", )+
  theme_bw()

bh_post <- lm(log(body)~log(head) + sex, data = Morph_post)
summary(bh_post)
plot_model(bh_post, type = "pred", terms = c("head", "sex"), show.data = TRUE, colors = c("blue3", "red3")) + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(x="Head Width (cm)", y="Body Area (m^2)", )+
  theme_bw()



ggplot(Morph, aes(x = age, y = head/back, color=sex, fill=sex)) +
  geom_point(size=1, stroke =1) + 
  geom_smooth(alpha=0.3, linewidth=.5, method="glm")+
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_x_continuous(limits = c(100,310)) + 
  #scale_y_continuous(limits = c(100,310)) + 
  labs(x="Age (years)", y="Head Width / Back Length", )+
  theme_bw()

ggplot(Morph_pre, aes(x = age, y = head/back, color=sex, fill=sex)) +
  geom_point(size=1, stroke =1) + 
  geom_smooth(alpha=0.3, linewidth=.5, method="glm")+
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_x_continuous(limits = c(100,310)) + 
  #scale_y_continuous(limits = c(100,310)) + 
  labs(x="Age (years)", y="Head Width / Back Length", )+
  theme_bw()

ggplot(Morph_post, aes(x = sex, y = head/back)) +
  geom_boxplot(size=1, stroke =1) + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_x_continuous(limits = c(100,310)) + 
  #scale_y_continuous(limits = c(100,310)) + 
  labs(x="Age (years)", y="Head Width / Back Length", )+
  theme_bw()
summary(lm(head/back ~ sex, data = Morph_post))


###Shoulder Height
bl_sh_pre <- subset(bl_sh, bl_sh$age.x<15)

b_s_pre <- lm(formula = log(height) ~ log(length) + sex.x, data = bl_sh_pre)
summary(b_s_pre)

bs_pre<- plot_model(b_s_pre, type = "pred", terms = c("length", "sex.x"), 
                    show.data = TRUE, colors = c("blue3", "red3"), legend.title = "Sex") + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(title = "", x="Back Length (cm)", y="Shoulder Height (cm)")+
  scale_x_continuous(limits = c(100,200)) + 
  scale_y_continuous(limits = c(80,310)) + 
  theme_bw()


bl_sh_post <- subset(bl_sh, bl_sh$age.x>15)

b_s_post <- lm(formula = log(height) ~ log(length) + sex.x, data = bl_sh_post)
summary(b_s_post)

bs_post<- plot_model(b_s_post, type = "pred", terms = c("length", "sex.x"), 
                     show.data = TRUE, colors = c("blue3", "red3"), legend.title = "Sex") + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(title = "", x="Back Length (cm)", y="", legend= "Sex")+
  scale_x_continuous(limits = c(200,300)) + 
  scale_y_continuous(limits = c(80,310)) + 
  theme_bw()

ggarrange(head_pre, head_post, bs_pre, bs_post, labels = "AUTO", common.legend = TRUE, legend = "right")

b_s <- lm(formula = log(height) ~ log(length) * sex.x, data = bl_sh)
summary(b_s)

plot_model(b_s, type = "pred", terms = c("length", "sex.x"), 
                     show.data = TRUE, colors = c("blue3", "red3"), legend.title = "Sex") + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(title = "", x="Back Length (cm)", y="Shoulder Height (cm)", legend= "Sex")+
  theme_bw()


###Accuracy

bl_10 <- subset(bl_mean, bl_mean$sd<10)
mean(bl_10$sd)
mean((bl_10$sd/bl_10$length)*100, na.rm = TRUE)

sh_10 <- subset(sh_mean, sh_mean$sd<10)
mean(sh_10$sd)
mean((sh_10$sd/sh_10$height)*100, na.rm = TRUE)


####Figures----
###Figure 3
Fig3A <- ggplot() +
  geom_point(EMf_preds, size = 1, stroke = .75, mapping = aes(x = age, y = length, color = sex, shape = est)) +
  geom_point(EMm_preds, size = 1, stroke = .75, mapping = aes(x = age, y = length, color = sex, shape = est)) +
  geom_line(EMf_preds, linewidth = 1, mapping = aes(x = age, y = fit, color = sex)) +
  geom_line(EMm_preds, linewidth = 1, mapping = aes(x = age, y = fit, color = sex)) +
  geom_ribbon(EMf_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_ribbon(EMm_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_function(fun = female, color="red", linetype=2)+
  geom_function(fun = male, color="blue", linetype=2)+
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_shape_manual(values = c(19, 1), name = "Age Estimated", labels =c("No", "Yes")) +
  scale_y_continuous(limits = c(90,320), expand = FALSE) +
  scale_x_continuous(limits = c(0,53), expand = FALSE) +
  xlab("") +
  ylab("Back Length (cm)") +
  theme_classic() +
  theme(plot.margin = margin(5, 5, 10, 15),
        panel.border = element_rect(color = "black", linewidth = .75),
        axis.line= element_blank(),
        axis.text = element_text(size = 10),
        axis.title.x = element_text(size = 12, face = "bold", vjust = -1),
        axis.title.y = element_text(size =12, face = "bold", vjust = 3),
        legend.text = element_text(size = 10),
        legend.title = element_text(size = 12, face = "bold")
  )


Fig3B <- ggplot() +
  geom_point(SHf_preds, size = 1, stroke = .75, mapping = aes(x = age, y = height, color = sex, shape = est)) +
  geom_point(SHm_preds, size = 1, stroke = .75, mapping = aes(x = age, y = height, color = sex, shape = est)) +
  geom_line(SHf_preds, linewidth = 1, mapping = aes(x = age, y = fit, color = sex)) +
  geom_line(SHm_preds, linewidth = 1, mapping = aes(x = age, y = fit, color = sex)) +
  geom_ribbon(SHf_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_ribbon(SHm_preds, 
              mapping = aes(x = age, ymin = lwr, ymax = upr, color = NULL, fill=sex), alpha = 0.3) +
  geom_function(fun = f_s, color="red", linetype=2)+
  geom_function(fun = m_s, color="blue", linetype=2)+
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_shape_manual(values = c(19, 1), name = "Age Estimated", labels =c("No", "Yes")) +
  scale_y_continuous(limits = c(90,320), expand = FALSE) +
  scale_x_continuous(limits = c(0,53), expand = FALSE) +
  xlab("Age (years)") +
  ylab("Shoulder Height (cm)") +
  theme_classic() +
  theme(plot.margin = margin(5, 5, 10, 15),
        panel.border = element_rect(color = "black", linewidth = .75),
        axis.line= element_blank(),
        axis.text = element_text(size = 10),
        axis.title.x = element_text(size = 12, face = "bold", vjust = -1),
        axis.title.y = element_text(size =12, face = "bold", vjust = 3),
        legend.text = element_text(size = 10),
        legend.title = element_text(size = 12, face = "bold")
  )

fig3 <- ggarrange(Fig3A, Fig3B, nrow = 2, ncol = 1, labels = "AUTO", font.label = list(size = 16), common.legend = TRUE, legend = "right")
fig3

ggsave(fig3, filename = "~/Documents/R/Fig3.png", width = 8, height = 8, units = c("in"), dpi = 600, bg = "white")

###Figure 4

fig4 <- ggplot(bl_sh, mapping = aes(x = length, y = height, color=sex.x, fill=sex.x)) +
  geom_point(size=1, stroke =1) + 
  geom_smooth(alpha=0.3, linewidth=1, method="glm")+
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_x_continuous(limits = c(100,310), expand = FALSE) + 
  scale_y_continuous(limits = c(100,310), expand = FALSE) + 
  labs(x="Back Length (cm)", y="Shoulder Height (cm)", )+
  theme_classic() +
  theme(plot.margin = margin(5, 5, 10, 15),
        panel.border = element_rect(color = "black", linewidth = .75),
        axis.line= element_blank(),
        axis.text = element_text(size = 10),
        axis.title.x = element_text(size = 12, face = "bold", vjust = -1),
        axis.title.y = element_text(size =12, face = "bold", vjust = 3),
        legend.text = element_text(size = 10),
        legend.title = element_text(size = 12, face = "bold")
  )
fig4
ggsave(fig4, filename = "~/Documents/R/Fig4.png", width = 8, height = 6, units = c("in"), dpi = 600, bg = "white")


###Figure 5
Fig5A <- ggplot(Morph_pre, aes(x = age, y = head, color=sex, fill=sex)) +
  geom_point(size=1, stroke =.75) + 
  geom_smooth(alpha=0.3, linewidth=1, method="lm") +
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_x_continuous(limits = c(0,15), expand = FALSE) + 
  scale_y_continuous(limits = c(30,100), expand = FALSE) + 
  labs(x="", y="Head Width (cm)", )+
  theme_classic() +
  theme(plot.margin = margin(15, 5, 0, 10),
        panel.border = element_rect(color = "black", linewidth = .75),
        axis.line= element_blank(),
        axis.text = element_text(size = 10),
        axis.title = element_text(size = 12, face = "bold"),
        legend.text = element_text(size = 10),
        legend.title = element_text(size = 12, face = "bold")
  )

Fig5B <- ggplot(Morph_post, aes(x = age, y = head, color=sex, fill=sex)) +
  geom_point(size=1, stroke =.75) + 
  geom_smooth(alpha=0.3, linewidth=1, method="lm") +
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_x_continuous(limits = c(15,55), expand = FALSE) + 
  scale_y_continuous(limits = c(30,100), expand = FALSE) + 
  labs(x="", y="", )+
  theme_classic() +
  theme(plot.margin = margin(15, 5, 0, 10),
        panel.border = element_rect(color = "black", linewidth = .75),
        axis.line= element_blank(),
        axis.text = element_text(size = 10),
        axis.title = element_text(size = 12, face = "bold"),
        legend.text = element_text(size = 10),
        legend.title = element_text(size = 12, face = "bold")
  )

Fig5C <- ggplot(Morph_pre, aes(x = age, y = body/10000, color=sex, fill=sex)) +
  geom_point(size=1, stroke =.75) + 
  geom_smooth(alpha=0.3, linewidth=1, method="lm") +
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_x_continuous(limits = c(0,15), expand = FALSE) + 
  scale_y_continuous(limits = c(0,4), expand = FALSE) + 
  labs(x=expression(atop(bold("Age (Years)"), "Pre-Sexual Maturity")), y=expression(bold("Body Area " (m^2))))+
  theme_classic() +
  theme(plot.margin = margin(15, 5, 10, 15),
        panel.border = element_rect(color = "black", linewidth = .75),
        axis.line= element_blank(),
        axis.text = element_text(size = 10),
        axis.title.x = element_text(size = 12, face = "bold", vjust =-1),
        axis.title.y = element_text(size = 12, face = "bold", vjust = 3),
        legend.text = element_text(size = 10),
        legend.title = element_text(size = 12, face = "bold")
  )

Fig5D <- ggplot(Morph_post, aes(x = age, y = body/10000, color=sex, fill=sex)) +
  geom_point(size=1, stroke =.75) + 
  geom_smooth(alpha=0.3, linewidth=1, method="lm") +
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_x_continuous(limits = c(15,55), expand = FALSE) + 
  scale_y_continuous(limits = c(0,4), expand = FALSE) + 
  labs(x=expression(atop(bold("Age (Years)"), "Post-Sexual Maturity")), y="")+
  theme_classic() +
  theme(plot.margin = margin(15, 5, 10, 22),
        panel.border = element_rect(color = "black", linewidth = .75),
        axis.line= element_blank(),
        axis.text = element_text(size = 10),
        axis.title.y = element_text(size = 12, face = "bold"),
        axis.title.x = element_text(size = 12, face = "bold", vjust = -1), 
        legend.text = element_text(size = 10),
        legend.title = element_text(size = 12, face = "bold"))

fig5 <- ggarrange(Fig5A, Fig5B, Fig5C, Fig5D, ncol=2, nrow=2, heights = c(1,1.2), common.legend = TRUE, legend = "right", labels = "AUTO")
fig5
ggsave(fig5, filename = "~/Documents/R/Fig5.png", width = 8, height = 6, units = c("in"), dpi = 600, bg = "white")


###Figure 6
Fig6A<- ggplot(Morph_pre, aes(x = back, y = head, color=sex, fill=sex)) +
  geom_point(size=1, stroke =.75) + 
  geom_smooth(alpha=0.3, linewidth=1, method="lm")+
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_x_continuous(limits = c(100,250), expand = FALSE) + 
  scale_y_continuous(limits = c(30,100), expand = FALSE) + 
  labs(x = expression(atop(bold("Back Length (cm)"), "Pre-Sexual Maturity")), y="Head Width (cm)", )+
  theme_classic() +
  theme(plot.margin = margin(5, 10, 10, 10),
        panel.border = element_rect(color = "black", linewidth = .75),
        axis.line= element_blank(),
        axis.text = element_text(size = 10),
        axis.title.y = element_text(size = 12, face = "bold"),
        axis.title.x = element_text(size = 12, vjust = -1), 
        legend.text = element_text(size = 10),
        legend.title = element_text(size = 12, face = "bold"))

Fig6B<- ggplot(Morph_post, aes(x = back, y = head, color=sex, fill=sex)) +
  geom_point(size=1, stroke =.75) + 
  geom_smooth(alpha=0.3, linewidth=1, method="lm")+
  scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  scale_x_continuous(limits = c(200,300), expand = FALSE) + 
  scale_y_continuous(limits = c(30,100), expand = FALSE) + 
  labs(x = expression(atop(bold("Back Length (cm)"), "Post-Sexual Maturity")), y="", )+
  theme_classic() +
  theme(plot.margin = margin(5, 10, 10, 10),
        panel.border = element_rect(color = "black", linewidth = .75),
        axis.line= element_blank(),
        axis.text = element_text(size = 10),
        axis.title.y = element_text(size = 12, face = "bold"),
        axis.title.x = element_text(size = 12, vjust = -1), 
        legend.text = element_text(size = 10),
        legend.title = element_text(size = 12, face = "bold"))

fig6 <- ggarrange(Fig6A,Fig6B, ncol=2, nrow=1, common.legend = TRUE, legend="right", labels = "AUTO")
fig6
ggsave(fig6, filename = "~/Documents/R/Fig6.png", width = 8, height = 4, units = c("in"), dpi = 600, bg = "white")

###Prediction Table----

breaks_1 <- seq(0, 15, by = 1)
breaks_5 <- seq(15, 50, by = 5)
age_breaks <- c(breaks_1, breaks_5[-1])
age_labels <- paste0(age_breaks[-length(age_breaks)], "-", age_breaks[-1])

library(MASS)
coef_est <- coef(vb_fit_f)
vcov_mat <- vcov(vb_fit_f)
n_sim <- 1000
param_sim <- mvrnorm(n_sim, mu = coef_est, Sigma = vcov_mat)
colnames(param_sim) <- c("Linf", "K", "L0")

pred_matrix <- sapply(1:n_sim, function(i) {
  Linf <- param_sim[i, "Linf"]
  K    <- param_sim[i, "K"]
  L0   <- param_sim[i, "L0"]
  
  sapply(1:(length(age_breaks) - 1), function(j) {
    
    bin_width <- age_breaks[j+1] - age_breaks[j]
    step <- ifelse(bin_width == 1, 0.05, 0.1)
    
    ages_seq <- seq(age_breaks[j], age_breaks[j+1], by = step)
    
    lengths <- Linf - (Linf - L0) * exp(-K * ages_seq)
    
    mean(lengths)
  })
})

ci_table <- data.frame(
  Age = age_labels,
  Mean = apply(pred_matrix, 1, mean),
  Lower = apply(pred_matrix, 1, quantile, 0.025),
  Upper = apply(pred_matrix, 1, quantile, 0.975)
)

library(dplyr)

final_table <- ci_table %>%
  mutate(
    Mean = round(Mean, 1),
    Lower = round(Lower, 1),
    Upper = round(Upper, 1),
    
    CI = paste0(Lower, "–", Upper)
  ) %>%
  dplyr::select(
    Age,
    Mean,
    CI
  )



###More plots----
ggplot(Morph, aes(x=age, y=back, color = sex, fill = sex)) +
  scale_x_log10() +
  geom_point() +
  geom_smooth(method = glm) +
  theme_bw()

ggplot(Morph, aes(x=age, y=back, color = sex, fill = sex)) +
  geom_point() +
  geom_smooth(formula = y ~ log(x)) +
  theme_bw()

mor_mod <- lm(log(back)~log(age) * sex, data = Morph)
summary(mor_mod)
plot_model(mor_mod, type = "pred", terms = c("age", "sex"), 
           show.data = TRUE, colors = c("blue3", "red3"), legend.title = "Sex") + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(title = "", x="Age (Years)", y="Back Length (cm)", legend= "Sex")+
  scale_x_log10(limits = c(0.5,40)) +
  scale_y_log10(limits = c(100,400)) +
  theme_bw()

library(ggplot2)
library(dplyr)

# Make sure sex is a factor
Morph$sex <- factor(Morph$sex,
                    levels = c("F", "M"),
                    labels = c("Female", "Male"))

# Fit model
mor_mod <- lm(log(back) ~ log(age) * sex, data = Morph)

# Create prediction data
newdat <- expand.grid(
  age = seq(min(Morph$age),
            max(Morph$age),
            length.out = 200),
  sex = levels(Morph$sex)
)

# Predict on log scale with confidence intervals
pred <- predict(mor_mod,
                newdata = newdat,
                interval = "confidence")

# Combine predictions with prediction grid
pred_df <- cbind(newdat, pred)

# Back-transform to original scale
pred_df <- pred_df %>%
  mutate(
    fit = exp(fit),
    lwr = exp(lwr),
    upr = exp(upr)
  )

# Plot
ggplot() +
  
  # Confidence ribbons
  geom_ribbon(
    data = pred_df,
    aes(x = age, ymin = lwr, ymax = upr, fill = sex),
    alpha = 0.2
  ) +
  
  # Predicted lines
  geom_line(
    data = pred_df,
    aes(x = age, y = fit, color = sex),
    linewidth = 1.2
  ) +
  
  # Raw data
  geom_point(
    data = Morph,
    aes(x = age, y = back, color = sex),
    alpha = 0.7
  ) +
  
  # Log scales
  scale_x_log10() +
  scale_y_log10() +
  
  labs(
    x = "Age (Years)",
    y = "Back Length (cm)",
    color = "Sex",
    fill = "Sex"
  ) +
  
  theme_bw()

head_mod <- lm(log(head) ~ log(age) * sex, data = Morph)
summary(head_mod)

# Create prediction data
newdat <- expand.grid(
  age = seq(min(Morph$age),
            max(Morph$age),
            length.out = 200),
  sex = levels(Morph$sex)
)

# Predict on log scale with confidence intervals
pred <- predict(head_mod,
                newdata = newdat,
                interval = "confidence")

# Combine predictions with prediction grid
pred_df <- cbind(newdat, pred)

# Back-transform to original scale
pred_df <- pred_df %>%
  mutate(
    fit = exp(fit),
    lwr = exp(lwr),
    upr = exp(upr)
  )

# Plot
ggplot() +
  
  # Confidence ribbons
  geom_ribbon(
    data = pred_df,
    aes(x = age, ymin = lwr, ymax = upr, fill = sex),
    alpha = 0.2
  ) +
  
  # Predicted lines
  geom_line(
    data = pred_df,
    aes(x = age, y = fit, color = sex),
    linewidth = 1.2
  ) +
  
  # Raw data
  geom_point(
    data = Morph,
    aes(x = age, y = head, color = sex),
    alpha = 0.7
  ) +
  
  # Log scales
  scale_x_log10() +
  scale_y_log10() +
  
  labs(
    x = "Age (Years)",
    y = "Head Width (cm)",
    color = "Sex",
    fill = "Sex"
  ) +
  
  theme_bw()

Morph_pre <- subset(Morph, Morph$age<10)
Morph_post <- subset(Morph, Morph$age>=10)

head_pre <- lm(head~age + sex, data = Morph_pre)
summary(head_pre)
A <- plot_model(head_pre, type = "pred", terms = c("age", "sex"), 
           show.data = TRUE, colors = c("blue3", "red3"), legend.title = "Sex") + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(title = "", x="Age (Years)", y="Head Width(cm)", legend= "Sex")+
  theme_bw()

head_post <- lm(head~age + sex, data = Morph_post)
summary(head_post)
B <- plot_model(head_post, type = "pred", terms = c("age", "sex"), 
           show.data = TRUE, colors = c("blue3", "red3"), legend.title = "Sex") + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(title = "", x="Age (Years)", y="Head Width(cm)", legend= "Sex")+
  theme_bw()

body_pre <- lm(body~age * sex, data = Morph_pre)
summary(body_pre)

C <- plot_model(body_pre, type = "pred", terms = c("age", "sex"), 
                show.data = TRUE, colors = c("blue3", "red3"), legend.title = "Sex") + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(title = "", x="Age (Years)", y="Body Area(cm)", legend= "Sex")+
  theme_bw()

body_post <- lm(body~age * sex, data = Morph_post)
summary(body_post)

D <- plot_model(body_post, type = "pred", terms = c("age", "sex"), 
                show.data = TRUE, colors = c("blue3", "red3"), legend.title = "Sex") + 
  #scale_color_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  #scale_fill_manual(name = "Sex", values = c("red3", "blue3"), labels = c("Female", "Male")) +
  labs(title = "", x="Age (Years)", y="Body Area(cm)", legend= "Sex")+
  theme_bw()

ggarrange(A,B,C,D, common.legend = TRUE)
