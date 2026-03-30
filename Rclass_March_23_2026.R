# Assign the iris data to a variable
# we will run a 1-way anova to determine
# differences between the 3 cultivars

iris <- iris
summary(iris)

# ANOVAs are strange in that we must run it before we check the assumptions

boxplot(iris$Sepal.Length~iris$Species)

anova1=aov(iris$Sepal.Length ~ iris$Species)
summary(anova1)

# We need to make sure this is valid.
plot(anova1)

shapiro.test(residuals(anova1))

library(car)

leveneTest(iris$Sepal.Length~iris$Species)

tukeys1=TukeyHSD(anova1)

plot(tukeys1)

# Compare all versus one control
library(DescTools) #install.packages(("DescTools"))

dunnett1 <- DunnettTest(iris$Sepal.Length~iris$Species, control = "virginica")

dunnett1

penguins <- penguins

summary(penguins)

boxplot(penguins$body_mass~penguins$species*penguins$sex, cex.axis=0.5)

choose(6,2) # 15 possible combinations

penguin_anova2 <- aov(body_mass~species*sex, data = penguins)
summary(penguin_anova2)

leveneTest(body_mass~species*sex, data = penguins)

shapiro.test(residuals(penguin_anova2))
plot(penguin_anova2)

interaction.plot(x.factor = penguins$species,
                 trace.factor = penguins$sex,
                 response = penguins$body_mass)
interaction.plot(x.factor = penguins$sex,
                 trace.factor = penguins$species,
                 response = penguins$body_mass)
summary(penguin_anova2)

### STOP!!!! We have a significant interaction
# We must do post-hoc tests

tukeys2 <- TukeyHSD(penguin_anova2)

tukeys2

#### We can also look at "simple" main effects (one-way anovas within other factors)

simple1 <- aov(body_mass~species, data=penguins[which(penguins$sex=="male"),])
summary(simple1)
TukeyHSD(simple1)

simple2 <- aov(body_mass~species, data=penguins[which(penguins$sex=="female"),])
summary(simple2)
TukeyHSD(simple2)


simple3 <- aov(body_mass~sex, data=penguins[which(penguins$species=="Adelie"),])
summary(simple3)

simple4 <- aov(body_mass~sex, data=penguins[which(penguins$species=="Chinstrap"),])
summary(simple4)

simple5 <- aov(body_mass~sex, data=penguins[which(penguins$species=="Gentoo"),])
summary(simple5)

# Let's look at other possible questions

boxplot(penguins$body_mass~penguins$island*penguins$sex)

#                                     * means check each one as well as the interaction
penguin_anova3 <- aov(body_mass~island*sex, data=penguins)

# Do the LevenTest and shapiro test to, but we're skipping that for now

interaction.plot(x.factor = penguins$island,
                 trace.factor = penguins$sex,
                 response = penguins$body_mass)

summary(penguin_anova3) # no significant interaction

### so the interaction shouldn't even be in the model.

#                                     + means check each one, but no interaction
penguin_anova4 <- aov(body_mass~island+sex, data=penguins)
summary(penguin_anova4)

tukeys4=TukeyHSD(penguin_anova4)
tukeys4

#### Now we will attempt a repeated measures ANOVA (test using sphericity)

#install.packages("datarium")
library(datarium)
library(reshape2)
#install.packages("rstatix")
library(rstatix)

esteem <- selfesteem # wide format (1 sample per line, even if multiple measures of same patient)
summary(esteem)

esteem_long <- melt(esteem, id.vars=c("id")) # to go the opposite direction, see the "decast" operation
esteem_long

names(esteem_long) <- c("id", "time", "score")

esteem_long$id <- factor(esteem_long$id)

repmod <- anova_test(score~time+Error(id/time),data=esteem_long )
summary(repmod)
repmod


badmod <- aov(score~time, data=esteem_long)
summary(badmod) # This could give misleading results

TukeyHSD(repmod) # dang (doesn't work on anova_test)
TukeyHSD(badmod) # There are no good post-hoc tests for repeated measures in R

pwc <- esteem_long %>% pairwise_t_test(score~time, paired = TRUE, p.adjust.method = "fdr")

#### Now for the non-parametric versions (These look at medians instead of means)
# These are called Kruskal-wallis analyses

kruskal1 <- kruskal.test(iris$Sepal.Length~iris$Species)
summary(kruskal1) # dang 
kruskal1

### The post-hoc test is called the Dunn test
dunn_test(formula = Sepal.Length~Species,data=iris)

#install.packages("ARTool")
library(ARTool)

art1 <- art(body_mass~species*sex, data=penguins[complete.cases(penguins),])
art1

anova(art1)

art_repeat_measures <- art(score~time+Error(id/time), data=esteem_long)
anova(art_repeat_measures)

#install.packages("emmeans")
library(emmeans)

test_result_estimated_marginal_means <- emmeans(artlm(art_repeat_measures,"time"),".") 
pairs(contrast(test_result_estimated_marginal_means))
