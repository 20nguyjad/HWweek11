# HW Week 11 
# J. Nguyen

# load packages used for both objectives
library(tidyverse)
library(ggfortify)



#### Objective 1 ####

## I realized that HW 10 was TOTALLY wrong
## so I just redid the distributions

# 100 pairs, uniform distribution 
#lognormal distribution for error
n <- 100
X <- runif(n, 0, 3)
error <- rlnorm(n, meanlog = 0, sdlog = 1) 

yint <- 1 # real y-int
slope <- 0.75 # real slope

# create Y values including simulated error
Y <- yint + slope * X + error

# randomly assign species (so there is no relationship due to species)
species <- sample(c("Grey", "Red"), n, replace = TRUE) 

# make dataframe include the generated X, Y, and species variables
data <- data.frame(X, Y, species)

# rename to fit squirrel storyline
# squirrel body mass avg 1-1.5 lbs
# they probably eat way more nuts than this???
data <- data %>% rename(BodyMassPounds = X)
data <- data %>% rename(NutsConsumedPerDay = Y)

ggplot(data = data, aes(x = BodyMassPounds, y = NutsConsumedPerDay, color = species)) + geom_point() + geom_smooth(method = "lm")

# Fit ANCOVA model
ancova_model <- lm(NutsConsumedPerDay ~ BodyMassPounds * species, data = data)

# View summary
summary(ancova_model)

write.csv(data, "SquirrelsEatNuts.csv")

# You love feeding squirrels in your backyard. They need to eat nuts to survive, or they will slowly starve to death. Your neighbor’s mom also likes watching the squirrels, and she wants to know which species eats more nuts per day. She wants an answer by the end of the day.  Otherwise, she will send the grandkids to egg your car.







#### Objective 2 ####
## Code from Lucas ##


# Congrats, you are in charge of a fish hatchery.  You have  phenotypes of true-
# breeding brook trout.  Your fishermen want trout stocked that are easier to 
# catch, because they suck.  Besides there are stupid naming conventions that
# are usual for strains of trout, you refer to them as snub-nose and round-nose
# trout.  Find the hungrier trout (those that have a higher feeding rate)

#Do brook trout vary in feeding rate based on the length of their mouth?

TroutFeeding <- read.csv("trout_feeding.csv")

ggplot(data = TroutFeeding, aes(x = Mouth_Length, y = Feed_Rate, color = Mouth_Type)) + geom_point()

Mod1 <- lm(Feed_Rate ~ Mouth_Length * Mouth_Type, data = TroutFeeding)
Mod2 <- lm(Feed_Rate ~ Mouth_Length + Mouth_Type, data = TroutFeeding)
Mod3 <- lm(Feed_Rate ~ Mouth_Type, data = TroutFeeding)

summary(Mod1)
summary(Mod2)
summary(Mod3)

ggplot(data = TroutFeeding, aes(x = Mouth_Length, y = Feed_Rate, color = Mouth_Type)) + geom_point() + geom_smooth(method = "lm")

# There is significant difference in feeding rate for mouth types, with no significant influence from mouth length. This means that the snub-nose trout are hungrier, and therefore should be easier to catch. Managers should be stocking more snub-nosed trout to appease the angry fishermen. 

# The results of the ANOVA look pretty good -- there is a significant difference between the mouth types, but no relationship with mouth length. I confirmed this with Lucas. There is a lot of variability (within the groups), so it doesnt account for everything. 




