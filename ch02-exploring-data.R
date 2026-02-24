# Install packages

# install.packages("reshape2")
# install.packages("sqldf")
# install.packages("patchwork")

# Loading packages
library(tidyverse)
library(reshape2)
library(sqldf)
library(patchwork)


# Importing data
draft <- read_csv("data/draft.csv")

## Return the dimension of your data
dim(draft)

# Wrangling data

## Removing variables
draft <- select(draft, -c(3, 4, 16:24))

## Removing observations
draft <- draft[-c(90, 131),]

## Viewing data
glimpse(draft)

head(draft, 3)

tail(draft, 3)

## Converting variable types
class(draft$Year)

draft$Year <- as.factor(draft$Year)
draft$Tm <- as.factor(draft$Tm)
draft$Born <- as.factor(draft$Born)
draft$From <- as.factor(draft$From)
draft$To <- as.factor(draft$To)

class(draft$Year)

## Creating derived variables
mutate(draft, Born2 = ifelse(Born == "us", "USA", "WORLD")) -> draft
draft$Born2 <- as.factor(draft$Born2)

draft$College[is.na(draft$College)] <- 0
mutate(draft, College2 = ifelse(College == 0, 0, 1)) -> draft
draft$College2 <- as.factor(draft$College2)

levels(as.factor(draft$Pos))
draft$Pos2 <- draft$Pos
draft$Pos2 <- recode(draft$Pos2,
                     "C" = "Center",
                     "C-F" = "Big",
                     "F" = "Forward",
                     "F-C" = "Big",
                     "F-G" = "Swingman",
                     "G" = "Guard",
                     "G-F" = "Swingman")
draft$Pos <- as.factor(draft$Pos)
draft$Pos2 <- as.factor(draft$Pos2)
levels(draft$Pos2)

head(draft)


# Exploratory data analysis (EDA)

## Computing basis statistics
summary(draft)

sd(draft$G)
sd(draft$MP)
sd(draft$WS)

## Returning data
sqldf("SELECT min(WS), Player, Tm, Pk, Year FROM draft")

sqldf("SELECT max(WS), Player, Tm, Pk, Year FROM draft")

sqldf("SELECT min(G), Player, Tm, Pk, Year FROM draft")

sqldf("SELECT max(G), Player, Tm, Pk, Year FROM draft")

sqldf("SELECT min(MP), Player, Tm, Pk, Year FROM draft")

sqldf("SELECT max(MP), Player, Tm, Pk, Year FROM draft")

sqldf("SELECT min(Age), Player, Tm, Pk, Year FROM draft")

sqldf("SELECT max(Age), Player, Tm, Pk, Year FROM draft")


## Computing and visualizing frequency distributions

### HISTOGRAMS
p1 <- ggplot(draft, aes(x = WS)) +
  geom_histogram(fill = "royalblue3", color = "royalblue3", bins = 8) +
  labs(title = "Career Win Shares Distribution of NBA First-Round Selections",
       subtitle = "2000-09 NBA Drafts",
       x = "Career Win Shares",
       y = "Frequency") +
  theme(plot.title = element_text(face = "bold"))

print(p1)


sqldf("SELECT COUNT(*) FROM draft WHERE WS >= 75")

sqldf("SELECT COUNT(*) FROM draft WHERE WS < 75")

sqldf("SELECT COUNT (*) FROM draft WHERE WS <= 25")

### BOXPLOTS
p2 <- ggplot(draft, aes(x = College2, y = WS)) +
  geom_boxplot(color = "orange4", fill = "orange1") +
  labs(title = "Career Win Shares Distribution of NBA First-Round Selections",
       x = "",
       y = "Career Win Shares",
       subtitle = "2000-09 NBA Drafts") +
  stat_summary(fun = mean, geom = "point", shape = 20, size = 8, color = "white", fill = "white") +
  theme(plot.title = element_text(face = "bold")) +
  facet_wrap(~Born2) +
  scale_x_discrete(breaks = c(0, 1),
                   labels = c("No College", "College"))

print(p2)

### BOXPLOTS: The distribution of win shares by year or draft class
p3 <- ggplot(draft, aes(x = Year, y = WS)) +
  geom_boxplot(color = "dodgerblue4", fill = "dodgerblue") +
  labs(title = "Year-over-Year Win Shares Distribution of NBA First-Round Selections",
       x = "",
       y = "Win Shares",
       subtitle = "2000-09 NBA Drafts") +
  stat_summary(fun = mean, geom = "point", shape = 20, size = 8, color= "white", fill = "white") +
  theme(plot.title = element_text(face = "bold"))

print(p3)

### TABLES

draft %>%
  summarize(MIN = min(WS),
            LQ = quantile(WS, .25),
            UQ = quantile(WS, .75),
            AVG = mean(WS),
            M = median(WS),
            MAX = max(WS)) -> first_tibble
print(first_tibble)


draft %>%
  group_by(Year) %>%
  summarize(avg = mean(WS)) -> second_tibble
print(second_tibble)


#### The number of players in the draft data set who accrued 75 or more win shares
draft %>%
  group_by(Year) %>%
  tally(WS >= 75) -> third_tibble
print(third_tibble)

sqldf("SELECT Player, Pk FROM draft WHERE WS >= 75 AND Year == 2001")

sqldf("SELECT Player, Pk, WS
      FROM draft WHERE WS >= 75 AND Year == 2003 ORDER BY WS DESC")

#------------------------------------------------------------------
draft %>%
  filter(WS >= 75) %>%
  group_by(Year) %>%
  summarize(avg = mean(Pk)) -> fourth_tibble
print(fourth_tibble)

sqldf("SELECT AVG(Pk) FROM draft WHERE WS >= 75")
#------------------------------------------------------------------

draft %>%
  filter(WS >= 75) %>%
  group_by(Year) %>%
  summarize(med = median(Pk)) -> fifth_tibble
print(fifth_tibble)  

sqldf("SELECT MEDIAN(Pk) FROM draft WHERE WS >= 75")

#------------------------------------------------------------------

draft %>%
  filter(WS >= 100) %>%
  group_by(Year) %>%
  summarize(avg = mean(Pk)) -> sixth_tibble

sqldf("SELECT AVG(Pk) FROM draft WHERE WS >= 100")
#------------------------------------------------------------------
draft %>%
  filter(WS >= 100) %>%
  group_by(Year) %>%
  summarize(med = median(Pk)) -> seventh_tibble
print(seventh_tibble)

sqldf("SELECT MEDIAN(Pk) FROM draft WHERE WS >= 100")
#------------------------------------------------------------------
draft %>%
  filter(WS <= 25) %>%
  group_by(Year) %>%
  summarize(avg = mean(Pk),
            med = median(Pk)) -> eighth_tibble
print(eighth_tibble)

sqldf("SELECT AVG(Pk), MEDIAN(Pk) FROM draft WHERE WS <=25")
#-----------------------------------------------------------------
draft %>%
  filter(WS <= 5) %>%
  group_by(Year) %>%
  summarize(avg = mean(Pk),
            med = median(Pk)) -> ninth_tibble
print(ninth_tibble)

sqldf("SELECT AVG(Pk), MEDIAN(Pk) FROM draft WHERE WS <= 5")
#-----------------------------------------------------------------

### Count of players in the draft data set where the variable WS is less than 5
sqldf("SELECT COUNT(*) FROM draft WHERE WS < 5")


### The number of players in draft who finished their NBA careers with a negative numbers of win shares
sqldf("SELECT COUNT(*) FROM draft WHERE WS < 0")
