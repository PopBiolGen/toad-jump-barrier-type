library(readr)
library(ggplot2)
toad_id <- read_csv("toad_id.csv")
toad_trials <- read_csv("toad_trials.csv")

# Toad size & sex data:

# Size distribution
ggplot(toad_id, aes(x=sul))+
  geom_histogram(bins = 20)
ggplot(toad_id, aes(x=weight))+
  geom_histogram(bins = 20)
# By sex
ggplot(toad_id, aes(x=sul))+
  geom_histogram(bins = 20)+
  facet_wrap(.~sex)
ggplot(toad_id, aes(x=weight))+
  geom_histogram(bins = 20)+
  facet_wrap(.~sex)

# Change all toads <x cm to Juv?

# SUL vs Weight
ggplot(toad_id, aes(x=sul, y=weight, col=sex))+
  geom_point(size=1.5)
# 2:1 male:female bias
table(toad_id$sex)

### Merge dataframes

toads <- merge(toad_id, toad_trials, by='id')
toads$remain <- toads$remain.am * toads$remain.pm
toads$rep <- paste(toads$arena.id, toads$date.trial)

write.csv(toads, file='toad_jump.csv')

toad_jump %>% count(sex)
summary(toad_jump$weight)
sd(toad_jump$weight)
summary(toad_jump$sul)
sd(toad_jump$sul)

ggplot(toad_jump, aes(x=sul, y=weight, col=sex))+
  geom_point(size=1.5)
ggplot(toad_jump, aes(x=sex, y=weight))+
  geom_boxplot()

# Escape/remain by treatment
ggplot(toads)+
  geom_bar(aes(x=treatment, fill=as.factor(remain)))
# Escape/remain by arena
ggplot(toads)+
  geom_bar(aes(x=arena.id, fill=as.factor(remain)))
# Escape/remain by arena*date
ggplot(toads)+
  geom_bar(aes(x=trial, fill=as.factor(remain)))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))

t1 <- table(toads$treatment, toads$remain)
19/(19+61)

# Affect of size
part <- subset(toads, treatment == 'partial')
ggplot(part, 
       aes(x=sul, y=weight, shape=sex, col=as.factor(remain)))+
  geom_point(size=4) #+facet_grid(.~treatment)

ggplot(toads, 
       aes(x=sul, y=weight, shape=as.factor(remain), col=as.factor(treatment)))+
  geom_point(size=2)

ggplot(toads, aes(x=sul, y=weight, shape=sex, col=as.factor(remain)))+
  geom_point(size=2)+
  facet_grid(treatment~.)

ggplot(toads, aes(x=sul, y=weight, shape=sex, col=as.factor(remain)))+
  geom_point()+
  facet_grid(arena.id~date.trial)

