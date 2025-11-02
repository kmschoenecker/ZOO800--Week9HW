#### ZOO 800 - Homework Week 9 ----
#Kristine Schoenecker
#since I was not in class on Tuesday or Thursday, I just worked on the homework individually


#Load libraries
library("tidyverse")

#### Objective 1 ----
####Part A

#note for myself, in this exercise we are using a the uniform distribution
#uniform distribution is NOT the same as the normal distribution
#uniform distribution will be more of a rectangle while normal is a bell curve
#in a uniform function, all outcomes are likely to occur

#So, for this part, I think we would enter our equation first
#Then we can just pull 100 random numbers to use from our uniform distribution
#which is between 0 and 10

#generate some random numbers from the uniform distribution
set.seed(123) #reproducible random numbers

#I ran the set seed function and then tried generating random numbers multiple times
#Since they should be the same under the set seed function, but that is not happening
#not sure why

X <- round(runif(n = 100, min = 0, max = 10)) #using round to generate integers instead of decimals
X

hist(X) #check to see if my values were forming the distribution I was looking for

#generate random numbers from the normal distribution, using rnorm

E <- rnorm(n = 100, mean = 0, sd = 1) #sd = 1 is the default for a normal distribution
E #when sd is 1

E2 <- rnorm(n = 100, mean = 0, sd = 10)
E2 #when sd is 10

E3 <- rnorm(n = 100, mean = 0, sd = 25)
E3

hist(E)
#Enter equation
#save constants

alpha <- 5
beta <- 3.5


y <- alpha + beta*X + E
y 

y2 <- alpha + beta*X + E2
y2

y3 <- alpha + beta*X + E3
y3

#save our x and y values as a df?

df_sd1 <- data.frame(X_values = X, Y_values = y)

df_sd10 <- data.frame(X_values = X, Y_values = y2)

df_sd25 <- data.frame(X_values = X, Y_values = y3)

#I think I can actually save these all as one data frame,

df_all <- data.frame(X_values = X, Y_when_sd1 = y, Y_when_sd10 = y2, Y_when_sd25 = y3)
df_all #this will be easier to use with facet wrapping, I think

#make this df long format, better for ggplot

df_long <- df_all %>% 
  pivot_longer(
    cols = 2:4,
    names_to = "SD",
    values_to = "Y_Value"
  )

####Part B - graph and create multipanel figure

#individual graphs 

#graph for when sd = 1
sd1_plot <- ggplot(data = df_sd1, aes(X_values, Y_values)) +
  geom_point()

sd1_plot

#graph for when sd = 10
sd10_plot <- ggplot(data = df_sd10, aes(X_values, Y_values)) +
  geom_point()

sd10_plot

#graph for when sd = 25
sd25_plot <- ggplot(data = df_sd25, aes(X_values, Y_values)) +
  geom_point()

sd25_plot

#multipanel figure

multi_fig <- ggplot(df_long, aes(x = X_values, y = Y_Value)) +
  geom_point() +
  facet_wrap(vars(SD))

multi_fig

#As the error increases in our observations, the data get messier.
#Harder to tell if there is a pattern and the direction of the pattern.

#### Objective 2 ----

# Part A: Using simulations of coin flips (Bernoulli trials), plot the probability (number of times out of 100) that 
#you determine the coin is significantly unfair (alpha < 0.05) for 1 to 20 coin flips when p = 0.55.

#When we look at alpha < 0.05, this should tip us off that we are constructing a hypothesis test!

#State our hypotheses
# 

#simulate binomial data values
set.seed(123) #keeps results reproducible
coin_flips <- rbinom(20, n = 100, prob = 0.55) #n = 20 since we are doing 20 coin flips
coin_flips

summary(coin_flips)
hist(coin_flips)

#I don't think the above approach is correct. This is just generating random values at this probability level.
# Not really giving me a good way to determine if the coin is unfair

#I peaked at Elizabeth's github for help (I did ask her about it)
#I ended up using Elizabeth's code (which she also consulted Nathan on)

set.seed(123)      # reproducible results
sims <- 100        # "out of 100" simulations per n (as you requested)
ns <- 1:20         # number of flips
ps <- c(0.55, 0.60, 0.65)

# empty list to collect results
res_list <- list()

for (p in ps) {
  for (n in ns) {
    # simulate `sims` experiments each with `n` flips and success probability `p`
    successes <- rbinom(n = sims, size = n, prob = p)
    # compute p-values for one-sided test H0: p=0.5 vs H1: p>0.5
    pvals <- sapply(successes, function(k) binom.test(k, n, p = 0.5, alternative = "greater")$p.value)
    power_est <- mean(pvals < 0.05)   # fraction of sims where we reject H0
    res_list[[length(res_list) + 1]] <- tibble(n = n, p = p, power = power_est)
  }
}

results <- bind_rows(res_list)

# make p a factor for plotting colors / legend order
results <- results %>% mutate(p = factor(p))

# Plot: simulated power curves
ggplot(results, aes(x = n, y = power, color = p)) +
  geom_line(size = 1) +
  geom_point(size = 1.5) +
  scale_x_continuous(breaks = ns) +
  labs(
    title = "Simulated probability of detecting an unfair coin (one-sided binomial test)",
    subtitle = "Each point = proportion (out of 100 simulations) where p-value < 0.05",
    x = "Number of coin flips (n)",
    y = "Probability of detecting unfairness (power)",
    color = "True p"
  ) +
  theme_bw() +
  theme(panel.grid.minor = element_blank())