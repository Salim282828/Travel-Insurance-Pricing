# ============================================================
# TRAVEL INSURANCE RISK ANALYSIS AND PREMIUM PRICING
# Author: Salim Ouled-Mohamed
# Date: December 2026
#
# Objective: Evaluate travel insurance risk, estimate premiums
# and assess portfolio profitability through Monte Carlo
# simulation and stress testing.

# Importing the cleaned data
insurance <- read.csv(file.choose(), na.strings = c("", "NA"))
dim(insurance)
head(insurance)
str(insurance)
summary(insurance)
# Binary claim variable
insurance$claim_binary <- ifelse(insurance$Claim == "Yes", 1, 0)
table(insurance$claim_binary)
mean(insurance$claim_binary)
# Investigating potential anomalies 
sum(insurance$age == 0, na.rm = TRUE)
sum(insurance$duration > 365, na.rm = TRUE)
sum(insurance$duration > 730, na.rm = TRUE)
insurance[which(insurance$duration > 730),
          c("product_name", "duration", "Destination", "Claim")] #This displays 
#only the four relevant columns for the 15 unusual observations. 

# Exploratory data analysis
library(ggplot2)
library(dplyr)

# Adjusting unusually long travel durations
#14 out of 15 observations exceeding 730 days belong to the Ticket Protector product
#which suggests a potential systematic recording issue.
insurance$duration_adjusted <- ifelse(
  insurance$duration > 730, NA, insurance$duration
)

# Claim probability by age group 
insurance$age_group <- cut(        #Creating age groups
  insurance$age,
  breaks = c(0, 25, 35, 45, 60, Inf),
  labels = c("Under 25", "25-34", "35-44", "45-59", "60+"),
  right = FALSE
)

age_analysis <- insurance %>%      #Calculating claim probability for each age group
  filter(!is.na(age_group)) %>%
  group_by(age_group) %>%
  summarise(
    total_policies = n(),
    total_claims = sum(claim_binary),
    claim_probability = mean(claim_binary)
  )

age_analysis

# Visualizing claim probability by age group
overall_probability <- mean(insurance$claim_binary)

age_plot <- ggplot(age_analysis,
                   aes(x = age_group, y = claim_probability)) +
  
  geom_col(fill = "#204A72", width = 0.65) +
  
  geom_hline(yintercept = overall_probability,
             color = "#D97732",
             linetype = "dashed",
             linewidth = 1) +
  
  geom_text(aes(label = scales::percent(claim_probability,
                                        accuracy = 0.01)),
            vjust = -1.2,
            size = 4) +
  
  scale_y_continuous(
    labels = scales::label_percent(),
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Travel Insurance Claim Probability by Age Group",
    subtitle = "Dashed line represents the overall claim probability (1.475%)",
    x = "Age Group",
    y = "Claim Probability",
    caption = "Source: Travel insurance dataset | Analysis by Salim Ouled-Mohamed"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold")
  )

age_plot

# Saving the age group visualization

ggsave("claim_probability_by_age.png",
       plot = age_plot,
       width = 10,
       height = 6,
       dpi = 300,
       bg = "white")

# Claim probability by travel duration
insurance$duration_group <- cut(
  insurance$duration_adjusted,
  breaks = c(0, 7, 14, 30, 60, 90, Inf),
  labels = c("1-7 days", "8-14 days", "15-30 days",
             "31-60 days", "61-90 days", "91+ days"),
  right = TRUE
)

duration_analysis <- insurance %>%
  filter(!is.na(duration_group)) %>%
  group_by(duration_group) %>%
  summarise(
    total_policies = n(),
    total_claims = sum(claim_binary),
    claim_probability = mean(claim_binary)
  )

duration_analysis

# Visualizing claim probability by travel duration
duration_plot <- ggplot(duration_analysis,
                        aes(x = duration_group,
                            y = claim_probability)) +
  
  geom_col(fill = "#204A72", width = 0.65) +
  
  geom_hline(yintercept = overall_probability,
             color = "#D97732",
             linetype = "dashed",
             linewidth = 1) +
  
  geom_text(aes(label = scales::percent(claim_probability,
                                        accuracy = 0.01)),
            y = 0.003,
            color = "white",
            fontface = "bold",
            size = 4) +
  
  scale_y_continuous(
    labels = scales::label_percent(),
    expand = expansion(mult = c(0, 0.10))
  ) +
  
  labs(
    title = "Travel Insurance Claim Probability by Trip Duration",
    subtitle = "Dashed line represents the overall claim probability (1.475%)",
    x = "Trip Duration",
    y = "Claim Probability",
    caption = "Source: Travel insurance dataset | Analysis by Salim Ouled-Mohamed"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold")
  )

duration_plot

ggsave("claim_probability_by_duration.png",
       plot = duration_plot,
       width = 10,
       height = 6,
       dpi = 300,
       bg = "white")

# Claim probability by destination
destination_analysis <- insurance %>%
  group_by(Destination) %>%
  summarise(
    total_policies = n(),
    total_claims = sum(claim_binary),
    claim_probability = mean(claim_binary)
  ) %>%
  filter(total_policies >= 500) %>%
  arrange(desc(claim_probability))

destination_analysis

# Visualizing claim probability by destination
destination_plot <- ggplot(destination_analysis,
                           aes(x = reorder(Destination, claim_probability),
                               y = claim_probability)) +
  
  geom_col(fill = "#204A72", width = 0.7) +
  
  geom_hline(yintercept = overall_probability,
             color = "#D97732",
             linetype = "dashed",
             linewidth = 1) +
  
  geom_text(aes(label = scales::percent(claim_probability,
                                        accuracy = 0.01)),
            hjust = -0.2,
            size = 3.5) +
  
  coord_flip() +
  
  scale_y_continuous(
    labels = scales::label_percent(),
    expand = expansion(mult = c(0, 0.20))
  ) +
  
  labs(
    title = "Travel Insurance Claim Probability by Destination",
    subtitle = "Destinations with at least 500 policies | Overall claim rate: 1.475%",
    x = NULL,
    y = "Claim Probability",
    caption = "Source: Travel insurance dataset | Analysis by Salim Ouled-Mohamed"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold")
  )

destination_plot
ggsave("claim_probability_by_destination.png",
       plot = destination_plot,
       width = 11,
       height = 8,
       dpi = 300,
       bg = "white")

# Claim probability by insurance product
product_analysis <- insurance %>%
  group_by(product_name) %>%
  summarise(
    total_policies = n(),
    total_claims = sum(claim_binary),
    claim_probability = mean(claim_binary),
    average_sales = mean(net_sales)
  ) %>%
  filter(total_policies >= 500) %>%
  arrange(desc(claim_probability))

product_analysis

# Visualizing claim probability by insurance product 
product_plot <- ggplot(product_analysis,
                       aes(x = reorder(product_name, claim_probability),
                           y = claim_probability)) +
  
  geom_col(fill = "#204A72", width = 0.7) +
  
  geom_hline(yintercept = overall_probability,
             color = "#D97732",
             linetype = "dashed",
             linewidth = 1) +
  
  geom_text(aes(label = scales::percent(claim_probability,
                                        accuracy = 0.01)),
            hjust = -0.2,
            size = 3.5) +
  
  coord_flip() +
  
  scale_y_continuous(
    labels = scales::label_percent(),
    expand = expansion(mult = c(0, 0.20))
  ) +
  
  labs(
    title = "Travel Insurance Claim Probability by Product",
    subtitle = "Products with at least 500 policies | Overall claim rate: 1.475%",
    x = NULL,
    y = "Claim Probability",
    caption = "Source: Travel insurance dataset | Analysis by Salim Ouled-Mohamed"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold")
  )

product_plot
ggsave("claim_probability_by_product.png",
       plot = product_plot,
       width = 11,
       height = 7,
       dpi = 300,
       bg = "white")

# Actuarial pricing model

# 1. Defining model assumptions 
# Claim severity is assumed due to unavailable payout data
claim_probability <- mean(insurance$claim_binary)
average_severity <- 2000
expense_ratio <- 0.20
profit_margin <- 0.10
# Calculating pure premium 
pure_premium <- claim_probability * average_severity
# Calculating the gross premium 
gross_premium <- pure_premium / (1- expense_ratio - profit_margin)
# Calculating expected expenses and profit 
expected_expenses <- gross_premium * expense_ratio
expected_profit <- gross_premium * profit_margin

round(pure_premium, 2)
round(gross_premium, 2)
round(expected_expenses, 2)
round(expected_profit, 2)
# Under the assumed average claim of $2000, the expected loss per policy is $29.50.
# A gross premium of $42.14 is required to achieve a target profit margin of 10%
# and expense ratio of 20%.

# Risk-based pricing by travel duration
duration_pricing <- duration_analysis %>%
  mutate(      #Mutate creates additional columns 
    pure_premium = claim_probability * average_severity,
    
    gross_premium = pure_premium /
      (1 - expense_ratio - profit_margin),
    
    expected_profit = gross_premium * profit_margin
  )

duration_pricing
#Risk-based premiums range from approximately $18 to $96. Long travel durations
#are associated with higher observed claim probabilities and consequently higher 
#modelled premiums. The model assums constant claim severity across duration groups.

# MONTE-CARLO SIMULATION
# Simulating 100 000 insurance policies
set.seed(123)

n_policies <- 100000

simulated_duration <- sample(
  duration_pricing$duration_group,
  size = n_policies,
  replace = TRUE,
  prob = duration_pricing$total_policies
)

table(simulated_duration)
# Assigning claim probabilities and premiums
simulated_portfolio <- data.frame(
  duration_group = simulated_duration
) %>%
  left_join(duration_pricing, by = "duration_group")

head(simulated_portfolio)
# Simulating claim occurrences using Bernoulli trials
simulated_portfolio$claim_occurred <- rbinom(
  n = n_policies,
  size = 1,
  prob = simulated_portfolio$claim_probability
)
# Simulating claim severity using an exponential distribution

simulated_portfolio$claim_cost <- ifelse(
  simulated_portfolio$claim_occurred == 1,
  rexp(n_policies, rate = 1 / average_severity),
  0
)
# Average cost among reported claims
mean(simulated_portfolio$claim_cost[
  simulated_portfolio$claim_occurred == 1
])
# Total insurance losses
sum(simulated_portfolio$claim_cost)
# Maximum individual loss
max(simulated_portfolio$claim_cost)

#4.5 Portfolio profitability analysis

# Total premium revenue
total_revenue <- sum(simulated_portfolio$gross_premium)

# Total operating expenses
total_expenses <- total_revenue * expense_ratio

# Total claim payments
total_losses <- sum(simulated_portfolio$claim_cost)

# Portfolio profit
portfolio_profit <- total_revenue - total_expenses - total_losses

# Realized profit margin
realized_margin <- portfolio_profit / total_revenue

# Loss ratio
loss_ratio <- total_losses / total_revenue

# Displaying results
round(total_revenue, 2)
round(total_expenses, 2)
round(total_losses, 2)
round(portfolio_profit, 2)
round(realized_margin * 100, 2)
round(loss_ratio * 100, 2)

# Summarizing simulated claims

table(simulated_portfolio$claim_occurred)

mean(simulated_portfolio$claim_occurred)
# Realized profitability may differ from the targeted 10% margin
# due to random variation in claim frequency and severity.

# Stress testing
# Defining stress scenarios

stress_test <- data.frame(
  scenario = c("Baseline",
               "Higher Frequency",
               "Higher Severity",
               "Combined Stress"),
  
  frequency_factor = c(1, 1.20, 1, 1.20),
  
  severity_factor = c(1, 1, 1.30, 1.30)
)
# Calculating financial outcomes under each scenario
stress_test <- stress_test %>%
  mutate(
    total_claim_cost = total_losses *
      frequency_factor * severity_factor,
    profit = total_revenue - total_expenses -
      total_claim_cost,
    
    profit_margin = round(profit / total_revenue * 100, 2)
  )

stress_test
#Increasing claim frequency by 20% leads to negative profitability. Increasing claim
#severity by 30% produces even greater losses. Combined stress increases total
#claim costs by 56%. These scenarios demonstrate the sensitivity of profitability to
#change in claim frequency and severity. 

# BREAK-EVEN ANALYSIS
# Maximum total claim costs before profitability becomes negative
break_even_losses <- total_revenue - total_expenses
# Maximum percentage increase in claim costs before breaking even
break_even_increase <- portfolio_profit / total_losses
round(break_even_losses, 2)
round(break_even_increase * 100, 2) #This calculates how much claim costs can 
#increase before the insurer starts losing money.

# REPEATED MONTE CARLO SIMULATION
# Simulating 1,000 possible portfolio outcomes

set.seed(456)

n_simulations <- 1000

simulated_profits <- replicate(n_simulations, {
  
  # Simulating claim occurrences
  claims <- rbinom(
    n = n_policies,
    size = 1,
    prob = simulated_portfolio$claim_probability
  )
  
  # Simulating total claim costs
  losses <- sum(rexp(sum(claims),
                     rate = 1 / average_severity))
  
  # Calculating portfolio profit
  total_revenue - total_expenses - losses
  
})

# Statistical analysis of simulated profits
# Average simulated profit
round(mean(simulated_profits), 2)

# Standard deviation of profit
round(sd(simulated_profits), 2)

# Minimum and maximum profit
round(min(simulated_profits), 2)
round(max(simulated_profits), 2)

# Estimated probability of financial loss
round(mean(simulated_profits < 0) * 100, 2)

# 5th and 95th percentiles
round(quantile(simulated_profits, c(0.05, 0.95)), 2)
#Average simulated profit was approximately $415,519,with a standard deviation of $105,635.
#Approximately 90% of simulated profits fell between $245,067 and $594,772.
#No negative profits were observed across 1,000 simulations. This does not imply 
#that financial losses are impossible.The portfolio remained profitable under 
#simulated baseline conditions but was vulnerable to systematic increases in 
#claim frequency and severity under stress testing.

# Distribution of simulated portfolio profits
profit_data <- data.frame(profit = simulated_profits)
profit_plot <- ggplot(profit_data, aes(x = profit)) +
  geom_histogram(
    bins = 35,
    fill = "#204A72",
    color = "white",
    alpha = 0.9
  ) +geom_vline(
    xintercept = mean(simulated_profits),
    color = "#D97732",
    linetype = "dashed",
    linewidth = 1.2
  ) +
  
  geom_vline(
    xintercept = quantile(simulated_profits, c(0.05, 0.95)),
    color = "#238B76",
    linetype = "dashed",
    linewidth = 1
  ) +
  
  scale_x_continuous(
    labels = scales::label_dollar()
  ) +
  
  labs(
    title = "Distribution of Simulated Portfolio Profits",
    subtitle = "1,000 simulations of 100,000 travel insurance policies",
    x = "Portfolio Profit ($)",
    y = "Number of Simulations",
    caption = "Orange: Mean profit | Green: 5th and 95th percentiles"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold")
  )

profit_plot

ggsave("monte_carlo_profit_distribution.png", #to save the graph
       plot = profit_plot,
       width = 10,
       height = 6,
       dpi = 300,
       bg = "white")

# Model limitations : 
# Historical claim severity data was unavailable.
# Average claim severity was assumed to be $2,000.
# Claim costs were modelled using an exponential distribution.
# Individual claim occurrences were assumed to be independent.
# Claim severity was assumed constant across duration groups.
# Stress scenarios are illustrative and do not represent forecasts.

#EXPORTING RESULTS

write.csv(stress_test, "stress_test_results.csv",
          row.names = FALSE)

write.csv(duration_pricing, "duration_pricing.csv",
          row.names = FALSE)
write.csv(profit_data, "simulated_profits.csv",
          row.names = FALSE)

