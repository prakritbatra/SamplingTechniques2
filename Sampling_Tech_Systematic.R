# Load necessary libraries
library(ggplot2)
library(tidyr)

# 1. Define Input Parameters
subgroups <- c("Subgroup A", "Subgroup B", "Subgroup C", "Subgroup D")
N_h <- c(2000, 1500, 1000, 500)  # Population sizes
S_h <- c(12, 25, 18, 30)         # Standard Deviation (Variability)
cost_h <- c(10, 25, 40, 60)      # Expected Cost + Time per unit
V_target <- 2.0                  # Target Variance (Precision/Bias limit)

# 2. Calculate Optimal Total Sample Size (n)
# Formula for n under optimal allocation to achieve target variance V
W_h <- N_h / sum(N_h)
numerator <- (sum(W_h * S_h * sqrt(cost_h))) * (sum(W_h * S_h / sqrt(cost_h)))
n_total <- numerator / V_target

# 3. Calculate Allocation per Subgroup
allocation_weights <- (W_h * S_h / sqrt(cost_h)) / sum(W_h * S_h / sqrt(cost_h))
n_h <- round(n_total * allocation_weights)

# 4. Create Data Frame for Plotting
df_plot <- data.frame(
  Subgroup = subgroups,
  SampleSize = n_h,
  CostTime = cost_h,
  Variability = S_h
)

# 5. Plot the Design of Experiment
ggplot(df_plot, aes(x = Subgroup, y = SampleSize, fill = CostTime)) +
  geom_bar(stat = "identity", alpha = 0.8) +
  geom_line(aes(y = Variability * 2, group = 1), color = "red", size = 1) +
  scale_y_continuous(sec.axis = sec_axis(~./2, name = "Variability (S_h)")) +
  scale_fill_gradient(low = "#56B4E9", high = "#002060") +
  labs(title = "Experimental Design: Optimal Sample Allocation",
       subtitle = "Bar height = Sample Size | Color = Cost/Time | Red Line = Variability",
       x = "Subgroups",
       y = "Required Sample Size (n_h)",
       fill = "Cost + Time") +
  theme_minimal()

# Display results
print(data.frame(Subgroup = subgroups, Allocated_n = n_h))