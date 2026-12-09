# MATH 2265 Final Project: Data Center Floor Space and Power Capacity
#Kevin Rustia and Earvin Paras

# Entering the data
data <- data.frame(
  building = c(
    "PHX2 - Phoenix DC3", "Redhawk", "ASH2 - Lockridge DC2",
    "ATL2 - Fayetteville DC1", "Columbus 4", "HIL2 - Hillsboro DC5",
    "PHX2 - Phoenix DC2", "PHX2 - Phoenix DC5", "RIC2 - Richmond DC2",
    "VA-3", "DFW20", "Ashburn 1", "HIL2 - Hillsboro DC2",
    "HIL2 - Hillsboro DC3", "MAN1 - Manassas DC3", "PHX2 - Phoenix DC1",
    "RIC2 - Richmond DC1", "SDC Quincy - Building E", "Switch Citadel 02",
    "Switch Keep Campus 03", "IAD73 - Building M2", "PDX12",
    "ASH2 - Lockridge DC1", "ASH3 - Shellhorn DC2", "ASH3 - Shellhorn DC1",
    "HIL2 - Hillsboro DC1", "IAD42 - Building R", "NTT CH1 Campus",
    "NTT SV1 Campus", "SFO4-B", "Stream ORDA CHI 1"
  ),
  floor_space = c(
    368600, 336677, 272610, 444780, 256000, 332776, 286641, 334719,
    341013, 389649, 108454, 455000, 332784, 332519, 272583, 337334,
    332776, 211790, 316500, 278780, 264000, 552862, 308630, 300775,
    310388, 331670, 433590, 226000, 160450, 62942, 131403
  ),
  power_mw = c(
    45, 80, 22.5, 57, 49.95, 36, 36, 42, 36, 44, 10, 120, 36, 36,
    15, 42, 36, 56, 55, 35, 16, 36, 55, 42, 42, 36, 48, 36, 16, 3.3, 31
  )
)

# Check the data
head(data)
summary(data)

# Basic statistics
mean(data$floor_space)
median(data$floor_space)
sd(data$floor_space)

mean(data$power_mw)
median(data$power_mw)
sd(data$power_mw)

# Correlation between floor space and power capacity
cor(data$floor_space, data$power_mw)
cor.test(data$floor_space, data$power_mw)

# Linear regression
# Floor space is divided by 100,000 to make the numbers easier to read.
data$floor_space_100k <- data$floor_space / 100000

# Calculate predicted values and errors
predicted_values <- fitted(model)
errors <- data$power_mw - predicted_values

# Error graph
plot(predicted_values, errors,
     main = "Error Graph",
     xlab = "Predicted Power Capacity (MW)",
     ylab = "Error (Actual - Predicted)",
     pch = 19,
     col = "purple")

# Add a zero-error line
abline(h = 0, col = "red", lwd = 2)

model <- lm(power_mw ~ floor_space_100k, data = data)
summary(model)

#Prediction Errors
errors <- residuals(model)

#Error for every data center
errors

#Average size of the errors
mean(abs(errors))

#Largest positive and negative errors
max(errors)
min(errors)

#Overall typical error
sqrt(mean(errors^2))

# Scatterplot with the regression line
plot(data$floor_space_100k, data$power_mw,
     main = "Floor Space & Power Capacity of Data Centers",
     xlab = "Floor space (100,000 square feet)",
     ylab = "Power capacity (MW)",
     pch = 19,
     col = "blue")
abline(model, col = "red", lwd = 2)

#To bypass scientific notation
options(scipen=999)

#Histogram of floor space
hist(data$floor_space, main="Floor Space of Data Centers",
     xlab="Floor space (square feet)",
     col="lightblue")

#Histogram of power capacity
hist(data$power_mw,
     main="Power Capacity of Data Centers",
     xlab="Power capacity (MW)",
     col="forestgreen")

#Boxplots
boxplot(data$floor_space,
        main="Data Center Floor Space",
        ylab="Square feet",
        col="lightblue")

boxplot(data$power_mw,
        main="Data Center Power Capacity",
        ylab="Megawatts",
        col="forestgreen")