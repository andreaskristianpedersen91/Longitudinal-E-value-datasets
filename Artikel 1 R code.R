# Load libraries
library(haven)
library(dplyr)
library(ggplot2)

# Load dataset
Maindataset <- read_dta("~/Ph.d/Article12/DivorceData(QJE)/Til Death MASTER DATA streamlined.dta")

# Filter the men out
Maindataset <- Maindataset %>%
  filter(sex == 2, !is.na(state), !is.na(suiciderate_jag))
View(Maindataset)
# Compute legaldivorce variable
Maindataset$legaldivorce <- Maindataset$year - Maindataset$divyear
Maindataset$legaldivorce[Maindataset$legaldivorce < 0] <- 0

# Convert to factors
Maindataset$legaldivorce <- as.factor(Maindataset$legaldivorce)
Maindataset$state <- as.factor(Maindataset$state)
Maindataset$year <- as.factor(Maindataset$year)
Maindataset$suiciderate_jag<-Maindataset$suiciderate_jag*100000
# Fit linear model
fit <- lm(suiciderate_jag ~ legaldivorce +year+ state +afdcmax+afdcrolls+roevwade+femep+stateur+lnpersinc +sa14t19+sa20t29+sa30t39+sa40t49+sa50t59+sa60t69+sa70t79+sa80t89+sa90pl+ shwhite+shblack+shracoth+ as.factor(st), data = Maindataset)
names(Maindataset)
# Observed predictions


Maindataset$Y1 <- predict(fit, newdata = Maindataset)


# Counterfactual: set legaldivorce = "0" for everyone
data_cf <- Maindataset
data_cf$legaldivorce <- factor("0", levels = levels(Maindataset$legaldivorce))
data_cf$Y0 <- predict(fit, newdata = data_cf)

# Merge counterfactual predictions
Maindataset$Y0 <- data_cf$Y0

# Convert year to numeric for plotting
Maindataset$year <- as.numeric(as.character(Maindataset$year))
View(Maindataset)
# Collapse by year to get means
Collapseddataset <- Maindataset %>%
  group_by(year,state) %>%
  summarise(Y0 = mean(Y0)*stpopgender,
            Y1 = mean(Y1)*stpopgender,
            stpopgender=mean(stpopgender)) %>%
  group_by(year) %>%
  summarise(Y0 = sum(Y0),
            Y1 = sum(Y1),
            stpopgender=sum(stpopgender),
            ) %>%
as.data.frame()
Collapseddataset$Y0<-Collapseddataset$Y0/Collapseddataset$stpopgender
Collapseddataset$Y1<-Collapseddataset$Y1/Collapseddataset$stpopgender
T_X_state<-Maindataset %>% group_by(state) %>% summarise(T_X = mean(divyear)*max(stpopgender), stpopgender=max(stpopgender))
T_X<-sum(T_X_state$T_X)/sum(T_X_state$stpopgender)
T_X
# Plot
ggplot(Collapseddataset, aes(x = year)) +
  geom_line(aes(y=Y1, color="Observed")) +
  geom_line(aes(y=Y0, color="Illegal")) +
  xlab("Year")+ylab("National suicide rate pr. 100000")+scale_color_manual(values=c("Observed"= "blue", "Illegal" = "red"))+labs(color="Divorce")
       


Table<-subset(Collapseddataset, select = c("year","Y0", "Y1"))
Table$ATE<-Collapseddataset$Y1-Collapseddataset$Y0
names(Table)<-c("Year","Illegal", "Legal","Average treatment effect")

Table


values <- Table$`Average treatment effect`

# Function to compute successive differences
diff_n <- function(x, n) {
  for (i in seq_len(n)) {
    x <- diff(x)
  }
  return(x)
}

# Store results in a long-format data frame for plotting
plots_data <- lapply(1:32, function(n) {
  data.frame(
    Diff_Order = n,
    Period = Table$Year[(n+1):nrow(Table)],  # Adjust time axis for lost rows
    Diff_Value = diff_n(values, n)
  )
}) %>% bind_rows()

# Create plots
plot_list <- lapply(1:5, function(n) {
  ggplot(filter(plots_data, Diff_Order == n),
         aes(x = Period, y = Diff_Value, group = 1)) +
    geom_line() +
    geom_point() +
    theme_minimal() +
    labs(
      title = paste(n, "Order Difference"),
      x = "Period",
      y = paste0("Difference (Order ", n, ")")
    ) +
    geom_smooth(
      method = "gam",
      formula = y ~ s(x, bs = "cs"),
      se = FALSE,
      color = "blue",
      linewidth = 1
    )+
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
})

# Display plots
plot_list[[1]]
plot_list[[2]]
plot_list[[3]]
valuesnew<-abs(values)
valuesnew
library(shiny)
runApp("//Rsyd.net/homedir$/0035/afe2eg/My Documents/Ph.d/Artikel3/app.R")



