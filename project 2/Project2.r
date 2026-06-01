# Load necessary libraries
install.packages("ggplot2", repos = "https://cloud.r-project.org")
library(ggplot2)

# Read the CSV file with specified NA strings
data<-read.csv("C:\\Users\\HP\\OneDrive\\Desktop\\Decodelabs internship\\dirty_cafe_sales.csv",na.strings = c("", " ", "NA", "N/A", "NULL", "UNKNOWN", "ERROR"))

# Print the data columns name, first 6 rows, last 6 rows, and structure of the data table
print("Data columns name:")
print(names(data))
print("First 6 rows of the data table:")
print(head(data))
print("Last 6 rows of the data table:")
print(tail(data))
str(data)

#Convert data types of columns to appropriate types
data$Quantity = as.integer(data$Quantity)
data$Price.Per.Unit = as.numeric(data$Price.Per.Unit)
data$Total.Spent = as.numeric(data$Total.Spent)

#DATA CLEANING
#Check for duplicated rows and remove them
duplicated(data)
print("number of duplicated rows:")
print(sum(duplicated(data)))
clean_data <- unique(data)
print("number of duplicated rows after Data cleaning:")
print(sum(duplicated(clean_data)))

#Check for missing values and remove rows with missing values
is.na(clean_data)
print("number of cells with no value")
print(sum(is.na(clean_data)))
clean_data1 <- na.omit(clean_data)
print("number of cells with no value after Data cleaning:")
print(sum(is.na(clean_data1)))

#Identify and remove outliers in the numeric columns (Quantity, Price Per Unit, Total Spent)
boxplot(clean_data1$Quantity , clean_data1$Price.Per.Unit, clean_data1$Total.Spent)
outliers_quantity    <- boxplot.stats(clean_data1$Quantity)$out
outliers_price  <- boxplot.stats(clean_data1$Price.Per.Unit)$out
outliers_total     <- boxplot.stats(clean_data1$Total.Spent)$out
outlier_rows <- which(
clean_data1$Quantity %in% outliers_quantity |
clean_data1$Price.Per.Unit %in% outliers_price |
clean_data1$Total.Spent %in% outliers_total |
clean_data1$Quantity < 0 |
clean_data1$Price.Per.Unit < 0 |
clean_data1$Total.Spent < 0
)
print(outlier_rows)
clean_data2 <- clean_data1[-outlier_rows, ]

#DATA ANALYSIS
#print the details of the clened data table
print("More details about the data:")
print(paste("The dimensions of the data table are:", dim(clean_data2)))
print(paste("The number of columns in the data table is:", length(clean_data2)))
str(clean_data2)
print("Summary of the data:")
print(summary(clean_data2))
print("First 6 rows in the table after Data Cleaning:")
print(head(clean_data2))
print("Last 6 rows in the table after Data Cleaning:")
print(tail(clean_data2))

#Filter the data based on Payment Method and Location
creditcard <- clean_data2[clean_data2$Payment.Method == "Credit Card", ]
cash <- clean_data2[clean_data2$Payment.Method == "Cash", ]
digitalwallet <- clean_data2[clean_data2$Payment.Method == "Digital Wallet", ]

takeaway <- clean_data2[clean_data2$Location == "Takeaway", ]
In_store <- clean_data2[clean_data2$Location == "In-store", ]

#k-means clustering on the numeric columns (Quantity, Price Per Unit, Total Spent) to identify potential customer segments
Kmean_clustering <- kmeans(clean_data2[, c("Quantity", "Price.Per.Unit", "Total.Spent")], centers = 3)
clean_data2$Cluster <- as.factor(Kmean_clustering$cluster)
print(Kmean_clustering)

#Data Visualization
#Create a pie chart to show the distribution of Payment Methods and Location
par(mfrow=c(2,2))
counts <- c(
nrow(creditcard),
nrow(cash),
nrow(digitalwallet)
)
percentage = paste0(round(100 * counts / sum(counts)), "%")
pie(counts,
labels = percentage,
main="Payment Method Distribution",
col=c("lightblue","pink","white"))
legend("bottomright",
legend = c("Credit Card","Cash","Digital Wallet"),
fill=c("lightblue", "pink" , "white"))

count <- c(
nrow(takeaway),
nrow(In_store)
)
percentage = paste0(round(100 * count / sum(count)), "%")
pie(count,
labels = percentage,
main="Location Distribution",
col=c("lightblue","pink"))
legend("bottomright",
legend = c("Takeaway","In-store"),
fill=c("lightblue", "pink"))

#Boxplot to show the distribution of numeric variables (Quantity, Price Per Unit, Total Spent) after deleting outliers
boxplot(clean_data2$Quantity, clean_data2$Price.Per.Unit, clean_data2$Total.Spent,
main="Numeric Variables Distribution",
names=c("Quantity", "Price Per Unit", "Total Spent"),
col=c("lightblue", "lightgreen", "salmon"))

#Scatter plot to show the relationship between Price Per Unit and Total Spent, colored by cluster assignment from k-means clustering
plot(x    = clean_data2$Price.Per.Unit,
y    = clean_data2$Total.Spent,
col  = Kmean_clustering$cluster,
pch  = 19,
main = "Price Per Unit vs Total Spent",
xlab = "Price Per Unit",
ylab = "Total Spent")
points(Kmean_clustering$centers[, "Price.Per.Unit"],
Kmean_clustering$centers[, "Total.Spent"],
col = 1:3, pch = 8, cex = 2)
legend("bottomright",
legend = c("Cluster 1", "Cluster 2", "Cluster 3"),
col    = 1:3,
pch    = 19)

# #Line plot to show the average Price Per Unit and Quantity ordered for each Item
# avg_data <- aggregate(cbind(Price.Per.Unit, Quantity) ~ Item, data = clean_data2, FUN = mean)
# print(ggplot(avg_data, aes(x = Item)) +
# geom_line(aes(y = Price.Per.Unit, color = "Avg Price Per Unit ($)", linetype = "Avg Price Per Unit ($)", group = 1), linewidth = 1) +
# geom_point(aes(y = Price.Per.Unit, color = "Avg Price Per Unit ($)"), size = 3) +
# geom_line(aes(y = Quantity * (5 / 3.2), color = "Avg Quantity Ordered", linetype = "Avg Quantity Ordered", group = 1), linewidth = 1) +
# geom_point(aes(y = Quantity * (5 / 3.2), color = "Avg Quantity Ordered"), size = 3, shape = 1) +
# scale_y_continuous(
#     name = "Price Per Unit ($)",
#     limits = c(0, 6),
#     sec.axis = sec_axis(~ . * (3.2 / 5), name = "Avg Quantity", breaks = seq(0, 3.2, by = 0.5))
# ) +
# scale_color_manual(values = c("Avg Price Per Unit ($)" = "#378ADD", "Avg Quantity Ordered" = "#1D9E75")) +
# scale_linetype_manual(values = c("Avg Price Per Unit ($)" = "solid", "Avg Quantity Ordered" = "dashed")) +
# labs(
#     title = "Price Per Unit vs Quantity Ordered by Item",
#     x = "Item",
#     color = NULL,
#     linetype = NULL
# ) +
# theme_minimal() +
# theme(
#     axis.title.y.left  = element_text(color = "#378ADD"),
#     axis.text.y.left   = element_text(color = "#378ADD"),
#     axis.title.y.right = element_text(color = "#1D9E75"),
#     axis.text.y.right  = element_text(color = "#1D9E75"),
#     legend.position    = "top",
#     panel.grid.minor   = element_blank()
# ))