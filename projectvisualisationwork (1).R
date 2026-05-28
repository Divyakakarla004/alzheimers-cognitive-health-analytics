
install.packages("reshape2")

# Load libraries
library(ggplot2)
library(reshape2)
getwd();
data <- read.csv("C:\\Users\\kdivy\\OneDrive\\Desktop\\AIT assignments\\project\\Cleaned_Alzheimers_Healthy_Aging_Data.csv")  # Replace with actual file path
#Demographic and Socioeconomic Analysis

# Summary statistics
summary(data$Data_Value)
head(data)

##Demographic and Socioeconomic Analysis
ggplot(data, aes(x = Stratification1)) +
  geom_bar(fill = "lightblue", color = "black", alpha = 0.7) +
  labs(title = "Age Group Distribution of Alzheimer's Patients", x = "Age Group", y = "Frequency") +
  theme_minimal()

# Bar chart: Alzheimer’s risk by demographic group
# Create a bar plot for income categories if 'Class' represents income
ggplot(data, aes(x = Class)) + 
  geom_bar(fill = "lightcoral", color = "black", alpha = 0.7) + 
  labs(title = "Income Distribution", x = "Income Category", y = "Frequency") +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    axis.title = element_text(size = 14),
    axis.text.x = element_text(size = 8, angle = 45, hjust = 1, vjust = 1),  
    plot.margin = margin(10, 10, 10, 20)  
  )

# Heatmap for distribution of Age vs Income by Cognitive Score
library(reshape2)

# Melt the data for better visualization
data_melted <- melt(data, id.vars = c("Stratification1", "Class"), measure.vars = "Data_Value")
ggplot(data_melted, aes(x = Stratification1, y = Class, fill = value)) +
  geom_tile() +
  scale_fill_gradient(low = "lightblue", high = "darkblue") +
  labs(title = "Heatmap of Cognitive Scores by Age Group and Income", x = "Age Group", y = "Income Category") +
  theme_minimal()

## Health Markers and Cognitive Decline
##Boxplot: Cognitive Scores by Group
ggplot(data, aes(x = Stratification1, y = Data_Value, fill = Stratification1)) +
  geom_boxplot() +
  labs(title = "Cognitive Scores by Group", x = "Treatment Group", y = "Cognitive Score") +
  theme_minimal()


## Impact of Medical Treatments
##Grouped Bar Chart: Impact of Treatments
ggplot(data, aes(x = Stratification1, fill = Data_Value_Type)) +
  geom_bar(position = "dodge") +
  labs(title = "Impact of Treatments on Cognitive Health", x = "Group", y = "Count") +
  theme_minimal()


## Protective Factors Against Alzheimer's
##Bar Chart: Nutrition and Exercise


ggplot(data, aes(x = Data_Value, y = reorder(Stratification2_Combined, Data_Value), fill = Stratification2_Combined)) +
  geom_bar(stat = "identity") +
  scale_fill_brewer(palette = "Set3") +  
  labs(title = "Impact of Protective Factors Against Alzheimer's", 
       x = "Impact Value", 
       y = "Factors") +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 10),  
        legend.position = "none") 

# Bar plot showing the count of each treatment or lifestyle factor group and their corresponding cognitive score impact
ggplot(data, aes(x = Stratification2_Combined, fill = as.factor(Data_Value_Type))) +
  geom_bar(position = "dodge") +
  labs(title = "Impact of Treatments or Lifestyle Factors on Alzheimer's Progression", 
       x = "Treatment or Lifestyle Factor", 
       y = "Count of Patients") +
  scale_fill_manual(values = c("lightblue", "lightgreen", "lightcoral")) +  
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  




