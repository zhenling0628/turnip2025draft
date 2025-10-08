rm(list=ls())
WORK_SPACE="D:/2024_09_turnip_last_version_manuscript_pictures/"
setwd(WORK_SPACE)

###################Fig.2 tetravalent comparision test##########################################################
###################Fig.2 tetravalent comparision test##########################################################
###################Fig.2 tetravalent comparision test##########################################################
###################Fig.2 tetravalent comparision test##########################################################
library(sqldf)
library(ggplot2)

library(tidyverse)
library(agricolae) 
library(car)
library(reshape2)
library(ggprism)
library(ggsignif)
library(ggpubr)

df=read.table( "1.4.average number_20240827.txt",head=TRUE,fill=T,sep = "\t" )
head(df)

qqPlot(lm(df$values ~ df$group, data=df), simulate=TRUE, main="Q-Q Plot", lables=FALSE)


##Normality test of data
shapiro.test(df$values)
# Bartlett's test
bartlett.test(df$values ~ df$group, data=df)
# Levene's test, which is not sensitive to the normality of the original data
leveneTest(df$values ~ df$group, data=df)

######Variance test########
variance<-aov(values ~ group, data=df)
variance
summary(variance)

#Multiple comparisons were performed without correcting P values.
MC <- LSD.test(variance,"group", p.adj="none")#The results show: Mark letter method out$group
GB<- group_by(df,group)#Data Conversion
error <- summarise(GB,sd(values,na.rm = T))#Calculation error
#Organize the data
error2 <- merge(error ,MC$group,by.x="group",by.y = "row.names",all = F)


label<-error2$groups

p1 <- ggplot(df, aes(group, values, fill = group)) +  # Specify data and coordinates
  stat_boxplot(geom = "errorbar", width = 0.1, size = 0.8) +  # Add error bars
  geom_boxplot(position = "dodge", fill = NA) +  # Draw the boxplot with no fill
  ggtitle("boxplot") +  # Add a title
  geom_text(data = error2, aes(x = group, y = values + 5, label = label), color = "red", fontface = "bold") +  # Add letter labels
  geom_jitter(alpha = 0.8, width = 0.2, size = 1) +  # Add jitter points
  theme_prism(
    palette = "candy_bright",              
    base_fontface = "plain",  # Font style, can be bold, plain, italic              
    base_family = "Times New Roman",  # Change to Times New Roman font
    base_size = 16,  # Font size
    base_line_size = 0.8,  # Axis line thickness
    axis_text_angle = 45  # Axis text angle
  ) +
  scale_fill_manual(values = rep("white", length(unique(df$group)))) +  # Set all fill colors to white
  theme(
    legend.position = 'none',  # Remove the legend
    panel.border = element_rect(color = "black", fill = NA, size = 1),  # Add black border around the plot
    axis.line = element_line(color = "black", size = 1),  # Black axis lines
    axis.line.y = element_line(color = "black", size = 1),  # Ensure y-axis line thickness matches
    panel.background = element_rect(fill = "white", color = "black"),  # White background with black border
    plot.background = element_rect(fill = "white", color = "black")  # Ensure the outermost border is black
  ) +
  scale_y_continuous(limits = c(0, 15))  # Set y-axis limits
  p1
  
pdf("1.4.average number_20240827.pdf")
print(p1)
dev.off()
 

###################Fig.6 pollen viability test##########################################################
###################Fig.6 pollen viability test##########################################################
###################Fig.6 pollen viability test##########################################################
###################Fig.6 pollen viability test##########################################################

# importdata
dat <- read.table('pollen_viability_data_20240924.txt',head=T,fill=T,sep = "\t" )


# Convert data from wide format to long format
dat_long <- dat %>%
  pivot_longer(cols = c(A_repeat, B_repeat), 
               names_to = "repeat", 
               values_to = "values")

# View the converted long format data
print(dat_long)

# Perform the Kruskal-Wallis test
kruskal_test <- kruskal.test(values ~ sample, data = dat_long)

# Output Kruskal-Wallis test results
print(kruskal_test)


library(FSA)

# Dunn's test with Bonferroni correction
dunn_result <- dunnTest(values ~ sample, data = dat_long, method = "none")

# Output Dunn's test results
print(dunn_result)


library(rcompanion)

# Get the p-value for Dunn's test
dunn_pvals <- dunn_result$res$P.adj

# Generate letter labels to indicate significant groups
old_result <- cldList(comparison = dunn_result$res$Comparison, 
                      p.value = dunn_pvals, 
                      threshold = 0.01)

# View the generated significant grouping results
print(old_result)

# Merge the significant groups into the original dataset
dat_long <- merge(dat_long, old_result, by.x = "sample", by.y = "Group")


# Generate box plots and add significant letter labels
p1 <- ggplot(dat_long, aes(x = sample, y = values)) +
  geom_boxplot() +  
  geom_jitter(position = position_jitter(0.1), size = 2.0, color = "darkgrey", alpha = 0.8) +  
  stat_summary(fun = mean, geom = "point", shape = 19, size = 2.5, color = "blue") +  
  geom_text(aes(x = sample, y = max(values) + 2, label = Letter),  
            color = "red", 
            fontface = "bold", 
            size = 3) +  
  theme_classic() +
    theme_prism(
    palette = "candy_bright",  
    base_family = "Arial",  
    base_fontface = "bold",  # Font style, can be bold, plain, italic              
    base_size = 16,  # Font size
    base_line_size = 0.8,  # Axis line thickness
    axis_text_angle = 45  # Axis text angle
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) + 
    theme(
    legend.position = 'none',  # Remove the legend
    panel.border = element_rect(color = "black", fill = NA, size = 1),  # Add black border around the plot
    axis.line = element_line(color = "black", size = 1),  # Black axis lines
    axis.line.y = element_line(color = "black", size = 1),  # Ensure y-axis line thickness matches
    panel.background = element_rect(fill = "white", color = "black"),  # White background with black border
    plot.background = element_rect(fill = "white", color = "black")  # Ensure the outermost border is black
  )+
  scale_y_continuous(limits = c(75, 105))  # Set y-axis limits

p1

###################Fig.S8 seed setting test##########################################################
###################Fig.S8 seed setting test##########################################################
###################Fig.S8 seed setting test##########################################################
###################Fig.S8 seed setting test##########################################################


df=read.table( "1.5.seed_setting_for_4x_2xcontrols_20240923.txt",head=TRUE,fill=T,sep = "\t" )
head(df)


qqPlot(lm(df$values ~ df$group, data=df), simulate=TRUE, main="Q-Q Plot", lables=FALSE)


shapiro.test(df$values)

bartlett.test(df$values ~ df$group, data=df)

leveneTest(df$values ~ df$group, data=df)


variance<-aov(values ~ group, data=df)
variance
summary(variance)


MC <- LSD.test(variance,"group", p.adj="none")
GB<- group_by(df,group)
error <- summarise(GB,sd(values,na.rm = T))

error2 <- merge(error ,MC$group,by.x="group",by.y = "row.names",all = F)


label<-error2$groups


# Create a data frame for segments
segment_data <- df %>%
  group_by(group) %>%
  summarise(min_value = min(values), max_value = max(values)) %>%
  mutate(yend = max_value + 1)  # Adjust yend for visibility

p1 <- ggplot(df, aes(x = group, y = values)) +  # Specify data and coordinates
  geom_jitter(position = position_jitter(0.1), size = 2.0, color = "darkgrey", alpha = 0.8) +  # Add jitter points
  stat_summary(fun = mean, geom = "point", shape = 19, size = 2.5, color = "blue") +  # Add mean points
  geom_segment(data = segment_data, aes(x = group, xend = group, y = min_value, yend = yend), 
               color = "black", size = 0.5) +  # Add vertical lines
  ggtitle("Boxplot") +  # Add a title
  geom_text(data = error2, aes(x = group, y = values + 5, label = label), color = "red", fontface = "bold") +  # Add letter labels
  theme_prism(
    palette = "candy_bright",              
    base_fontface = "plain",  # Font style
    base_size = 16,  # Font size
    base_line_size = 0.8,  # Axis line thickness
    axis_text_angle = 45  # Axis text angle
  ) +
  theme(
    legend.position = 'none',  # Remove the legend
    panel.border = element_rect(color = "black", fill = NA, size = 1),  # Add black border around the plot
    axis.line = element_line(color = "black", size = 1),  # Black axis lines
    panel.background = element_rect(fill = "white", color = "black"),  # White background with black border
    plot.background = element_rect(fill = "white", color = "black")  # Ensure the outermost border is black
  ) +
  scale_y_continuous(limits = c(0, 18))  # Set y-axis limits
  
p1   

# Print the plot
print(p1)








