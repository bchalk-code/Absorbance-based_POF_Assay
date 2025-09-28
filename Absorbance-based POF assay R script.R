require(tidyverse)
require(multcompView)
library(readxl)

#import excel file and change "excel_file_name" to the name of your file
#df <- read_excel("C:/Users/Bryan/OneDrive - University of Guelph/GvdM Summer work/FDC1 and PAD1/20250922 W_I_eBAT1_1848_R.xlsx")
df <- clean_df
head(df)

#list of strains
strainlist <- unique(df$Strain)
strainlist

#summary data frame with means and standard deviation
df2 <- df |> 
  group_by(Strain, Type) |> 
  summarise(mean_abs = mean(Measurements),
            sd_delta = sd(Measurements),   
            n_delta = n(),   
            SE_delta = sd(Measurements)/sqrt(n()))
head(df2)

#ANOVA TukeyHSD with compact letter display
df_aov <- df |> 
  filter(Strain != "blank")
df_aov <- aov(Measurements ~ Strain, data = df_aov)
df_tukey <- TukeyHSD(df_aov)
cld <- multcompLetters4(df_aov, df_tukey)
cld
#extracting the compact letter display and adding to the summary table by matching strain name
cld_df <- as.data.frame.list(cld$Strain) #converts cld list to dataframe
cld_df
#extract strains from rownames and make into a column
cld_df2 <- cld_df |> 
  tibble::rownames_to_column("Strain") |> 
  select("Strain", "Letters") 
cld_df2
#match cld dataframe to summary table via strain name
df_cld <- left_join(df2, cld_df2, by = c("Strain" = "Strain"))
head(df_cld)

#90% CI of the the POF- control
#POF- strain name
POF_neg_control <- "Sterling"
#replicate number
n <- df2 |> 
  filter(Strain == POF_neg_control) |> 
  ungroup() |> 
  select(n_delta) |> 
  as.numeric()
n
#mean
xbar <- df2 |> 
  filter(Strain == POF_neg_control) |> 
  ungroup() |> 
  select(mean_abs) |> 
  as.numeric()
xbar
#standard deviation         
s <- df2 |> 
  filter(Strain == POF_neg_control) |> 
  ungroup() |> 
  select(sd_delta) |> 
  as.numeric()
s
#calculate the 90% confidence interval and calculate the lower boundary
margin <- qt(0.9,df=n-1)*s/sqrt(n)
lowerinterval <- xbar - margin
lowerinterval

#create plot with mean abs, error bars of standard deviation, cld, and red line for 90% CI of POF- control
df_cld |> 
  filter(Type != "blank") |> 
  ggplot(aes(reorder(Strain,mean_abs), mean_abs, fill = Type))+
  geom_col()+
  geom_errorbar(aes(ymin = mean_abs-sd_delta, 
                    ymax=mean_abs+sd_delta), 
                width = 0.2) +
  labs(x = "Strain",
       y = "Remaining ferulic acid (abs at 325 nm)")+
  
  theme_minimal()+
  theme(axis.text.x = element_text(angle = 90, 
                                   vjust = 0.4, 
                                   hjust = 1,
                                   size = 18))+
  geom_hline(yintercept = lowerinterval,
             linetype = "dashed",
             color = "red",
             linewidth = 0.75)+
  geom_text(aes(label = Letters, y = mean_abs + sd_delta), vjust = -0.5, size = 8)+
  scale_fill_viridis_d()+
  theme(legend.title=element_blank(),
        axis.line = element_line(colour = "black"),
        text = element_text(size = 22),
        panel.grid.major = element_blank(), panel.grid.minor = element_blank())

