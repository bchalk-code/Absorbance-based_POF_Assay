#import data from plate reader
#install and load required packages
require(gcplyr)
require(tidyverse)

#import data from csv file
# imported_blockdata <- import_blockmeasures("C:/Users/Bryan/OneDrive - University of Guelph/GvdM Summer work/FDC1 and PAD1/20250922 W_I_BAT1_1848.csv", 
#                                           startrow = 26, 
#                                           startcol = "B")
#import data from csv file by navigating to file
imported_blockdata <- import_blockmeasures(choose.files(), 
                                           startrow = 26, 
                                           startcol = "B")


#View(imported_blockdata)
head(imported_blockdata)

#
imported_blocks_now_tidy <- trans_wide_to_tidy(
  wides = imported_blockdata,
  id_cols = c("block_name"))
head(imported_blocks_now_tidy)

#import strain and concentration well locations
my_design <-
  import_blockdesigns(files = c("mydesign_sep.csv"),
                      block_names = c("Strain", "Rep"),
                      startrow = c(1, 11), endrow = c(9, 19))
labelled_df <- merge_dfs(imported_blocks_now_tidy, my_design)
labelled_df$Drug_concentration <- labelled_df$Drug_concentration
labelled_df <- labelled_df |> 
  mutate(Type = case_when(Strain == "Sterling" ~ "POF- control",
                          Strain == "blank" ~ "blank",
                          Strain == "French Saison" ~ "POF+ control",
                          Strain == "WT" ~ "POF+ control",
                            TRUE ~ "Sample"))
head(labelled_df)

clean_df <- labelled_df |> 
  drop_na()
#View(clean_df)
