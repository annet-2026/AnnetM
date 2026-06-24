###################
# Title: DataPreprocessing_NZ
# Date created: 15 June 2023
# Author: Nick Smith, Mahya Tavan
# Description: script to merge together food composition, environmental,
# consumption, price, etc. data into a single file for iOTA to draw on
###################

# load standard libraries
{
  library(tidyverse)
  library(data.table)     
  library(gtable)
  library(grid)
}

# read in data files
{
  Items2Compositions <- read_csv('NZ_data/Items2Compositions_NZ.csv')
  Compositions <- read_csv('NZ_data/Compositions_NZ.csv')
  GHG <- read_csv('NZ_data/GHG_NZ.csv')
  Price <- read_csv('NZ_data/Price_NZ.csv')
  SearchTerm2NZANS <- read_csv('NZ_data/SearchTerm2NZANS.csv')
  ServeSize <- read_csv('NZ_data/MinServingSize_NZ.csv')
  CurrentDiet <- read_csv('NZ_data/CurrentDiet_NZ.csv')
  NZANS2USDA <- read_csv('NZ_data/NZANS2USDA.csv')
  Items2NZTDS <- read_csv('NZ_data/Items2NZTDS.csv')
  USDA <- read_csv('Generic_data/USDA.csv')
  Items2FBS <- read_csv("NZ_data/Items2FBS_NZ.csv")
  Bioav <- read_csv("Generic_data/FoodItemBioavailability.csv")
  BigGroups <- read_csv('NZ_data/SummarizedFoodGroups_NZ.csv')
}

# add NZ compositions and keep only nutrients of interest
{
  data <- Items2Compositions %>% 
    merge(Compositions, by.x = 'FoodFilesID', by.y = 'FoodFilesID', all.x = TRUE) #merge on ID column; only need to keep the compositions we are matching
  
  # get rid of any rows (foods) that do not have a match to compositions, e.g. infant formula, dietary supplements
  # good to check here whether there are any items that should have matches that don't
  data <- filter(data, !is.na(`Food Name`))  
  
  # decide what nutrients we actually want to keep
  nutrients <- c("Alcohol","Biotin","Calcium","Carbohydrate by difference, FSANZ",
                 "Cholesterol","Copper", 
                 "Energy, total metabolisable (kJ)",
                 "Energy, total metabolisable (kJ, including dietary fibre)", 
                 "Fat, total","Fibre, total dietary", 
                 "Folate, total", "Iron", "Magnesium","Manganese","Molybdenum",
                 "Niacin equivalents, total","Nickel","Pantothenic acid", 
                 "Phosphorus","Potassium",
                 "Protein, total; calculated from total nitrogen", 
                 "Riboflavin","Selenium","Sodium","Sugars, total","Thiamin", 
                 "Total carbohydrate by difference", 
                 "Total carbohydrates by summation","Vitamin A, retinol activity equivalents", 
                 "Vitamin A, retinol equivalents", "Vitamin B12", "Vitamin B6", 
                 "Vitamin C", "Vitamin D; calculated by summation", "Vitamin E, alpha-tocopherol equivalents", 
                 "Vitamin K","Zinc", "Iodine", "Fat, total", "Fatty acid 18:3 omega-3", "Fatty acid cis,cis 18:2 omega-6",
                 "Fatty acids, total long chain polyunsaturated omega-3","Fatty acids, total polyunsaturated", 
                 "Fatty acids, total saturated", "Total carbohydrates by summation")
  
  # keep only naming columns and nutrients of interest
  data <- data %>% 
    select(NZANS_food_groups, NZANS_food_categories, FoodFilesID, all_of(nutrients))
  
  # rename some nutrients so they match with requirement data
  data <- data %>%
    rename(Energy = `Energy, total metabolisable (kJ)`) %>% 
    rename(Protein = `Protein, total; calculated from total nitrogen`) %>% 
    rename(Fibre = `Fibre, total dietary`) %>% 
    rename(Niacin = `Niacin equivalents, total`) %>% 
    rename(Folate = `Folate, total`) %>% 
    rename(`Vitamin A` = `Vitamin A, retinol equivalents`) %>% 
    rename(`Vitamin D` = `Vitamin D; calculated by summation`) %>% 
    rename(`Vitamin E` = `Vitamin E, alpha-tocopherol equivalents`) %>% 
    rename(`Total fats` = `Fat, total`) %>% 
    rename(ALA = `Fatty acid 18:3 omega-3`) %>% #alpha linoleic acid 
    rename(`Linoleic acid` = `Fatty acid cis,cis 18:2 omega-6`) %>% 
    rename(`LC n3` = `Fatty acids, total long chain polyunsaturated omega-3`) %>%  #EPA+DPA+DHA
    rename(PUFA = `Fatty acids, total polyunsaturated`) %>% #sum of undifferentiated individual polyunsaturated fatty acids
    rename(SFA = `Fatty acids, total saturated`) %>% #sum of all the individual saturated fatty acids. Does not include trans fatty acids.
    rename(`Total carbohydrates` = `Total carbohydrates by summation`) #sum of analytical values of sugar, starch, oligosaccharides and total dietary fibre.
  
  # rescale some nutrients to match NRV data
  data <- data %>% 
    mutate(Manganese = Manganese / 1000)
}

# add USDA amino acid compositions
{
  NZANS2USDA <- NZANS2USDA %>% 
    drop_na() %>% #note several NAs or unmatched items, meaning missing AA data
    merge(USDA, by.x = 'USDA code', by.y = 'Code', all.x = TRUE) %>% 
    select(`USDA code`:`FoodFiles item`, USDAProt = Protein, Tryptophan:Histidine)
  
  NZANS2USDA[is.na(NZANS2USDA)] <- 0 #as there are some NAs in the above
  
  data <- data %>% 
    merge(select(NZANS2USDA, -`FoodFiles item`, -`USDA code`), by.x = 'FoodFilesID', by.y = 'FoodFiles ID', all.x = TRUE)
  
  # normalise AA to total protein content
  data <- data %>% 
    mutate(ProteinAdj = Protein / USDAProt)
  
  data[data == Inf] <- 0  #as the above includes some division by 0
  
  data <- data %>% 
    mutate(across(Tryptophan:Histidine, ~ .* ProteinAdj)) %>% 
    select(-USDAProt, -ProteinAdj)
}

# merge on the serving size data
{
  # selecting the serving size columns to keep 

  ServeSize <- ServeSize %>% 
    select(NZANS_food_groups, NZANS_food_categories, ServingSize, Prep_factor)
  
  # merge
  data <- data %>% 
    merge(ServeSize, by = c("NZANS_food_groups", "NZANS_food_categories"), all = TRUE) 
  
}

# create a single average composition and serving size for each food_group
{
  data <- data %>%
    group_by(NZANS_food_groups, NZANS_food_categories) %>%
    summarise(across(everything(), ~mean(.x, na.rm = TRUE))) %>% 
    as.data.frame() %>%  #annoyingly, the above summarise produces a tibble rather than a dataframe, so correcting this
    ungroup()
  
  # assume all missing nutrient values from here are 0 and correct as such
  data[is.na(data)] <- 0
}

# adjust nutrient compositions to be per serving rather than per 100g
{
  data <- data %>% 
    mutate(across(Alcohol:Histidine, ~ .x * ServingSize / 100))
}

# include bioavailable nutrient columns for those that we can do
{
  # get the bioav coefficients matched to NZANS food items via merging and dcasting
  Items2FBS <- Items2FBS %>% 
    merge(Bioav, by.x = 'FBS item', by.y = 'Item', all.x = TRUE) %>% 
    select(-`FBS code`, -FBS, -`FBS item`) %>% 
    filter(`Full Name` != 'Calcium, Ca') %>%    #don't have enough data yet
    as.data.table() %>% 
    dcast(Item + Group ~ `Full Name`, value.var = 'Bioavailability')
  
  # rename columns so we know where the bioav data is
  names <- colnames(Items2FBS[,3:ncol(Items2FBS)])
  names <- paste(names, '_bioav', sep = "")
  names <- append(colnames(Items2FBS[,1:2]), names)
  colnames(Items2FBS) <- names
  
  # prep for merging with main dataset
  Items2FBS <- Items2FBS %>% 
    rename(NZANS_food_groups = Item, NZANS_food_categories = Group) %>% 
    group_by(NZANS_food_groups, NZANS_food_categories)
  
  # merge and calculate bioav compositions
  data <- data %>% 
    group_by(NZANS_food_groups, NZANS_food_categories) %>% 
    merge(Items2FBS, all.x = TRUE) %>% 
    mutate(Cystine_bioav = Cystine * Cystine_bioav,
           Histidine_bioav = Histidine * Histidine_bioav,
           Leucine_bioav = Leucine * Leucine_bioav,
           Lysine_bioav = Lysine * Lysine_bioav,
           Methionine_bioav = Methionine * Methionine_bioav,
           Protein_bioav = Protein * Protein_bioav,
           Threonine_bioav = Threonine * Threonine_bioav,
           Tryptophan_bioav = Tryptophan * Tryptophan_bioav) %>% 
    ungroup()
}

# aggregate SAA and AAA
{
  data <- data %>% 
    mutate(SAA = Cystine + Methionine,
           AAA = Phenylalanine + Tyrosine,
           SAA_bioav = Cystine_bioav + Methionine_bioav) %>% 
    select(-Cystine, -Methionine, -Phenylalanine, -Tyrosine,
           -Cystine_bioav, -Methionine_bioav)
}

# merge on the emissions data
{
  # current GHG data has sources on it. remove these columns and prep for merge
  GHG <- GHG %>% 
    select(NZANS_food_groups, NZANS_food_categories, `Total lifecycle emissions (100-year GWP: kgCO2e/kg)`) %>% #for now, can come back for other columns if needed in the future
    group_by(NZANS_food_groups, NZANS_food_categories)
  
  # merge
  data <- data %>% 
    group_by(NZANS_food_groups, NZANS_food_categories) %>% 
    merge(GHG, all.x = TRUE) %>% 
    ungroup() %>% 
    mutate(`Total lifecycle emissions (100-year GWP: kgCO2e/serve)` = `Total lifecycle emissions (100-year GWP: kgCO2e/kg)` * ServingSize / 1000) %>% 
    select(-`Total lifecycle emissions (100-year GWP: kgCO2e/kg)`)
  # good to check for NAs here
  
  # assume any NAs here have 0 value (currently only one for bottled water emissions)
  data[is.na(data)] <- 0
}

# merge on the price data
{
  #calculating an average price/100g for each search term. (Can decide later if choosing minimum price is more appropriate than averaging)


  # calculate average price for each search term 
  SearchTerm_Price <- Price %>% 
    group_by(search_term) %>% 
    summarise(avg_price = mean(avg_price100, na.rm = TRUE)) %>% 
    select(search_term, avg_price)
  
  # merge with NZANS  
  NZANS_Price <- SearchTerm_Price %>% 
    merge(SearchTerm2NZANS, by = "search_term", all.x = TRUE) 
 
  #calculate average price for each NZANS item
  NZANS_Price <- NZANS_Price %>% 
    group_by(NZANS_food_groups, NZANS_food_categories) %>%
    summarise(Price = mean(avg_price, na.rm = TRUE)) %>%
    as.data.frame()   # Convert to data.frame for merge

 # Merge with data using merge function
 data <- data %>% 
   merge(NZANS_Price, all.x = TRUE) %>% 
   mutate(Price = Prep_factor * ServingSize * Price / 100) #adjust to get price per serve. Prep factor equals 1 except for tea, coffee and similar items. 
 
 data$Price[is.na(data$Price)] <- 100 #to be removed once we have price data for everything, and comment left here to check for NAs
}

# bring current diet data to correct format and merge on
{
  CurrentDiet <- CurrentDiet %>% 
    merge(Items2NZTDS, by.x = 'NZTDS_item', by.y = 'NZTDS_item', all = TRUE) %>% 
    select(NZANS_food_groups, CurrentConsumptionMale = `Adult males`, CurrentConsumptionFemale = `Adult females`) %>% 
    group_by(NZANS_food_groups) %>% 
    summarise(CurrentConsumptionMale = sum(CurrentConsumptionMale), CurrentConsumptionFemale = sum(CurrentConsumptionFemale)) %>% 
    ungroup() %>% 
    drop_na()
  
  # merge with other data
  data <- data %>% 
    merge(CurrentDiet, by.x = 'NZANS_food_groups', by.y = 'NZANS_food_groups', all = TRUE) %>% 
    drop_na(NZANS_food_categories) %>%  #remove rows where the current diet data did not match our food item names
    mutate_at('CurrentConsumptionMale', ~replace_na(.,0)) %>% #replace missing consumption data with 0
    mutate_at('CurrentConsumptionFemale', ~replace_na(.,0)) %>% #replace missing consumption data with 0
    mutate(CurrentConsumptionMale = CurrentConsumptionMale / ServingSize, CurrentConsumptionFemale = CurrentConsumptionFemale / ServingSize) #scale to current consumption in servings, rather than grams, to match rest of data
}

# standardise naming so that all country datasets are the same
{
  data <- data %>% 
    rename(Item = NZANS_food_groups,
           Group = NZANS_food_categories,
           Emissions = `Total lifecycle emissions (100-year GWP: kgCO2e/serve)`)
  #also ServingSize, but this was set earlier on
}

# add on larger grouping names
{
  BigGroups <- group_by(BigGroups, Item, Group)
  
  data <- data %>% 
    group_by(Item, Group) %>% 
    merge(BigGroups, all.x = TRUE) %>% 
    ungroup() %>% 
    relocate(Group2, Group3, Group4, .after = Group)
  
  # current decision is to use Item, Group3, Group4. Removing others here
  data <- data %>% 
    select(-Group, -Group2)
}

# rename some items that have weird names
{
  data[data == "White rice(includes parboiled & basmati)"] <- "White rice"
  data[data == "Regular soft drinks,"] <- "Regular soft drinks"
  data[data == "Plain"] <- "Plain biscuits"
  data[data == "Chocolate coated or chocolate chip"] <- "Chocolate coated or chocolate chip biscuits"
  data[data == "Fruit filled"] <- "Fruit filled biscuits"
  data[data == "Cream filled or with icing/dipping sauce"] <- "Cream filled or with icing/dipping sauce biscuits"
  data[data == "single or multi grain base - low fat (<=5% fat)"] <- "Biscuits with single or multi grain base - low fat (<=5% fat)"
  data[data == "single or multi grain base - medium and high fat (>5% fat)"] <- "Biscuits with single or multi grain base - medium and high fat (>5% fat)"
  data[data == "Oysters,"] <- "Oysters"
  data[data == "Noodles (includes Asian style noodles, 2"] <- "Noodles"
  data[data == "White"] <- "White bread"
  data[data == "Wholemeal"] <- "Wholemeal bread"
  data[data == "Wheatmeal"] <- "Wheatmeal bread"
  data[data == "Plain includes fruit (includes fruit cakes and sultana cakes) &plain cakes (e"] <- "Plain cakes and muffins"
  data[data == "Pastry includes croissant, danish and other sweet pastries, plain pastries (e"] <- "Pastry includes croissants, danish and other sweet pastries, plain pastries"
  data[data == "Whole fluid"] <- "Whole fluid milk"
  data[data == "Medium fat cheese (20-30g fat/100g) edam, processed cheese, cheese spread, ca"] <- "Medium fat cheese (20-30g fat/100g)"
  data[data == "Canned tuna,"] <- "Canned tuna"
  data[data == "Canned other"] <- "Other canned seafood"
  data[data == "Mussels,"] <- "Mussels"
  data[data == "Other including mixes"] <- "Other snacks"
  data[data == "other eg jelly"] <- "Other sweets"
  data[data == "Berry Fruit"] <- "Berries"
  data[data == "Calcium enriched fluid"] <- "Calcium enriched milk"
  data[data == "Egg Noodles"] <- "Egg noodles"
  data[data == "Fibre white"] <- "Fibre white bread"
  data[data == "Filled pasta (eg ravioli)"] <- "Filled pasta (e.g. ravioli)"
  data[data == "Fin fish includes smoked , frozen and fresh"] <- "Fin fish includes smoked, frozen and fresh"
  data[data == "Goats milks"] <- "Goat milk"
  data[data == "High fat cheese (>30g fat/100g) blue cheeses, cheddar, cream cheese, colby, g"] <- "High fat cheese (>30g fat/100g) blue cheeses, cheddar, cream cheese, colby"
  data[data == "Homogenised fluid (blue)"] <- "Homogenised milk (blue cap)"
  data[data == "Hot drinks includes Milo, hot chocolate, cocoa and cereal beverages etc"] <- "Hot drinks includes cocoa and cereal beverages"
  data[data == "Mixed grain"] <- "Mixed grain bread"
  data[data == "Muscle meat includes steak, roast, schnitzel, corned beef, mince & other musc"] <- "Muscle meat includes steak, roast, schnitzel, corned beef, mince, etc"
  data[data == "Oil blends and other oils (includes salad/cooking oil, frying oil and vegetab"] <- "Oil blends and other oils (includes salad/cooking oil, frying oil and vegetable oil)"
  data[data == "Other additional sauces includes steak sauce, fruit sauces (eg plum/apricot/a"] <- "Other additional sauces includes steak sauce, fruit sauces"
  data[data == "Semi trim (light blue)"] <- "Semi trim milk (light blue cap)"
  data[data == "Sheep Heart"] <- "Sheep heart"
  data[data == "Trim (green)"] <- "Trim milk (green cap)"
  data[data == "sweetened water"] <- "Sweetened water"
  
  data[data == "Water, soft drinks and juices"] <- "Soft drinks and juices"
  data[data == "Discretionary Items"] <- "Discretionary items"

  data[data$Item == "Other" & data$Group3 == "Bread and bread products", "Item"] <- "Other breads"
  data[data$Item == "Other" & data$Group3 == "Dairy products", "Item"] <- "Other cheeses"
  
  names(data)[names(data) == "Carbohydrate by difference, FSANZ"] <- "Carbohydrates"
}

# write to file for iOTA to draw on
write_csv(data, 'FoodData_NZ.csv')