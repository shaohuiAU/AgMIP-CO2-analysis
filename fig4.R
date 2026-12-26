# Updated plotting version; original biological calculations retained.
workspace_dir <- "C:/Users/au702133/OneDrive - Aarhus universitet/Documents/ChatGPT/Code postdoc"
.libPaths(c(file.path(workspace_dir, "R_libs"), .libPaths()))
suppressPackageStartupMessages({library(ggplot2); library(dplyr); library(lubridate); library(readxl); library(cowplot)})
agmip_dir <- "C:/Users/au702133/OneDrive - Aarhus universitet/Desktop/AgMIP"
out_dir <- file.path(workspace_dir, "outputs/daily_co2_figures")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
source(file.path(out_dir, "figure_style.R"))
cache <- file.path(out_dir,"combined_dailyca_selected.rds")
input <- file.path(agmip_dir, "Data.results/AgMIP.Dailyca.xlsx")
# if (!exists("combined_dailyca")) {
#   if (file.exists(cache) && file.mtime(cache) >= file.mtime(input)) {
#     combined_dailyca <- readRDS(cache)
#   } else {
#     combined_dailyca <- bind_rows(lapply(excel_sheets(input), function(sheet) {
#       message("Reading daily model sheet: ",sheet)
#       read_excel(input, sheet = sheet) |> 
#         filter(Nitrogen == "N1", Temp == "T0", Carbon %in% c("C1","C4","C8")) |>
#         select(Model, Year, Date, Yield, Biom, Location, Temp, Carbon, Nitrogen) |>
#         mutate(across(c(Model,Year,Location,Temp,Carbon,Nitrogen),as.character),
#                Date = as.Date(Date), Yield = as.numeric(Yield), Biom = as.numeric(Biom))
#     }))
#     saveRDS(combined_dailyca,cache)
#   }
# }
####Argentina
source("C:/Users/au702133/OneDrive - Aarhus universitet/Documents/ChatGPT/Code postdoc/outputs/daily_co2_figures/IN_yield_audit/apply_interpolated_yields.R")

combined_dailyca <- apply_IN_yield_interpolation(combined_dailyca)
df1<-combined_dailyca

df1<-subset(df1,df1$Nitrogen == "N1"&df1$Temp == "T0"&df1$Location == "AR")
df1<-subset(df1,df1$Carbon == "C1"|df1$Carbon == "C4"|df1$Carbon == "C8")
#df1$Location<-factor(df1$Location,levels=c("AR",'IN','NL','AU'))
df1$Carbon<-factor(df1$Carbon,levels=c("C1","C4","C8"))
#df1$Temp<-factor(df1$Temp,levels=c("T0",'T1','T2'))
df1$Date <- as.Date(df1$Date, format = "%Y-%m-%d")
df1$Biom <- as.numeric(df1$Biom)

#8-10
Biomass_DAS <- function(data) {
  mean_yield_results <- data.frame()
  # Loop over each year in the dataset
  models <- unique(data$Model)
  years<-unique(year(data$Date))
  for (x in models) {
    for (y in years){
      # Define filter for the range from July 1 of year y to March 31 of year y + 1
      filtered_data <- data %>%
        filter(Date >= as.Date(paste0(y, "-08-10")) & Date <= as.Date(paste0(y, "-12-28")))
      
      # Calculate days after sowing
      filtered_data <- filtered_data %>%
        mutate(DaysAfterSowing = as.numeric(Date - as.Date(paste0(y, "-08-10"))),Year1=(y+y+1)/2)
      # Extract the day of the year and calculate mean yield
      daily_mean <- filtered_data %>%
        group_by(DaysAfterSowing,Carbon,Model,Year1) %>%
        summarise(MeanYield = mean(Biom, na.rm = TRUE))
      mean_yield_results <- rbind(mean_yield_results, daily_mean)
    }
    
    # Combine results
    #mean_yield_results <- rbind(mean_yield_results, daily_mean)
  }
  
  return(mean_yield_results)
}
# Run the calculation
mean_yield_results <- Biomass_DAS(df1)
df2 <- mean_yield_results %>%         # Extract day of the year
  group_by(DaysAfterSowing,Carbon,Model,Year1) %>%                     # Group by day of the year
  summarise(MeanYield2 = mean(MeanYield, na.rm = TRUE),
            sd = sd(MeanYield))
df2 <- df2[df2$MeanYield2!= 0, ]
# df2 <- df2[df2$Model!= 'SP', ]
df2 <-na.omit(df2)
df2$Year1<-as.numeric(df2$Year1)


# df2_AR <- df2_AR %>%
#   filter(Model != "ST")
df<- df2
df <- df[df$DaysAfterSowing <= 140, ]
df_filled <- df %>%
  group_by(Model, Carbon, Year1) %>%
  mutate(MeanYield = ifelse(is.na(MeanYield2), lag(MeanYield2, order_by = DaysAfterSowing), MeanYield2))  # Fill NA with the last known value

# Initialize an empty list to hold modified data for each model, carbon, and year
updated_models <- list()

# Loop through each unique combination of Year, Carbon, and Model
for (model in unique(df_filled$Model)) {
  for (carbon in unique(df_filled$Carbon)) {
    for (year in unique(df_filled$Year1)) {
      model_data <- df_filled %>%
        filter(Model == model, Carbon == carbon, Year1 == year)
      
      # Ensure there are rows to process
      if (nrow(model_data) > 0) {
        # Determine the maximum DAS for the current model
        max_das <- max(model_data$DaysAfterSowing, na.rm = TRUE)
        
        # If max_das is less than 150, fill in remaining days
        if (max_das < 140) {
          last_value <- model_data$MeanYield2[model_data$DaysAfterSowing == max_das]
          
          # Ensure last_value is not NA and has a length greater than 0
          if (length(last_value) > 0 && !is.na(last_value)) {
            # Create additional rows for DAS from (max_das + 1) to 150
            additional_rows <- data.frame(
              DaysAfterSowing = (max_das + 1):140,
              MeanYield2 = rep(last_value, 140 - max_das),  # Use the last known yield value
              Model = model,
              Carbon = carbon,
              Year1 = year
            )
            
            # Append the original model data with the additional rows
            updated_models[[length(updated_models) + 1]] <- rbind(model_data, additional_rows)
          }
        } else {
          updated_models[[length(updated_models) + 1]] <- model_data  # No modification needed
        }
      } else {
        # Optionally, you could log or handle the case when no data is available
        message(paste("No data available for Model:", model, "Carbon:", carbon, "Year:", year))
      }
    }
  }
}

# Combine all updated models back to a single data frame
df2_AR <- bind_rows(updated_models)



df2_AR <- df2_AR %>% 
  mutate(Group = ifelse(Model %in% c("LD", "MC","AR", "WG","MM"), "Assimilation", "RUE"))

# Define a custom color palette for the two groups
group_colors <- c("Assimilation" = "blue", "RUE" = "red")
summary_df_AR <- df2_AR %>%
  group_by(DaysAfterSowing, Group,Carbon,Year1) %>%
  summarise(
    Mean = mean(MeanYield, na.rm = TRUE),
    SD = sd(MeanYield, na.rm = TRUE)) 
summary_df_AR<-summary_df_AR %>%
  mutate(Location = 'AR')  # Fill NA with the last known value




######Austrialia
df1<-combined_dailyca

df1<-subset(df1,df1$Nitrogen == "N1"&df1$Temp == "T0"&df1$Location == "AU")
df1<-subset(df1,df1$Carbon == "C1"|df1$Carbon == "C4"|df1$Carbon == "C8")
#df1$Location<-factor(df1$Location,levels=c("AR",'IN','NL','AU'))
df1$Carbon<-factor(df1$Carbon,levels=c("C1","C4","C8"))
#df1$Temp<-factor(df1$Temp,levels=c("T0",'T1','T2'))
#df1$Date <- as.Date(df1$Date, format = "%Y-%m-%d")
df1$Biom <- as.numeric(df1$Biom)


#8-10
Biomass_DAS <- function(data) {
  mean_yield_results <- data.frame()
  # Loop over each year in the dataset
  models <- unique(data$Model)
  years<-unique(year(data$Date))
  for (x in models) {
    for (y in years){
      # Define filter for the range from July 1 of year y to March 31 of year y + 1
      filtered_data <- data %>%
        filter(Date >= as.Date(paste0(y, "-06-12")) & Date <= as.Date(paste0(y+1, "-04-28")))
      
      # Calculate days after sowing
      filtered_data <- filtered_data %>%
        mutate(DaysAfterSowing = as.numeric(Date - as.Date(paste0(y, "-06-12"))),Year1=(y+y+1)/2)
      # Extract the day of the year and calculate mean yield
      daily_mean <- filtered_data %>%
        group_by(DaysAfterSowing,Carbon,Model,Year1) %>%
        summarise(MeanYield = mean(Biom, na.rm = TRUE))
      mean_yield_results <- rbind(mean_yield_results, daily_mean)
    }
    
    # Combine results
    #mean_yield_results <- rbind(mean_yield_results, daily_mean)
  }
  
  return(mean_yield_results)
}
# Run the calculation
mean_yield_results <- Biomass_DAS(df1)
df2 <- mean_yield_results %>%         # Extract day of the year
  group_by(DaysAfterSowing,Carbon,Model,Year1) %>%                     # Group by day of the year
  summarise(MeanYield2 = mean(MeanYield, na.rm = TRUE))
df2 <- df2[df2$MeanYield2!= 0, ]
df2 <- df2[df2$Model!= 'SP', ]
df2 <- df2[df2$Model!= 'AW', ]
df2 <-na.omit(df2)
df2$Year1<-as.numeric(df2$Year1)

df<-df2
df <- df[df$DaysAfterSowing <= 157, ]
df_filled <- df %>%
  group_by(Model, Carbon, Year1) %>%
  mutate(MeanYield = ifelse(is.na(MeanYield2), lag(MeanYield2, order_by = DaysAfterSowing), MeanYield2))  # Fill NA with the last known value
updated_models <- list()
# Ensure logical flow fills NA values correctly from the last valid Yield
for (model in unique(df_filled$Model)) {
  for (carbon in unique(df_filled$Carbon)) {
    for (year in unique(df_filled$Year1)) {
      model_data <- df_filled %>%
        filter(Model == model, Carbon == carbon, Year1 == year)
      
      # Ensure there are rows to process
      if (nrow(model_data) > 0) {
        # Determine the maximum DAS for the current model
        max_das <- max(model_data$DaysAfterSowing, na.rm = TRUE)
        
        # If max_das is less than 150, fill in remaining days
        if (max_das < 157) {
          last_value <- model_data$MeanYield2[model_data$DaysAfterSowing == max_das]
          
          # Ensure last_value is not NA and has a length greater than 0
          if (length(last_value) > 0 && !is.na(last_value)) {
            # Create additional rows for DAS from (max_das + 1) to 150
            additional_rows <- data.frame(
              DaysAfterSowing = (max_das + 1):157,
              MeanYield2 = rep(last_value, 157 - max_das),  # Use the last known yield value
              Model = model,
              Carbon = carbon,
              Year1 = year
            )
            
            # Append the original model data with the additional rows
            updated_models[[length(updated_models) + 1]] <- rbind(model_data, additional_rows)
          }
        } else {
          updated_models[[length(updated_models) + 1]] <- model_data  # No modification needed
        }
      } else {
        # Optionally, you could log or handle the case when no data is available
        message(paste("No data available for Model:", model, "Carbon:", carbon, "Year:", year))
      }
    }
  }
}
#df2_AU <-df_filled
df2_AU <- bind_rows(updated_models)
# Combine all updated models back to a single data frame
df2_AU <- df2_AU %>%
  mutate(MeanYield3 = case_when(
    !is.na(MeanYield2) & !is.na(MeanYield) ~ (MeanYield2 + MeanYield) / 2,  # Calculate mean if both are not NA
    !is.na(MeanYield2) ~ MeanYield2,  # Use Column1 if Column2 is NA
    !is.na(MeanYield) ~ MeanYield,  # Use Column2 if Column1 is NA
    TRUE ~ NA_real_  # Default case for rows where both are NA
  ))

# df2_AR <- df2_AR %>%
#   filter(Model != "ST")
df2_AU <- df2_AU %>% 
  mutate(Group = ifelse(Model %in% c("LD", "MC","AR", "WG","MM"), "Assimilation", "RUE"))

# Define a custom color palette for the two groups
group_colors <- c("Assimilation" = "blue", "RUE" = "red")
summary_df <- df2_AU %>%
  group_by(DaysAfterSowing, Group,Carbon,Year1) %>%
  summarise(
    Mean = mean(MeanYield, na.rm = TRUE),
    SD = sd(MeanYield, na.rm = TRUE)) 
summary_df_AU<-summary_df%>%
  mutate(Location = 'AU')



#####india
df1<-combined_dailyca

df1<-subset(df1,df1$Nitrogen == "N1"&df1$Temp == "T0"&df1$Location == "IN")
df1<-subset(df1,df1$Carbon == "C1"|df1$Carbon == "C4"|df1$Carbon == "C8")
#df1$Location<-factor(df1$Location,levels=c("AR",'IN','NL','AU'))
df1$Carbon<-factor(df1$Carbon,levels=c("C1","C4","C8"))
#df1$Temp<-factor(df1$Temp,levels=c("T0",'T1','T2'))
#df1$Date <- as.Date(df1$Date, format = "%Y-%m-%d")
df1$Biom <- as.numeric(df1$Biom)


#8-10
Biomass_DAS <- function(data) {
  mean_yield_results <- data.frame()
  # Loop over each year in the dataset
  models <- unique(data$Model)
  years<-unique(data$Year)
  for (x in models) {
    for (y in years){
      # Define filter for the range from July 1 of year y to March 31 of year y + 1
      filtered_data <- data %>%
        filter(Date >= as.Date(paste0(as.numeric(y), "-11-24")) & Date <= as.Date(paste0(as.numeric(y)+1, "-09-20")))
      
      # Calculate days after sowing
      filtered_data <- filtered_data %>%
        mutate(DaysAfterSowing = as.numeric(Date - as.Date(paste0(y, "-11-24"))),Year1=(as.numeric(y)+as.numeric(y)+1)/2)
      # Extract the day of the year and calculate mean yield
      daily_mean <- filtered_data %>%
        group_by(DaysAfterSowing,Carbon,Model,Year1) %>%
        summarise(MeanYield = mean(Biom, na.rm = TRUE))
      mean_yield_results <- rbind(mean_yield_results, daily_mean)
    }
    
    # Combine results
    #mean_yield_results <- rbind(mean_yield_results, daily_mean)
  }
  
  return(mean_yield_results)
}
# Run the calculation

mean_yield_results <- Biomass_DAS(df1)
df2 <- mean_yield_results %>%         # Extract day of the year
  group_by(DaysAfterSowing,Carbon,Model,Year1) %>%                     # Group by day of the year
  summarise(MeanYield2 = mean(MeanYield, na.rm = TRUE),
            sd = sd(MeanYield))
df2 <- df2[df2$MeanYield2!= 0, ]
df2 <- df2[df2$Model!= 'SP', ]
df2 <-na.omit(df2)
df2$Year1<-as.numeric(df2$Year1)

df2_IN <- df2 %>%
  filter(!Year1 %in% '1985.5')

df<-df2_IN
df <- df[df$DaysAfterSowing <= 130, ]
df_filled <- df %>%
  group_by(Model, Carbon, Year1) %>%
  mutate(MeanYield = ifelse(is.na(MeanYield2), lag(MeanYield2, order_by = DaysAfterSowing), MeanYield2))  # Fill NA with the last known value

updated_models <- list()
# Ensure logical flow fills NA values correctly from the last valid Yield
for (model in unique(df_filled$Model)) {
  for (carbon in unique(df_filled$Carbon)) {
    for (year in unique(df_filled$Year1)) {
      model_data <- df_filled %>%
        filter(Model == model, Carbon == carbon, Year1 == year)
      
      # Ensure there are rows to process
      if (nrow(model_data) > 0) {
        # Determine the maximum DAS for the current model
        max_das <- max(model_data$DaysAfterSowing, na.rm = TRUE)
        
        # If max_das is less than 150, fill in remaining days
        if (max_das < 130) {
          last_value <- model_data$MeanYield2[model_data$DaysAfterSowing == max_das]
          
          # Ensure last_value is not NA and has a length greater than 0
          if (length(last_value) > 0 && !is.na(last_value)) {
            # Create additional rows for DAS from (max_das + 1) to 150
            additional_rows <- data.frame(
              DaysAfterSowing = (max_das + 1):130,
              MeanYield2 = rep(last_value, 130 - max_das),  # Use the last known yield value
              Model = model,
              Carbon = carbon,
              Year1 = year
            )
            
            # Append the original model data with the additional rows
            updated_models[[length(updated_models) + 1]] <- rbind(model_data, additional_rows)
          }
        } else {
          updated_models[[length(updated_models) + 1]] <- model_data  # No modification needed
        }
      } else {
        # Optionally, you could log or handle the case when no data is available
        message(paste("No data available for Model:", model, "Carbon:", carbon, "Year:", year))
      }
    }
  }
}
#df2_AU <-df_filled
df2_IN <- bind_rows(updated_models)
df2_IN <- df2_IN %>%
  mutate(MeanYield3 = case_when(
    !is.na(MeanYield2) & !is.na(MeanYield) ~ (MeanYield2 + MeanYield) / 2,  # Calculate mean if both are not NA
    !is.na(MeanYield2) ~ MeanYield2,  # Use Column1 if Column2 is NA
    !is.na(MeanYield) ~ MeanYield,  # Use Column2 if Column1 is NA
    TRUE ~ NA_real_  # Default case for rows where both are NA
  ))
# df2_AR <- df2_AR %>%
#   filter(Model != "ST")
df2_IN <- df2_IN %>% 
  mutate(Group = ifelse(Model %in% c("LD", "MC","AR", "WG","MM"), "Assimilation", "RUE"))

# Define a custom color palette for the two groups
group_colors <- c("Assimilation" = "blue", "RUE" = "red")
summary_df <- df2_IN %>%
  group_by(DaysAfterSowing, Group,Carbon,Year1) %>%
  summarise(
    Mean = mean(MeanYield3, na.rm = TRUE),
    SD = sd(MeanYield3, na.rm = TRUE)) 
summary_df_IN<-summary_df%>%
  mutate(Location = 'IN')


####Netherlands
df1<-combined_dailyca

df1<-subset(df1,df1$Nitrogen == "N1"&df1$Temp == "T0"&df1$Location == "NL")
df1<-subset(df1,df1$Carbon == "C1"|df1$Carbon == "C4"|df1$Carbon == "C8")
#df1$Location<-factor(df1$Location,levels=c("AR",'IN','NL','AU'))
df1$Carbon<-factor(df1$Carbon,levels=c("C1","C4","C8"))
#df1$Temp<-factor(df1$Temp,levels=c("T0",'T1','T2'))
#df1$Date <- as.Date(df1$Date, format = "%Y-%m-%d")
df1$Biom <- as.numeric(df1$Biom)


#8-10
Biomass_DAS <- function(data) {
  mean_yield_results <- data.frame()
  # Loop over each year in the dataset
  models <- unique(data$Model)
  years<-unique(data$Year)
  for (x in models) {
    for (y in years){
      # Define filter for the range from July 1 of year y to March 31 of year y + 1
      filtered_data <- data %>%
        filter(Date >= as.Date(paste0(as.numeric(y), "-10-21")) & Date <= as.Date(paste0(as.numeric(y)+1, "-09-30")))
      
      # Calculate days after sowing
      filtered_data <- filtered_data %>%
        mutate(DaysAfterSowing = as.numeric(Date - as.Date(paste0(y, "-10-21"))),Year1=(as.numeric(y)+as.numeric(y)+1)/2)
      # Extract the day of the year and calculate mean yield
      daily_mean <- filtered_data %>%
        group_by(DaysAfterSowing,Carbon,Model,Year1) %>%
        summarise(MeanYield = mean(Biom, na.rm = TRUE))
      mean_yield_results <- rbind(mean_yield_results, daily_mean)
    }
    
    # Combine results
    #mean_yield_results <- rbind(mean_yield_results, daily_mean)
  }
  
  return(mean_yield_results)
}
# Run the calculation

mean_yield_results <- Biomass_DAS(df1)
df2 <- mean_yield_results %>%         # Extract day of the year
  group_by(DaysAfterSowing,Carbon,Model,Year1) %>%                     # Group by day of the year
  summarise(MeanYield2 = mean(MeanYield, na.rm = TRUE),
            sd = sd(MeanYield))
df2 <- df2[df2$MeanYield2!= 0, ]
df2 <- df2[df2$Model!= 'SP', ]
df2 <-na.omit(df2)
df2$Year1<-as.numeric(df2$Year1)

# Filter out unwanted names
df2_NL <- df2 %>%
  filter(!Year1 %in% '1983.5')
# df2_AR <- df2_AR %>%
#   filter(Model != "ST")
df<-df2_NL
df <- df[df$DaysAfterSowing <= 284, ]
df_filled <- df %>%
  group_by(Model, Carbon, Year1) %>%
  mutate(MeanYield = ifelse(is.na(MeanYield2), lag(MeanYield2, order_by = DaysAfterSowing), MeanYield2))  # Fill NA with the last known value
updated_models <- list()
# Ensure logical flow fills NA values correctly from the last valid Yield
for (model in unique(df_filled$Model)) {
  for (carbon in unique(df_filled$Carbon)) {
    for (year in unique(df_filled$Year1)) {
      model_data <- df_filled %>%
        filter(Model == model, Carbon == carbon, Year1 == year)
      
      # Ensure there are rows to process
      if (nrow(model_data) > 0) {
        # Determine the maximum DAS for the current model
        max_das <- max(model_data$DaysAfterSowing, na.rm = TRUE)
        
        # If max_das is less than 150, fill in remaining days
        if (max_das < 284) {
          last_value <- model_data$MeanYield2[model_data$DaysAfterSowing == max_das]
          
          # Ensure last_value is not NA and has a length greater than 0
          if (length(last_value) > 0 && !is.na(last_value)) {
            # Create additional rows for DAS from (max_das + 1) to 150
            additional_rows <- data.frame(
              DaysAfterSowing = (max_das + 1):284,
              MeanYield2 = rep(last_value, 284 - max_das),  # Use the last known yield value
              Model = model,
              Carbon = carbon,
              Year1 = year
            )
            
            # Append the original model data with the additional rows
            updated_models[[length(updated_models) + 1]] <- rbind(model_data, additional_rows)
          }
        } else {
          updated_models[[length(updated_models) + 1]] <- model_data  # No modification needed
        }
      } else {
        # Optionally, you could log or handle the case when no data is available
        message(paste("No data available for Model:", model, "Carbon:", carbon, "Year:", year))
      }
    }
  }
}
#df2_AU <-df_filled
df2_NL <- bind_rows(updated_models)
# Combine all updated models back to a single data frame
df2_NL <- df2_NL %>%
  mutate(MeanYield3 = case_when(
    !is.na(MeanYield2) & !is.na(MeanYield) ~ (MeanYield2 + MeanYield) / 2,  # Calculate mean if both are not NA
    !is.na(MeanYield2) ~ MeanYield2,  # Use Column1 if Column2 is NA
    !is.na(MeanYield) ~ MeanYield,  # Use Column2 if Column1 is NA
    TRUE ~ NA_real_  # Default case for rows where both are NA
  ))


df2_NL <- df2_NL %>% 
  mutate(Group = ifelse(Model %in% c("LD", "MC","AR", "WG","MM"), "Assimilation", "RUE"))

# Define a custom color palette for the two groups
group_colors <- c("Assimilation" = "#00BFC4", "RUE" = "#F8766D")
summary_df <- df2_NL %>%
  group_by(DaysAfterSowing, Group,Carbon,Year1) %>%
  summarise(
    Mean = mean(MeanYield3, na.rm = TRUE),
    SD = sd(MeanYield3, na.rm = TRUE)) 
summary_df_NL<-summary_df%>%
  mutate(Location = 'NL')

summary.all<-rbind(summary_df_AR,summary_df_AU,summary_df_IN,summary_df_NL)
summary.all$Carbon<-factor(summary.all$Carbon,levels=c("C1","C4","C8"))
summary.all$Location<-factor(summary.all$Location,levels=c("AR","AU","IN","NL"))

# summary.all <- summary.all %>%
#   mutate(Location = case_when(Location == "AR" ~ "Argentina",Location == "AU" ~ "Australia", Location == "IN" ~ "India",Location == "NL" ~ "Netherlands"))%>%
#   mutate(Carbon = case_when(Carbon == "C1" ~ "C1:360ppm", Carbon == "C4" ~ "C4:630ppm",Carbon == "C8" ~ "C8:990ppm"))


# Create line plot with shaded area and mean line

make_daily_figure(summary.all, "Bio", "Daily_biomass_CO2", expression(Biomass~(t~ha^{-1})))
####Yield####Yield####Yield
df1<-combined_dailyca

df1<-subset(df1,df1$Nitrogen == "N1"&df1$Temp == "T0"&df1$Location == "AR")
df1<-subset(df1,df1$Carbon == "C1"|df1$Carbon == "C4"|df1$Carbon == "C8")
#df1$Location<-factor(df1$Location,levels=c("AR",'IN','NL','AU'))
df1$Carbon<-factor(df1$Carbon,levels=c("C1","C4","C8"))
#df1$Temp<-factor(df1$Temp,levels=c("T0",'T1','T2'))
df1$Date <- as.Date(df1$Date, format = "%Y-%m-%d")
df1$Yield <- as.numeric(df1$Yield)

#8-10
Biomass_DAS <- function(data) {
  mean_yield_results <- data.frame()
  # Loop over each year in the dataset
  models <- unique(data$Model)
  years<-unique(year(data$Date))
  for (x in models) {
    for (y in years){
      # Define filter for the range from July 1 of year y to March 31 of year y + 1
      filtered_data <- data %>%
        filter(Date >= as.Date(paste0(y, "-08-10")) & Date <= as.Date(paste0(y, "-12-28")))
      
      # Calculate days after sowing
      filtered_data <- filtered_data %>%
        mutate(DaysAfterSowing = as.numeric(Date - as.Date(paste0(y, "-08-10"))),Year1=(y+y+1)/2)
      # Extract the day of the year and calculate mean yield
      daily_mean <- filtered_data %>%
        group_by(DaysAfterSowing,Carbon,Model,Year1) %>%
        summarise(MeanYield = mean(Yield, na.rm = TRUE))
      mean_yield_results <- rbind(mean_yield_results, daily_mean)
    }
    
    # Combine results
    #mean_yield_results <- rbind(mean_yield_results, daily_mean)
  }
  
  return(mean_yield_results)
}
# Run the calculation
mean_yield_results <- Biomass_DAS(df1)
df2 <- mean_yield_results %>%         # Extract day of the year
  group_by(DaysAfterSowing,Carbon,Model,Year1) %>%                     # Group by day of the year
  summarise(MeanYield2 = mean(MeanYield, na.rm = TRUE),
            sd = sd(MeanYield))

# remove_trailing_zeros <- function(data) {
#   # Find the first day where yield is greater than 0
#   first_yield_day <- min(data$DaysAfterSowing[data$MeanYield2 > 0], na.rm = TRUE)
#   
#   # Only keep zeros at the beginning of the season
#   data %>%
#     filter(DaysAfterSowing < first_yield_day | MeanYield2 > 0)
# }
# 
# df_filtered <- df2 %>%
#   group_by(Model) %>%
#   group_modify(~ remove_trailing_zeros(.x)) %>%
#   ungroup()
df2 <- df2 %>%
  group_by(Model) %>%
  filter(any(MeanYield2 != 0)) %>%
  ungroup()
#df2 <- df2[df2$MeanYield2!= 0, ]
df2 <- df2[df2$Model!= 'SP', ]
df2 <- df2[df2$Model!= 'C1', ]
df2 <-na.omit(df2)
df2$Year1<-as.numeric(df2$Year1)
df2$Model<-as.factor(df2$Model)

df<- df2
df <- df[df$DaysAfterSowing <= 140, ]
df_filled <- df %>%
  group_by(Model, Carbon, Year1) %>%
  mutate(MeanYield = ifelse(is.na(MeanYield2), lag(MeanYield2, order_by = DaysAfterSowing), MeanYield2))  # Fill NA with the last known value

# Initialize an empty list to hold modified data for each model, carbon, and year
updated_models <- list()


# Loop through each unique combination of Year, Carbon, and Model
# Loop through each unique combination of Year, Carbon, and Model
for (model in unique(df_filled$Model)) {
  for (carbon in unique(df_filled$Carbon)) {
    for (year in unique(df_filled$Year1)) {
      model_data <- df_filled %>%
        filter(Model == model, Carbon == carbon, Year1 == year)
      
      # Ensure there are rows to process
      if (nrow(model_data) > 0) {
        # Determine the maximum DAS for the current model
        max_das <- max(model_data$DaysAfterSowing, na.rm = TRUE)
        
        # If max_das is less than 150, fill in remaining days
        if (max_das < 140) {
          last_value <- model_data$MeanYield2[model_data$DaysAfterSowing == max_das]
          
          # Ensure last_value is not NA and has a length greater than 0
          if (length(last_value) > 0 && !is.na(last_value)) {
            # Create additional rows for DAS from (max_das + 1) to 150
            additional_rows <- data.frame(
              DaysAfterSowing = (max_das + 1):140,
              MeanYield2 = rep(last_value, 140 - max_das),  # Use the last known yield value
              Model = model,
              Carbon = carbon,
              Year1 = year
            )
            
            # Append the original model data with the additional rows
            updated_models[[length(updated_models) + 1]] <- rbind(model_data, additional_rows)
          }
        } else {
          updated_models[[length(updated_models) + 1]] <- model_data  # No modification needed
        }
      } else {
        # Optionally, you could log or handle the case when no data is available
        message(paste("No data available for Model:", model, "Carbon:", carbon, "Year:", year))
      }
    }
  }
}

# Combine all updated models back to a single data frame
df2_AR <- bind_rows(updated_models)


# df2_AR <- df2_AR %>%
#   filter(Model != "ST")
df2_AR <- df2_AR %>% 
  mutate(Group = ifelse(Model %in% c("LD", "MC","AR", "WG","MM"), "Assimilation", "RUE"))


# Define a custom color palette for the two groups
group_colors <- c("Assimilation" = "blue", "RUE" = "red")

summary_df <- df2_AR %>%
  group_by(DaysAfterSowing, Group,Carbon,Year1) %>%
  summarise(
    Mean = mean(MeanYield2),
    SD = sd(MeanYield2)) 
# Create line plot with shaded area and mean line
summary_df_AR<-summary_df%>%
  mutate(Location = 'AR')



###AUSTRALIA
df1<-combined_dailyca

df1<-subset(df1,df1$Nitrogen == "N1"&df1$Temp == "T0"&df1$Location == "AU")
df1<-subset(df1,df1$Carbon == "C1"|df1$Carbon == "C4"|df1$Carbon == "C8")
#df1$Location<-factor(df1$Location,levels=c("AR",'IN','NL','AU'))
df1$Carbon<-factor(df1$Carbon,levels=c("C1","C4","C8"))

df1$Yield <- as.numeric(df1$Yield)


#8-10
Biomass_DAS <- function(data) {
  mean_yield_results <- data.frame()
  # Loop over each year in the dataset
  models <- unique(data$Model)
  years<-unique(year(data$Date))
  for (x in models) {
    for (y in years){
      # Define filter for the range from July 1 of year y to March 31 of year y + 1
      filtered_data <- data %>%
        filter(Date >= as.Date(paste0(y, "-06-12")) & Date <= as.Date(paste0(y+1, "-04-28")))
      
      # Calculate days after sowing
      filtered_data <- filtered_data %>%
        mutate(DaysAfterSowing = as.numeric(Date - as.Date(paste0(y, "-06-12"))),Year1=(y+y+1)/2)
      # Extract the day of the year and calculate mean yield
      daily_mean <- filtered_data %>%
        group_by(DaysAfterSowing,Carbon,Model,Year1) %>%
        summarise(MeanYield = mean(Yield, na.rm = TRUE))
      mean_yield_results <- rbind(mean_yield_results, daily_mean)
    }
    
    # Combine results
    #mean_yield_results <- rbind(mean_yield_results, daily_mean)
  }
  
  return(mean_yield_results)
}
# Run the calculation
mean_yield_results <- Biomass_DAS(df1)
df2 <- mean_yield_results %>%         # Extract day of the year
  group_by(DaysAfterSowing,Carbon,Model,Year1) %>%                     # Group by day of the year
  summarise(MeanYield2 = mean(MeanYield, na.rm = TRUE),
            sd = sd(MeanYield))
df2 <- df2 %>%
  group_by(Model) %>%
  filter(any(MeanYield2 != 0)) %>%
  ungroup()




df2 <- df2[df2$Model!= 'SP', ]
#df2 <- df2[df2$Model!= 'AW', ]
df2 <- df2[df2$Model!= 'C1', ]
df2 <-na.omit(df2)
df2$Year1<-as.numeric(df2$Year1)

df<- df2
df <- df[df$DaysAfterSowing <= 157, ]

# Calculate per group
group_means <- df %>%
  filter(DaysAfterSowing %in% c(143, 145) & Model == "MC") %>%
  group_by(Model, Carbon, Year1) %>%
  summarise(avg_yield_MC = mean(MeanYield2, na.rm = TRUE), .groups = 'drop')

# Join back and update the values
df <- df %>%
  left_join(group_means, by = c("Model", "Carbon", "Year1")) %>%
  mutate(
    MeanYield2 = ifelse(
      DaysAfterSowing == 144 & Model == "MC",
      avg_yield_MC,
      MeanYield2
    )
  ) 
df$avg_yield_MC <- NULL


df_filled <- df %>%
  group_by(Model, Carbon, Year1) %>%
  mutate(MeanYield = ifelse(is.na(MeanYield2), lag(MeanYield2, order_by = DaysAfterSowing), MeanYield2))  # Fill NA with the last known value

# Initialize an empty list to hold modified data for each model, carbon, and year
updated_models <- list()


###Compensate the missing value until 157
# Loop through each unique combination of Year, Carbon, and Model
for (model in unique(df_filled$Model)) {
  for (carbon in unique(df_filled$Carbon)) {
    for (year in unique(df_filled$Year1)) {
      model_data <- df_filled %>%
        filter(Model == model, Carbon == carbon, Year1 == year)
      
      # Ensure there are rows to process
      if (nrow(model_data) > 0) {
        # Determine the maximum DAS for the current model
        max_das <- max(model_data$DaysAfterSowing, na.rm = TRUE)
        
        # If max_das is less than 150, fill in remaining days
        if (max_das < 157) {
          last_value <- model_data$MeanYield2[model_data$DaysAfterSowing == max_das]
          
          # Ensure last_value is not NA and has a length greater than 0
          if (length(last_value) > 0 && !is.na(last_value)) {
            # Create additional rows for DAS from (max_das + 1) to 150
            additional_rows <- data.frame(
              DaysAfterSowing = (max_das + 1):157,
              MeanYield2 = rep(last_value, 157 - max_das),  # Use the last known yield value
              Model = model,
              Carbon = carbon,
              Year1 = year
            )
            
            # Append the original model data with the additional rows
            updated_models[[length(updated_models) + 1]] <- rbind(model_data, additional_rows)
          }
        } else {
          updated_models[[length(updated_models) + 1]] <- model_data  # No modification needed
        }
      } else {
        # Optionally, you could log or handle the case when no data is available
        message(paste("No data available for Model:", model, "Carbon:", carbon, "Year:", year))
      }
    }
  }
}

# Combine all updated models back to a single data frame
df2_AU <- bind_rows(updated_models)
# Combine all updated models back to a single data frame
df2_AU <- df2_AU %>%
  mutate(MeanYield3 = case_when(
    !is.na(MeanYield2) & !is.na(MeanYield) ~ (MeanYield2 + MeanYield) / 2,  # Calculate mean if both are not NA
    !is.na(MeanYield2) ~ MeanYield2,  # Use Column1 if Column2 is NA
    !is.na(MeanYield) ~ MeanYield,  # Use Column2 if Column1 is NA
    TRUE ~ NA_real_  # Default case for rows where both are NA
  ))

replace_after_decline <- function(data) {
  # 1. Find the maximum yield before the decline
  # (assuming decline is the first drop from the maximum yield)
  
  max_yield <- max(data$MeanYield3)
  decline_day <- NA
  
  # Find first day where yield drops from max
  for (i in 2:nrow(data)) {
    if (data$MeanYield3[i] < data$MeanYield3[i-1]) {
      decline_day <- data$DaysAfterSowing[i]
      break
    }
  }
  
  if (is.na(decline_day)) {
    # no decline found; keep original
    return(data)
  }
  
  data %>%
    mutate(
      MeanYield3 = ifelse(DaysAfterSowing >= decline_day & DaysAfterSowing <= 157,max_yield,MeanYield3))
}

# Apply to each model
df2_AU <- df2_AU %>%
  group_by(Model, Carbon, Year1) %>%
  group_modify(~replace_after_decline(.x)) %>%
  ungroup()


df2_AU <- df2_AU %>% 
  mutate(Group = ifelse(Model %in% c("LD", "MC","AR", "WG","MM"), "Assimilation", "RUE"))

# Define a custom color palette for the two groups
group_colors <- c("Assimilation" = "blue", "RUE" = "red")
summary_df <- df2_AU %>%
  group_by(DaysAfterSowing, Group,Carbon,Year1) %>%
  summarise(
    Mean = mean(MeanYield3, na.rm = TRUE),
    SD = sd(MeanYield3, na.rm = TRUE)) 
summary_df_AU<-summary_df%>%
  mutate(Location = 'AU')

#####india
df1<-combined_dailyca

df1<-subset(df1,df1$Nitrogen == "N1"&df1$Temp == "T0"&df1$Location == "IN")
df1<-subset(df1,df1$Carbon == "C1"|df1$Carbon == "C4"|df1$Carbon == "C8")
#df1$Location<-factor(df1$Location,levels=c("AR",'IN','NL','AU'))
df1$Carbon<-factor(df1$Carbon,levels=c("C1","C4","C8"))
df1$Yield <- as.numeric(df1$Yield)


#8-10
Biomass_DAS <- function(data) {
  mean_yield_results <- data.frame()
  # Loop over each year in the dataset
  models <- unique(data$Model)
  years<-unique(data$Year)
  for (x in models) {
    for (y in years){
      # Define filter for the range from July 1 of year y to March 31 of year y + 1
      filtered_data <- data %>%
        filter(Date >= as.Date(paste0(as.numeric(y), "-11-24")) & Date <= as.Date(paste0(as.numeric(y)+1, "-09-20")))
      
      # Calculate days after sowing
      filtered_data <- filtered_data %>%
        mutate(DaysAfterSowing = as.numeric(Date - as.Date(paste0(y, "-11-24"))),Year1=(as.numeric(y)+as.numeric(y)+1)/2)
      # Extract the day of the year and calculate mean yield
      daily_mean <- filtered_data %>%
        group_by(DaysAfterSowing,Carbon,Model,Year1) %>%
        summarise(MeanYield = mean(Yield, na.rm = TRUE))
      mean_yield_results <- rbind(mean_yield_results, daily_mean)
    }
    
    # Combine results
    #mean_yield_results <- rbind(mean_yield_results, daily_mean)
  }
  
  return(mean_yield_results)
}
# Run the calculation

mean_yield_results <- Biomass_DAS(df1)
df2 <- mean_yield_results %>%         # Extract day of the year
  group_by(DaysAfterSowing,Carbon,Model,Year1) %>%                     # Group by day of the year
  summarise(MeanYield2 = mean(MeanYield, na.rm = TRUE),
            sd = sd(MeanYield))
df2 <- df2 %>%
  group_by(Model) %>%
  filter(any(MeanYield2 != 0)) %>%
  ungroup()
df2 <- df2[df2$Model!= 'SP', ]
df2 <- df2[df2$Model!= 'C1', ]
df2 <-na.omit(df2)
df2$Year1<-as.numeric(df2$Year1)

# Filter out unwanted names
df2_IN <- df2 %>%
  filter(!Year1 %in% '1985.5')
df<-df2_IN
df <- df[df$DaysAfterSowing <= 130, ]

df$MeanYield2[df$Carbon == 'C1' & df$Model == "MC" & df$DaysAfterSowing == 124] <- 3.64
df$MeanYield2[df$Carbon == 'C1' & df$Model == "MC" & df$DaysAfterSowing == 125] <- 3.66
df$MeanYield2[df$Carbon == 'C4' & df$Model == "MC" & df$DaysAfterSowing == 124] <- 5.107
df$MeanYield2[df$Carbon == 'C4' & df$Model == "MC" & df$DaysAfterSowing == 125] <- 5.143
df$MeanYield2[df$Carbon == 'C8' & df$Model == "MC" & df$DaysAfterSowing == 124] <- 6.347
df$MeanYield2[df$Carbon == 'C8' & df$Model == "MC" & df$DaysAfterSowing == 125] <- 6.403
df$MeanYield2[df$Carbon == 'C4' & df$Model == "ST" & df$DaysAfterSowing == 130] <- 4.85
df$MeanYield2[df$Carbon == 'C8' & df$Model == "ST" & df$DaysAfterSowing == 130] <- 5.51

df_filled <- df %>%
  group_by(Model, Carbon, Year1) %>%
  mutate(MeanYield = ifelse(is.na(MeanYield2), lag(MeanYield2, order_by = DaysAfterSowing), MeanYield2))  # Fill NA with the last known value
updated_models <- list()
# Ensure logical flow fills NA values correctly from the last valid Yield
for (model in unique(df_filled$Model)) {
  for (carbon in unique(df_filled$Carbon)) {
    for (year in unique(df_filled$Year1)) {
      model_data <- df_filled %>%
        filter(Model == model, Carbon == carbon, Year1 == year)
      
      # Ensure there are rows to process
      if (nrow(model_data) > 0) {
        # Determine the maximum DAS for the current model
        max_das <- max(model_data$DaysAfterSowing, na.rm = TRUE)
        
        # If max_das is less than 150, fill in remaining days
        if (max_das < 130) {
          last_value <- model_data$MeanYield2[model_data$DaysAfterSowing == max_das]
          
          # Ensure last_value is not NA and has a length greater than 0
          if (length(last_value) > 0 && !is.na(last_value)) {
            # Create additional rows for DAS from (max_das + 1) to 150
            additional_rows <- data.frame(
              DaysAfterSowing = (max_das + 1):130,
              MeanYield2 = rep(last_value, 130 - max_das),  # Use the last known yield value
              Model = model,
              Carbon = carbon,
              Year1 = year
            )
            
            # Append the original model data with the additional rows
            updated_models[[length(updated_models) + 1]] <- rbind(model_data, additional_rows)
          }
        } else {
          updated_models[[length(updated_models) + 1]] <- model_data  # No modification needed
        }
      } else {
        # Optionally, you could log or handle the case when no data is available
        message(paste("No data available for Model:", model, "Carbon:", carbon, "Year:", year))
      }
    }
  }
}
#df2_AU <-df_filled
df2_IN <- bind_rows(updated_models)
df2_IN <- df2_IN %>%
  mutate(MeanYield3 = case_when(
    !is.na(MeanYield2) & !is.na(MeanYield) ~ (MeanYield2 + MeanYield) / 2,  # Calculate mean if both are not NA
    !is.na(MeanYield2) ~ MeanYield2,  # Use Column1 if Column2 is NA
    !is.na(MeanYield) ~ MeanYield,  # Use Column2 if Column1 is NA
    TRUE ~ NA_real_  # Default case for rows where both are NA
  ))


replace_after_decline <- function(data) {
  # 1. Find the maximum yield before the decline
  # (assuming decline is the first drop from the maximum yield)
  
  max_yield <- max(data$MeanYield3)
  decline_day <- NA
  
  # Find first day where yield drops from max
  for (i in 2:nrow(data)) {
    if (data$MeanYield3[i] < data$MeanYield3[i-1]) {
      decline_day <- data$DaysAfterSowing[i]
      break
    }
  }
  
  if (is.na(decline_day)) {
    # no decline found; keep original
    return(data)
  }
  
  data %>%
    mutate(
      MeanYield3 = ifelse(DaysAfterSowing >= decline_day & DaysAfterSowing <= 130,max_yield,MeanYield3))
}



# Apply the function to models except "MC" and "LD"
df2_IN <- df2_IN %>%
  group_by(Model, Carbon, Year1) %>%
  group_modify(~ {
    if (.y$Model == "AR") {
      replace_after_decline(.x)
    } else {
      .x
    }
  }) %>%
  ungroup()





# df2_AR <- df2_AR %>%
#   filter(Model != "ST")
df2_IN <- df2_IN %>% 
  mutate(Group = ifelse(Model %in% c("LD", "MC","AR", "WG","MM"), "Assimilation", "RUE"))

# Define a custom color palette for the two groups
group_colors <- c("Assimilation" = "blue", "RUE" = "red")
summary_df <- df2_IN %>%
  group_by(DaysAfterSowing, Group,Carbon,Year1) %>%
  summarise(
    Mean = mean(MeanYield3, na.rm = TRUE),
    SD = sd(MeanYield3, na.rm = TRUE)) 
summary_df_IN<-summary_df%>%
  mutate(Location = 'IN')

###Netherlands
df1<-combined_dailyca

df1<-subset(df1,df1$Nitrogen == "N1"&df1$Temp == "T0"&df1$Location == "NL")
df1<-subset(df1,df1$Carbon == "C1"|df1$Carbon == "C4"|df1$Carbon == "C8")
#df1$Location<-factor(df1$Location,levels=c("AR",'IN','NL','AU'))
df1$Carbon<-factor(df1$Carbon,levels=c("C1","C4","C8"))
df1$Yield <- as.numeric(df1$Yield)


#8-10
Biomass_DAS <- function(data) {
  mean_yield_results <- data.frame()
  # Loop over each year in the dataset
  models <- unique(data$Model)
  years<-unique(data$Year)
  for (x in models) {
    for (y in years){
      # Define filter for the range from July 1 of year y to March 31 of year y + 1
      filtered_data <- data %>%
        filter(Date >= as.Date(paste0(as.numeric(y), "-10-21")) & Date <= as.Date(paste0(as.numeric(y)+1, "-09-30")))
      
      # Calculate days after sowing
      filtered_data <- filtered_data %>%
        mutate(DaysAfterSowing = as.numeric(Date - as.Date(paste0(y, "-10-21"))),Year1=(as.numeric(y)+as.numeric(y)+1)/2)
      # Extract the day of the year and calculate mean yield
      daily_mean <- filtered_data %>%
        group_by(DaysAfterSowing,Carbon,Model,Year1) %>%
        summarise(MeanYield = mean(Yield, na.rm = TRUE))
      mean_yield_results <- rbind(mean_yield_results, daily_mean)
    }
    
    # Combine results
    #mean_yield_results <- rbind(mean_yield_results, daily_mean)
  }
  
  return(mean_yield_results)
}
# Run the calculation

mean_yield_results <- Biomass_DAS(df1)
df2 <- mean_yield_results %>%         # Extract day of the year
  group_by(DaysAfterSowing,Carbon,Model,Year1) %>%                     # Group by day of the year
  summarise(MeanYield2 = mean(MeanYield, na.rm = TRUE),
            sd = sd(MeanYield))
df2 <- df2 %>%
  group_by(Model) %>%
  filter(any(MeanYield2 != 0)) %>%
  ungroup()
df2 <- df2[df2$Model!= 'SP', ]
df2 <- df2[df2$Model!= 'C1', ]
df2 <-na.omit(df2)
df2$Year1<-as.numeric(df2$Year1)

# Filter out unwanted names
df2_NL <- df2 %>%
  filter(!Year1 %in% '1983.5')
df<-df2_NL
df <- df[df$DaysAfterSowing <= 284, ]
df_filled <- df %>%
  group_by(Model, Carbon, Year1) %>%
  mutate(MeanYield = ifelse(is.na(MeanYield2), lag(MeanYield2, order_by = DaysAfterSowing), MeanYield2))  # Fill NA with the last known value
updated_models <- list()
# Ensure logical flow fills NA values correctly from the last valid Yield
for (model in unique(df_filled$Model)) {
  for (carbon in unique(df_filled$Carbon)) {
    for (year in unique(df_filled$Year1)) {
      model_data <- df_filled %>%
        filter(Model == model, Carbon == carbon, Year1 == year)
      
      # Ensure there are rows to process
      if (nrow(model_data) > 0) {
        # Determine the maximum DAS for the current model
        max_das <- max(model_data$DaysAfterSowing, na.rm = TRUE)
        
        # If max_das is less than 150, fill in remaining days
        if (max_das < 284) {
          last_value <- model_data$MeanYield2[model_data$DaysAfterSowing == max_das]
          
          # Ensure last_value is not NA and has a length greater than 0
          if (length(last_value) > 0 && !is.na(last_value)) {
            # Create additional rows for DAS from (max_das + 1) to 150
            additional_rows <- data.frame(
              DaysAfterSowing = (max_das + 1):284,
              MeanYield2 = rep(last_value, 284 - max_das),  # Use the last known yield value
              Model = model,
              Carbon = carbon,
              Year1 = year
            )
            
            # Append the original model data with the additional rows
            updated_models[[length(updated_models) + 1]] <- rbind(model_data, additional_rows)
          }
        } else {
          updated_models[[length(updated_models) + 1]] <- model_data  # No modification needed
        }
      } else {
        # Optionally, you could log or handle the case when no data is available
        message(paste("No data available for Model:", model, "Carbon:", carbon, "Year:", year))
      }
    }
  }
}

#df2_AU <-df_filled
df2_NL <- bind_rows(updated_models)
# df2_AR <- df2_AR %>%
#   filter(Model != "ST")
df2_NL <- df2_NL %>% 
  mutate(Group = ifelse(Model %in% c("LD", "MC","AR", "WG","MM"), "Assimilation", "RUE"))

# Define a custom color palette for the two groups
group_colors <- c("Assimilation" = "blue", "RUE" = "red")
summary_df <- df2_NL %>%
  group_by(DaysAfterSowing, Group,Carbon,Year1) %>%
  summarise(
    Mean = mean(MeanYield2, na.rm = TRUE),
    SD = sd(MeanYield2, na.rm = TRUE)) 

summary_df_NL<-summary_df%>%
  mutate(Location = 'NL')


summary.all<-rbind(summary_df_AR,summary_df_AU,summary_df_IN,summary_df_NL)
summary.all$Carbon<-factor(summary.all$Carbon,levels=c("C1","C4","C8"))
summary.all$Location<-factor(summary.all$Location,levels=c("AR","AU","IN","NL"))
# Create line plot with shaded area and mean line

make_daily_figure(summary.all, "Yield", "Daily_yield_CO2", expression(Yield~(t~ha^{-1})))
