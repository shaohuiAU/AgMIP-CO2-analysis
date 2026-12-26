library(raster)
library(ggplot2)
library(rnaturalearth)
library(rnaturalearthdata)
library(dplyr)
library(ggspatial)
library(smplot2)
library(ggsignif) # Significance Brackets for 'ggplot2'
if (!require(devtools)) {
  install.packages("devtools")
}

# Install gghalves directly from GitHub
devtools::install_github('erocoar/gghalves')
library(gghalves)
library(Matrix)
library(minpack.lm)
library(cowplot)
library(readxl)
world <- ne_countries(scale = "medium", returnclass = "sf")
#world <- world[world$region != "Antarctica", ]


sm_palette(3)
wheat_raster <- raster("C:/Users/au702133/OneDrive - Aarhus Universitet/Desktop/AgMIP/wheat map/wheat_HarvestedAreaHectares.tif")
# Define the matrix for reclassification: from, to, become
reclass_matrix <- cbind(0, 0, NA)

# Apply the reclassification, converting 0 to NA
wheat_raster_na <- reclassify(wheat_raster, reclass_matrix)

resampled_wheat <- aggregate(wheat_raster_na, fact = 10, fun = mean) 
plot(resampled_wheat, main="10km Resolution Wheat Production Map")

wheat_df <- as.data.frame(resampled_wheat, xy = TRUE, na.rm = TRUE)
wheat_df <- wheat_df[wheat_df$wheat_HarvestedAreaHectares > 50, ]

wheat_df$wheat_production[wheat_df$wheat_HarvestedAreaHectares == 0] <- NA
#wheat_df$wheat_production[wheat_df$wheat_HarvestedAreaHectares <= 1000] <- NA

names(wheat_df) <- c('x', 'y', 'wheat_production')
wheat_df$wheat_production <- 100

fill_color <- "#D3BA7F"  # Dark green or any color you prefer

# Modify wheat_df to add a new variable showing the area as legend
wheat_df$wheat_area <- "Wheat Area"  # This helps in creating a legend entry


locations<-read_excel("C:\\Users\\au702133\\OneDrive - Aarhus Universitet\\Desktop/AgMIP/Map.co.xlsx",col_names = TRUE,sheet = "Sheet1")
locations$Method<-factor(locations$Method,levels=c("Chamber",'OTC','FACE','Simulation'))
p1<-ggplot() +
  geom_raster(data = wheat_df, aes(x = x, y = y, fill = wheat_area)) +
  scale_fill_manual(name = "Area", values = fill_color) +
  geom_sf(data = world, fill = NA, color = "grey30", size = 0.4) +
  # Add points for the locations
  geom_segment(data = locations,
               aes(x = Longitude, y = Latitude , xend = Longitude2, yend = Latitude2), # nail shaft
               size = 0.5, color = "black") +
  geom_point(data = locations[locations$Method != "Simulation", ], aes(x = Longitude2, y = Latitude2,color = Method,shape = Method),size = 3) +
  scale_color_manual(values = c("Chamber" = "#1262b3", "OTC" = "#0f993d", "FACE" = "#cc1489",'Simulation'='#C77CFF'))+
  scale_shape_manual(values = c("Chamber" = 19, "OTC" = 19, "FACE" = 19, 'Simulation'=17))+
  geom_text(data = locations[locations$Method == "Simulation", ],
            aes(x = Longitude2, y = Latitude2, label = "\u2605"),
            size=8, color="red")+
  geom_text(aes(x=-160, y=85, label="(a)"), size= 8,face="bold",color="black")+
  geom_text(aes(x=-146, y=-45, label="Simulation"), size= 5.5,face="bold",color="black")+
  geom_text(aes(x=-170, y=-44, label="\u2605"), size= 8,face="bold",color="red")+
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  theme_minimal() +
  theme(
    panel.border = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.ticks = element_blank(),
    axis.text = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y = element_blank())+
  theme(legend.title=element_blank(),plot.background = element_blank(),
        panel.background=element_rect(fill="transparent",colour=NA),
        legend.position = c(0.08, 0.28),legend.direction = "vertical",
        legend.key.size=unit(0.75,'cm'),legend.key.width=unit(0.9,'cm'),
        legend.text = element_text(colour="black", size=15,face="bold"),
        legend.text.align = 0,
        legend.background = element_rect(fill='transparent', color=NA),
        legend.box.background = element_rect(fill='transparent', color=NA))
  
p1
tiff(file = "C:\\Users\\au702133\\OneDrive - Aarhus Universitet\\Desktop/AgMIP//Figure/WORLD.map.tiff", res = 500, width = 6800, height = 3000, compression = "lzw")
p1
dev.off()

df <- read_excel("C:\\Users\\au702133\\OneDrive - Aarhus Universitet\\Desktop/AgMIP/Literature Dataset compare.xlsx",col_names = TRUE,sheet = "compare face mean")
#df <- df %>% rename(CO2amount = `CO2 amount`)
df$percent<-as.numeric(df$percent)
df$CO2amount<-as.numeric(df$CO2amount)

# df[df$Method == 'Chamber', "Method"] <- "Chamber (n=87)"
# df[df$Method == 'OTC', "Method"] <- "OTC (n=48)"
# df[df$Method == 'FACE', "Method"] <- "FACE (n=155)"
# df[df$Method == 'Simulation', "Method"] <- "Simulation (n=2800)"
df1<-df
#df1$Method<-factor(df1$Method,levels=c("Chamber (n=87)",'OTC (n=48)','FACE (n=155)','Simulation (n=2800)'))
df1$Method<-factor(df1$Method,levels=c("Chamber",'OTC','FACE','Simulation'))
p2<-ggplot(df1,aes(Method, percent, fill=Method))+
  geom_half_violin(position = position_nudge(x=0.25),side = "r",width=0.8,alpha=0.8,color=NA)+
  geom_boxplot(width=0.4,size=1.2,alpha=0.8,outlier.color =NA)+
  #geom_jitter(width=0.1,aes(fill=Method),shape=21,size=2.5,alpha=0.5)+
  geom_hline(yintercept = 0, linetype = 2, color = "red",linewidth=1)+
  # geom_signif(comparisons = list(c("Chamber","OTC"),c("OTC","FACE"),
  #                                c("Chamber","FACE")),
  #             map_signif_level = T, 
  #             test = t.test, 
  #             y_position = c(160,180,200),
  #             tip_length = c(0,0,0,0,0,0),
  #             size=1,color="black",textsize = 6)+
  ylab(expression(Relative~~Yield~~change~('%')))+
  scale_y_continuous(limits = c(-80,220),breaks = c(-50,0,50,100,150,200))+
  theme_bw()+
  geom_text(aes(x=0.6, y=210, label="(b)"), size=8,face="bold",color="black")+
  theme(panel.grid = element_blank(),
        panel.border = element_rect(size = 1),
        axis.text.x = element_text(color = "black", size = 13),
        axis.text.y = element_text(color = "black",size = 13),
        legend.position = "none",
        axis.ticks = element_line(color="black",linewidth = 1))+
  labs(x=NULL)+
  scale_fill_manual(values = c("#1262b3","#0f993d","#cc1489","#D46C4E"))+
  theme(axis.text.x = element_text(colour="black", size=15,face="bold"))+
  theme(axis.text.y = element_text(colour="black", size=15,face="bold"))+
  theme(axis.title.y = element_text(colour="black", size=18,face="bold"))+
  theme(plot.margin = unit(c(0.15,0.1,1.2,0.1), "cm"))
p2

df[df$Method == 'Chamber', "Method"] <- "Chamber (n=87)"
df[df$Method == 'OTC', "Method"] <- "OTC (n=48)"
df[df$Method == 'FACE', "Method"] <- "FACE (n=155)"
df[df$Method == 'Simulation', "Method"] <- "Simulation (n=2800)"
df$Method<-factor(df$Method,levels=c("Chamber (n=87)",'OTC (n=48)','FACE (n=155)','Simulation (n=2800)'))
p3<-ggplot(df,aes(CO2amount, percent, color=Method,shape=Method))+
  geom_point(size=3,stroke = 2) +
  ylab(expression(Relative~~Yield~~change~('%')))+
  xlab(expression(Elevated~~'['~CO[2]~']'~(ppm)))+
  scale_y_continuous(limits = c(-80,220),breaks = c(-50,0,50,100,150,200))+
  scale_x_continuous(limits = c(350, 1050), breaks = c(400, 600,800,1000), expand = c(0, 0)) +
  theme_bw()+
  theme(panel.grid = element_blank(),
        panel.border = element_rect(size = 1),
        axis.text.x = element_text(color = "black", size = 13),
        axis.text.y = element_text(color = "black",size = 13),
        legend.position = "none",
        axis.ticks = element_line(color="black",linewidth = 1))+
  geom_text(aes(x=380, y=210, label="(c)"), size= 8,face="bold",color="black")+
  scale_color_manual(values = c("#1262b3","#0f993d","#cc1489","#D46C4E"))+
  scale_shape_manual(values = c(1,1,1,2))+
  theme(axis.text.x = element_text(colour="black", size=15,face="bold"))+
  theme(axis.text.y = element_text(colour="black", size=15,face="bold"))+
  theme(axis.title.y = element_text(colour="black", size=18,face="bold"))+
  theme(axis.title.x = element_text(colour="black", size=18,face="bold"))+
  theme(legend.title=element_blank(),plot.background = element_blank(),
        panel.background=element_rect(fill="transparent",colour=NA),
        legend.position = c(0.75, 0.85),legend.direction = "vertical",
        legend.key.size=unit(0.75,'cm'),legend.key.width=unit(0.9,'cm'),
        legend.text = element_text(colour="black", size=14,face="bold"),
        legend.text.align = 0,
        legend.background = element_rect(fill='transparent', color=NA),
        legend.box.background = element_rect(fill='transparent', color=NA))
p3

plot_grid(p1,plot_grid(p2, p3, ncol=2),  # p2 and p3 side by side in the second row
  nrow=2,rel_widths = c(1, 1),rel_heights = c(1, 1))
tiff(file = "C:\\Users\\au702133\\OneDrive - Aarhus Universitet\\Desktop/AgMIP//Figure/WORLD.map.compar5.tiff", res = 500, width = 5800, height = 5400, compression = "lzw")
plot_grid(p1,plot_grid(p2, p3, ncol=2),  # p2 and p3 side by side in the second row
          nrow=2,rel_widths = c(1, 1),rel_heights = c(1, 1))
dev.off()


# Step 1: nest the data by Method
nested_df <- df %>%
  group_by(Method) %>%
  nest()

# Step 2: fit model for each group and store it
nested_models <- nested_df %>%
  mutate(
    model = map(data, ~ lm(percent ~ I(CO2amount^2) + I(CO2amount) -1, data= .))
  )

# Step 3: generate prediction curves for each method
CO2_seq <- seq(
  min(df$CO2amount, na.rm=TRUE),
  max(df$CO2amount, na.rm=TRUE),
  length.out=100
)
# Generate predictions for each group
predict_dfs <- nested_models %>%
  mutate(
    pred_data = map2(
      model,
      Method,
      ~ {
        preds <- predict(.x, newdata = data.frame(CO2amount=CO2_seq))
        df_pred <- data.frame(CO2amount=CO2_seq, percent=preds)
        df_pred$Method <- .y
        df_pred
      }
    )
  ) %>%
  unnest(cols = c(pred_data), names_repair = "unique")

colnames(predict_dfs)<-c('Method','data','model','CO2amount','percent','Method2')
ggplot(df, aes(x=CO2amount, y=percent, color=Method)) +
  geom_point(size=2) +
  geom_line(data=predict_dfs, aes(x=CO2amount, y=percent, color=Method), size=1) +
  labs(x="CO2 Amount", y="Percent", title="Quadratic Fits for Each Method")


# For each method, predict the ratio
predict_list <- df %>%
  distinct(Method) %>%  # get unique methods
  rowwise() %>%
  do({
    method_name <- .$Method
    # get the model for this method
    model <- models %>% filter(Method == method_name) %>% pull(model)
    # Generate predictions
    pred <- predict(model, newdata = data.frame(CO2amount=CO2_seq))
    data.frame(Method=method_name, CO2amount=CO2_seq, ratio=pred)
  })

fit_curve_through_point <- function(df, target_x, target_y) {
  # Filter out data points exactly at (target_x, target_y) if needed
  # or include all data
  
  # Fit a model with one parameter
  fit_fn <- function(a, data) {
    b <- -a * target_x
    # Calculate residuals
    pred <- a * data$CO2amount^2 + b * data$CO2amount
    sum((data$percent - pred)^2)
  }
  
  # Use optim to find optimal a
  res <- optim(par=0.0, fn=fit_fn, data=df)
  a_est <- res$par
  b_est <- -a_est * target_x
  
  list(a=a_est, b=b_est)
}

# Apply to your data (excluding the point you want it pass through, if you want)
result <- fit_curve_through_point(df, 360, 0)

# Create the predicted curve
CO2_seq <- seq(min(df$CO2amount), max(df$CO2amount), length.out=100)
predicted <- result$a * CO2_seq^2 + result$b * CO2_seq

# Plot the data and the fitted curve
ggplot(df, aes(x=CO2amount, y=percent, color=Method)) +
  geom_point() +
  geom_line(aes(x=CO2_seq, y=predicted), color='blue') +
  geom_point(aes(x=360, y=0), color='red', shape=4, size=3) 
