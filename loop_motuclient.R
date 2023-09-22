library(lubridate)

out_dir = setwd("C://Users/edimedio/Documents/CMEMS/R")      # set work directory

USERNAME = readline("Enter your username: ")                 # input your username
PASSWORD = readline("Enter your password: ")                 # input your password 

# Product and dataset IDs
serviceId = "NORTHWESTSHELF_ANALYSIS_FORECAST_PHY_004_013-TDS"
productId = "MetO-NWS-PHY-dm-SAL"

# Ocean Variable(s)
variable <- c("--variable so")

# Time range
date_min = ymd(20210101)
date_max = ymd(20211231)

# Geographic area and depth level 
lon = list(-6.93, 2.30)                                     # lon_min, lon_max
lat = list(47.49, 51.65)                                     # lat_min, lat_max
# (Optional) 
depth = list(0.49, 11.4)                                     # depth_min, depth_max 


while (date_min <= date_max) {    
  delta=date_min+ddays(7)                 #loop per week      
  
  # Output filename    
  out_name = paste("NWS_data_",date_min,".nc", sep="")
  
  command <- paste ("python -m motuclient --motu https://nrt.cmems-du.eu/motu-web/Motu --service-id", serviceId,                    
                    "--product-id", productId, "--longitude-min ", lon[1],                    
                    "--longitude-max ", lon[2], "--latitude-min ", lat[1], "--latitude-max ", lat[2], 
                    "--date-min ", date_min, "12:00:00 --date-max ", delta, 
                    "12:00:00 --depth-min", depth[1], "--depth-max", depth[2],                    
                    variable, "--out-dir", out_dir, "--out-name", out_name, 
                    "--user", USERNAME, "--pwd", PASSWORD, sep = " ")
  print(paste("============= Download starting on",date_min,"=============", sep=" "))
  
  print(command) 
  
  date_min=date_min+ddays(8)            #time incrementation
  
 # system(command, intern = TRUE)
}
print(paste("============= Download completed! All files are stored in ",out_dir,"=============", sep=" "))

