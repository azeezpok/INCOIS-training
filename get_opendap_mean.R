library(ncdf4)
library(lubridate)

# Define the URL of the OPeNDAP server and the dataset you want to access
opendap_url <- "http://tds.hycom.org/thredds/dodsC/GLBu0.08/expt_19.1"
dataset_path <- "path_to_your_dataset"

# Open the connection to the OPeNDAP server
nc <- nc_open(opendap_url)

# List the available variables in the dataset
variables <- names(nc$var)

## Get dataset's dimensions 
# Longitude
lon <- ncvar_get(nc, "lon")
nlon <- dim(lon)
# Latitude
lat <- ncvar_get(nc, "lat")
nlat <- dim(lat)

# Check dimensions
print(c(nlon,nlat))

# Time
time<-ncvar_get(nc,"time")
nt <- dim(time)
t_units <- ncatt_get(nc, "time", "units")
t_units
# convert time -- split the time units string into fields
t_ustr <- strsplit(t_units$value, " ")
t_dstr <- strsplit(unlist(t_ustr)[3], "-")
date <- ymd(t_dstr) + dhours(time)      
date

# Depth
depth<-ncvar_get(nc,"depth")
dim(depth)

x <- c(72, 77)
y <- c(9, 18)
t <- c("2001-01-01", "2009-12-31")
z <- c(0, 50)

# Function to get the indices from the ranges
btw <- function(data, num, exact=FALSE){
  if(exact){
    which(data %in% num)
  }else{
    min(which(data >= min(num))):max(which(data <= max(num)))
  }
}

# Starting indices
lon_indices <- btw(data = lon, num = x)
lat_indices <- btw(data = lat, num = y)
time_indices <- btw(data = as.Date(date), num = as.Date(t))
depth_indices <- btw(data = depth, num = z)

# Count number of indices to extract along each dimension
lon_n <- length(lon_indices)
lat_n <- length(lat_indices)
time_n <- length(time_indices)
depth_n <- length(depth_indices)

# Start and Count vectors
offset <- c(lon_indices[1], lat_indices[1], depth_indices[1], time_indices[1])    #lon,lat,depth,time
count <- c(lon_n, lat_n, depth_n, time_n)

# set up results
results_df <- data.frame(date=date[time_indices])
for(variable in c("water_u", "water_v", "water_temp", "salinity"))
  for(dep in c(0,10,30,50))
    results_df[paste0(variable,"_",dep,"m")] <- NA

for(variable in c("water_u", "water_v", "water_temp", "salinity")){
  print(variable)
  val <- NULL
  date_vec <- NULL
  for(i in 1:length(time_indices)){
    print(i)
    offset <- c(lon_indices[1], lat_indices[1], depth_indices[1], time_indices[i])    #lon,lat,depth,time
    count <- c(lon_n, lat_n, depth_n, 1)
    dat <- ncvar_get(nc, selected_variable, start = offset, count = count)
    for(dep in c(0,10,30,50)){
      idepth <- which(depth[depth_indices]==dep)
      # Get to get the summary variable
      val <- mean(dat[,,idepth], na.rm=TRUE)
      results_df[i,paste0(variable,"_",dep,"m")] <- val
    }
  }
  save(results_df, file="hycom_mean.RData")
}
write.csv(results_df, file="hycom_kerala.com")

