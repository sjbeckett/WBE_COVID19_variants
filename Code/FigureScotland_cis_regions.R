#SCOTLAND MAP of CIS regions

checkinggeom = file.exists("../Data/scotland_cis_regions.geojson")
if (checkinggeom==FALSE){
tempdest = tempfile(fileext=".zip")
download.file("https://github.com/pouwelskb/shapefiles/raw/main/Covid_Infection_Survey__December_2020__UK_BUC-shp%20(3).zip", 
              destfile = tempdest , mode='wb')
			  
tempfolder = tempdir()
unzip(tempdest, exdir = tempfolder)		  
	
mysf = read_sf(paste0(tempfolder,"/Covid_Infection_Survey__December_2020__UK_BUC.shp"))
SCOmap =  mysf[123:128,c(2,5)]
colnames(SCOmap) = c("CISregion","geometry")
st_write(SCOmap , "../Data/scotland_cis_regions.geojson", driver = "GeoJSON")

unlink(tempdest)
unlink(tempfolder)
}


#load in ww sampling locations:
wwsites = read.csv("https://github.com/BioRDM/COVID-Wastewater-Scotland/raw/refs/heads/main/data/sampling_sites.csv")

wwpoints = st_as_sf(wwsites, coords = c("Longitude_dd","Latitude_dd"), crs = 4326)


#plotting
scomap = read_sf("../Data/scotland_cis_regions.geojson")
#plot(scomap)


#find which sites are in which regions
wwpoints = st_transform(wwpoints, 27700) #assign to same projection CRS
points_with_regions <- st_join(wwpoints, scomap, join = st_nearest_feature) #strict intersect has some NA values, visually these are likely coastal.
#162 features, but only 122 unique geometries - matching number of sites in data.


file_name="../Figures/Scotland_ww_CISregions.pdf"
pdf(file = paste0(file_name), width = 6, height = 6)
p = ggplot(scomap) + geom_sf(mapping = aes(fill = CISregion), color = NA,alpha=0.5) + labs(fill = "CIS region")+
geom_sf(data = wwpoints, color="black", size = 1, alpha = 1)+theme_minimal()
print(p)
dev.off()

#store ww sites linked to CIS regions
write.csv(st_drop_geometry(points_with_regions[,c(2,6)]), file= "../Data/site_CISregion.csv", row.names = FALSE)

