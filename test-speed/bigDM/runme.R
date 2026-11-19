library(INLA)
library(bigDM)
library(sf)
temp <- tempfile()
filename <- paste(temp,"zip",sep=".")
if (!file.exists("Carto_SpainMUN.zip")) {
    download.file("https://emi-sstcdapp.unavarra.es/bigDM/inst/shape/Carto_SpainMUN.zip","Carto_SpainMUN.zip")
}
unzip("Carto_SpainMUN.zip",exdir=temp)
carto_sf <- st_read(temp)
unlink(temp, recursive = TRUE)
##url <- "https://emi-sstcdapp.unavarra.es/bigDM/inst/csv/data.csv"
##data <- read.csv(url)
data <- read.csv("data.csv")
load("Rs")
g <- inla.read.graph(Rs)


if (TRUE) {
    ##INLA:::inla.my.update()
    library(Matrix)
    library(sTiles)
    inla.setOption(smtp = "stiles")
}

formula <- O ~ f(ID.area, model = "bym2", graph = g, constr = TRUE)
load("data.INLA")

tref <- Sys.time()
rr <- inla(formula, data = data.INLA,
           family = "poisson", E = E,
           safe = F, verbose = !T, debug = !TRUE)
print(Sys.time() - tref)
