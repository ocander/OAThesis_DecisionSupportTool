# A decision support tool based on GIS Multi-Criteria Evaluation principles
This is the R Shiny web app and code for the version of the decision support tool presented in my PhD Thesis, printed December 2026, titled "To Drain, rewet or leave-alone: Ecological consequences of drainage and decision support for management of forest ditches in Sweden".

It is pre-loaded with the dataset used in the case study that was focused on the Krycklan catchment in Northern Sweden.
However, if the input files are altered, this tool can be applied to not just Krycklan, and can assist in applying GIS-MCE to not just ditches (see further below).

## To run the tool
* Download the repository to your own system.
* Open the app.R file
* Press "Run App", where "run" normally is in R studio (upper right)
* Missing dependent R packages may need to be manually downloaded (this has yet to be checked)

## To change the input data (shapefiles)
Note: the code is set-up to accept shapefiles, where the input dataset is a shapefile with numeric attribute columns.

* In the "R" folder, open objects.R
* To change the input dataset, alter the path for "data_shp" to the desired polyline shapefile
* For the display map,
  * to change the area-of-interest border (currently the Krycklan catchment), alter the path for "Krycklan_bounds" to the desired polygon shapefile
  * to change the background channels/ditches, alter the path for "Krycklan_channels" to the desired polyline shapefile
 
## To use other types of shapefiles
Note: this has not yet been tested, but should work as such:

* In the "R" folder, open pt4Map_server.R
* Lines 92-94 reference the type of input shapefiles from the objects.R file mentioned above. 
  * 92 is for the area-of-interest border, currently the Krycklan catchment polygon
  * 93 is for the background channels/ditches, currently the Krycklan channel network polylines
  * 94 is for the input dataset, currently the case-study ditch segment dataset of polylines
* These must match the new shapefile type. For example, if changing the input dataset shapefile from polylines to polygons, alter line 94 from "addPolylines" to "addPolygons"
