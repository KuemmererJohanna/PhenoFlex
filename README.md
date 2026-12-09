# PhenoFlex application for Golden Delicious data at Laimburg
This project applies the PhenoFlex model to phenological data of Golden Delicious together with temperature data at the location Laimburg, Italy. It has been made for a Bachelor thesis and uses the PhenoFlex model proposed by Eike Ludeling et.al in 2021. 

The aim is not only the application of the Model for past years, but the forecast of reliable temperature data for the current year to actually predict future bloom dates.Moreover, by using the latest knowledge about the phenology of fruit trees, the phenological states between bud burst and beginning of harvest are predicted by using the Growing Degree Hours(GDH).

The publicly available temperature and phenological data of the Research Center Laimburg can be retrieved by an API and the forecast can therefore be updated automatically. The provided code is extended and adapted by different locations as well as variaties. 

## Description
The repository contains a workflow to update the database temperature data with the latest measurements through an API. With the available temperature data, the prediction of apple states is made. One approach aims to predict Bud Break and to predict further phenological stages with the Growing Degree Hours. The other approach predicts Full Bloom directly, which is supposed to be more precise. 
An temperature diagram is displaying, the measured daily min and max values. Then a 6 days local weather forcast is added, followed by an forcast made by an historical average. With temperature percentiles the forcast can be adapted manually. So, the underlying confidence interval can be manually chosen. 

1. Website: Use the forecast of the website [[websiteLinkEinfügen](https://jkmmerer-phenoflex.share.connect.posit.cloud/)] 

## Getting Started

### Dependencies
I've run the project on the 
- R version 4.5.2 by using a 
- Windows 11 operating system
- SQLight 
- Shiny
- Connected Cloud

The following libraries and packages are used inside the project:
- * [awesome-readme](https://github.com/matiassingers/awesome-readme)


### Executing program

* How to run the program
* Step-by-step bullets
```
code blocks for commands
```

## Help
So far, no common issues have been discovered. In case you run into issues contact me via mail: johannakuemmerer7@gmail.com


## Authors
Johanna Kümmerer, as part of the Bachelor thesis at the Free University of Bolzano

## Version History
* 0.1
    * Initial Release

## License

This project is licensed under the [GPL-3] License - see the LICENSE.md file for details

## Acknowledgments
Inspiration, code snippets, etc.
* [Fitting_Procedure](https://github.com/EduardoFernandezC/phenoflex_exp_data/tree/main/code)
* [Usage_PhenoFlex](https://hortibonn.github.io/Tree-Phenology/index.html)
* [Meteo_Laimburg](https://meteo.laimburg.it/)
* [API_weather](https://data.civis.bz.it/de/dataset/misure-meteo-e-idrografiche)
* [API_localForecast](https://data.civis.bz.it/de/dataset/southtyrolean-weatherservice-weatherdistricts)
