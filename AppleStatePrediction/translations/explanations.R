# this file contains all explanations of information buttons of the website
# all information details are given trilingual in german, english and italian
# for each information button, title, tooltip, paragraphs and close are given

explanations <- list(
  
  general = list(
    
    de = list(
      title = "Prognoseinformationen",
      tooltip = "Informationen zur aktuellen Prognose",
      paragraphs = c(
        "Die Überschrift zeigt, für welche Apfelsorte und welchen Standort die aktuelle Prognose erstellt wird. Beides kann in den Einstellungen geändert werden.",
        "Für die Prognose werden öffentlich verfügbare Temperaturdaten und das Modell PhenoFlex verwendet. Weitere Informationen finden Sie unter https://github.com/KuemmererJohanna/PhenoFlex.",
        "Alle Diagramme und Einstellungen sind miteinander verknüpft. Änderungen an dden Prognoseintervallen oder am Referenztag wirken sich daher automatisch auf alle Anzeigen aus."
      ),
      close = "Schließen"
    ),
    
    it = list(
      title = "Informazioni sulla previsione",
      tooltip = "Informazioni sulla previsione attuale",
      paragraphs = c(
        "Il titolo indica per quale varietà di mela e per quale località viene elaborata la previsione attuale. Entrambi possono essere modificati nelle impostazioni.",
        "Per elaborare la previsione vengono utilizzati dati di temperatura disponibili pubblicamente e il modello PhenoFlex. Per ulteriori informazioni, consultare https://github.com/KuemmererJohanna/PhenoFlex.",
        "Tutti i grafici e le impostazioni sono collegati tra loro. Le modifiche agli intervalli di previsione o alla data di riferimento si riflettono automaticamente su tutte le visualizzazioni."
      ),
      close = "Chiudi"
    ),
    
    en = list(
      title = "Forecast information",
      tooltip = "Information about the current forecast",
      paragraphs = c(
        "The heading indicates which apple variety and location the current forecast refers to. Both can be changed in the settings.",
        "The forecast is based on publicly available temperature data and the PhenoFlex model. For more information, visit https://github.com/KuemmererJohanna/PhenoFlex.",
        "All charts and settings are interconnected. Changes to the forecast intervals or the reference date therefore automatically affect all displays."
      ),
      close = "Close"
    )
  ),
    
  settings = list(
    
    de = list(
      title = "Einstellungen",
      tooltip = "Einstellung von Apfelsorte und Standort",
      paragraphs = c(
        "Hier können Sie zwischen den Apfelsorten Golden Delicious und Cripps Pink wählen.",
        "Außerdem stehen Ihnen zwölf verschiedene Temperaturmessstationen in Südtirol zur Auswahl.",
        "Das PhenoFlex-Modell wurde mit Temperaturdaten vom Standort Laimburg trainiert. Auch die historischen Temperaturdaten, die für die Prognose verwendet werden, stammen immer von diesem Standort.",
        "An den ausgewählten Standort angepasst werden lediglich die aktuell gemessenen Temperaturen und der 6-Tage-Wetterbericht."
      ),
      close = "Schließen"
    ),
    
    it = list(
      title = "Impostazioni",
      tooltip = "Selezione della varietà di mela e della località",
      paragraphs = c(
        "Qui è possibile scegliere tra le varietà di mela Golden Delicious e Cripps Pink.",
        "Sono inoltre disponibili dodici diverse stazioni di rilevamento della temperatura in Alto Adige.",
        "Il modello PhenoFlex è stato addestrato utilizzando i dati di temperatura della località di Laimburg. Anche i dati storici di temperatura utilizzati per la previsione provengono sempre da questa località.",
        "Solo le temperature misurate attualmente e le previsioni meteorologiche per i prossimi sei giorni vengono adattate alla località selezionata."
      ),
      close = "Chiudi"
    ),
    
    en = list(
      title = "Settings",
      tooltip = "Selection of apple variety and location",
      paragraphs = c(
        "Here you can choose between the Golden Delicious and Cripps Pink apple varieties.",
        "You can also choose from twelve different temperature measurement stations in South Tyrol.",
        "The PhenoFlex model was trained using temperature data from the Laimburg site. The historical temperature data used for the forecast also always come from this location.",
        "Only the currently measured temperatures and the 6-day weather forecast are adjusted to the selected location."
      ),
      close = "Close"
    ) 
  ),
  
  dataselecter = list(
    
    de = list(
      title = "Prognoseinformationen",
      tooltip = "Informationen zur aktuellen Prognose",
      paragraphs = c(
        "Um nachzuvollziehen, wie sich die Prognose in der Vergangenheit entwickelt hat, können Sie ein früheres Datum auswählen. Dadurch wird festgelegt, bis zu welchem Datum gemessene Temperaturdaten für die Prognose berücksichtigt werden. Der Prognosestichtag zeigt an, bis zu welchem Datum tatsächlich Messdaten verfügbar sind.", 
        "Liegt der Prognosestichtag trotz der Auswahl des heutigen Datums in der Vergangenheit, können Sie die Aktualisierung über die Refresh-Taste auslösen."
      ),
      close = "Schließen"
    ),
    
    it = list(
      title = "Informazioni sulla previsione",
      tooltip = "Informazioni sulla previsione attuale",
      paragraphs = c(
        "Per verificare come si è evoluta la previsione nel passato, è possibile selezionare una data precedente. In questo modo si stabilisce fino a quale data vengono considerati i dati di temperatura misurati per elaborare la previsione. La data di riferimento della previsione indica fino a quale data sono effettivamente disponibili i dati misurati.",
        "Se la data di riferimento della previsione è ancora nel passato, nonostante sia stata selezionata la data odierna, è possibile aggiornare i dati premendo il pulsante di aggiornamento."
      ),
      close = "Chiudi"
    ),
    
    en = list(
      title = "Forecast information",
      tooltip = "Information about the current forecast",
      paragraphs = c(
        "To see how the forecast developed in the past, you can select an earlier date. This determines up to which date measured temperature data are taken into account for the forecast. The forecast reference date indicates the latest date for which measured data are actually available.",
        "If the forecast reference date is still in the past even though today's date is selected, you can refresh the data by clicking the refresh button."
      ),
      close = "Close"
    )
  ),
  
  phenological_stages = list(
    
    de = list(
      title = "Phänologische Stadien",
      tooltip = "Informationen zur Phänologieprognose",
      paragraphs = c(
        "Das Diagramm zeigt die vorhergesagten Zeitpunkte verschiedener phänologischer Entwicklungsstadien des Apfels.", 
        "Der Zeitpunkt des Knospenaufbruchs wird mit dem PhenoFlex-Modell berechnet. Alle weiteren Entwicklungsstadien werden darauf aufbauend mithilfe der Growing Degree Hours (GDH) vorhergesagt.", 
        "Für die Prognose werden zwei Szenarien berechnet: eine frühe und eine späte Entwicklung. Diese basieren auf den ausgewählten Perzentilen der Temperaturverläufe. Der durchschnittliche Zeitpunkt für jedes Entwicklungsstadium liegt zwischen diesen beiden Prognosen."
        ),
      close = "Schließen"
    ),
    
    it = list(
      title = "Stadi fenologici",
      tooltip = "Informazioni sulla previsione fenologica",
      paragraphs = c(
        "Il diagramma mostra le date previste dei diversi stadi di sviluppo fenologico del melo.",
        "La data di apertura delle gemme viene calcolata utilizzando il modello PhenoFlex. Tutti gli stadi di sviluppo successivi vengono previsti a partire da questa data, utilizzando le Growing Degree Hours (GDH).",
        "Per la previsione vengono calcolati due scenari: uno di sviluppo precoce e uno di sviluppo tardivo. Questi si basano sui percentili selezionati degli andamenti della temperatura. La data media prevista per ciascuno stadio fenologico si colloca tra queste due previsioni."
      ),
      close = "Chiudi"
    ),
    
    en = list(
      title = "Phenological stages",
      tooltip = "Information about the phenological forecast",
      paragraphs = c(
        "The chart shows the predicted dates of the different phenological development stages of the apple tree.",
        "The date of bud burst is calculated using the PhenoFlex model. All subsequent development stages are predicted based on this date using Growing Degree Hours (GDH).",
        "Two scenarios are calculated for the forecast: an early and a late development scenario. These are based on the selected percentiles of the temperature profiles. The average predicted date for each phenological stage lies between these two forecasts."
      ),
      close = "Close"
    )
  ),
  
  full_bloom = list(
    de = list(
      title = "Vollblütenprognose",
      tooltip = "Informationen zur Vollblütenprognose",
      paragraphs = c(
        "Das PhenoFlex Modell eignet sich besonders gut zur Vorhersage der Vollblüte von Obstbäumen. Es wurde gezielt für diesen Zweck trainiert. Die Vollblütenprognose wird unabhängig von den Vorhersagen der anderen phänologischen Entwicklungsstadien berechnet. Dadurch ist tendenziell eine genauere Vorhersage der Vollblüte möglich.",
        "Für die Prognose werden die Temperaturverläufe aus dem Temperaturdiagramm verwendet. Dabei werden zwei Vorhersagen berechnet: eine für das niedrige und eine für das hohe Vorhersageperzentil. Daraus ergibt sich ein Konfidenzintervall, das den Zeitraum angibt, in dem die Vollblüte voraussichtlich stattfinden wird. "
      ),
      close = "Schließen"
    ),
    
    it = list(
      title = "Previsione della piena fioritura",
      tooltip = "Informazioni sulla previsione della piena fioritura",
      paragraphs = c(
        "Il modello PhenoFlex è particolarmente adatto a prevedere la piena fioritura degli alberi da frutto. È stato addestrato appositamente a questo scopo. La previsione della piena fioritura viene calcolata indipendentemente dalle previsioni degli altri stadi di sviluppo fenologico. Ciò consente potenzialmente di ottenere una previsione più precisa della piena fioritura.",
        "Per la previsione vengono utilizzati gli andamenti della temperatura mostrati nel diagramma delle temperature. Vengono calcolate due previsioni: una basata sul percentile di previsione più basso e una su quello più alto. Da queste si ricava un intervallo di previsione che indica il periodo in cui si prevede che avvenga la piena fioritura."
      ),
      close = "Chiudi"
    ),
    
    en = list(
      title = "Full bloom forecast",
      tooltip = "Information about the full bloom forecast",
      paragraphs = c(
        "The PhenoFlex model is particularly well suited to predicting the full bloom of fruit trees. It was specifically trained for this purpose. The full bloom forecast is calculated independently of the forecasts for the other phenological development stages. This can potentially result in a more accurate prediction of full bloom.",
        "The temperature profiles shown in the temperature chart are used for the forecast. Two forecasts are calculated: one based on the lower forecast percentile and one based on the upper forecast percentile. These define a prediction interval indicating the period during which full bloom is expected to occur."
      ),
      close = "Close"
    )
  ),
  
  temperature_plot = list(
    
    de = list(
      title = "Temperaturdiagramm",
      tooltip = "Informationen zum Temperaturdiagramm",
      paragraphs = c(
        "Das Temperaturdiagramm zeigt die täglich gemessenen Minimal- und Maximaltemperaturen sowie deren Entwicklung und Prognose.",
        "1. Gemessene Temperaturen: Zeigt die tatsächlich gemesssenen Minimal- und Maximaltemperaturen bis zum heutigen Tag. ",
        "2. Lokale Wetterprognose: Zeigt die Temperaturvorhersage für die kommenden sechs Tage auf Basis des Südtiroler Wetterberichts (sofern verfügbar).",
        "3. Historische Temperaturprognose: Zeigt eine Prognose der Minimal- und Maximaltemperaturen auf Basis aller verfügbaren historischen Messdaaten. Dabei werden zwei ausgewählte Perzentile verwendet, um die mögliche Temperaturspanne darzustellen. "
      ),
      close = "Schließen"
    ),
    
    it = list(
      title = "Grafico delle temperature",
      tooltip = "Informazioni sul grafico delle temperature",
      paragraphs = c(
        "Il grafico delle temperature mostra le temperature minime e massime misurate ogni giorno, il loro andamento e le relative previsioni.",
        "1. Temperature misurate: mostra le temperature minime e massime effettivamente rilevate fino alla data odierna.",
        "2. Previsioni meteorologiche locali: mostra le temperature previste per i sei giorni successivi, sulla base del bollettino meteorologico dell'Alto Adige (se disponibile).",
        "3. Previsione basata sui dati storici: mostra una previsione delle temperature minime e massime basata su tutti i dati storici disponibili. Vengono utilizzati due percentili selezionati per rappresentare il possibile intervallo di temperature."
      ),
      close = "Chiudi"
    ),
    
    en = list(
      title = "Temperature chart",
      tooltip = "Information about the temperature chart",
      paragraphs = c(
        "The temperature chart shows the daily measured minimum and maximum temperatures, their development over time and the corresponding forecasts.",
        "1. Measured temperatures: Shows the actual minimum and maximum temperatures recorded up to the current day.",
        "2. Local weather forecast: Shows the forecast temperatures for the next six days, based on the South Tyrol weather report (if available).",
        "3. Historical temperature forecast: Shows a forecast of minimum and maximum temperatures based on all available historical measurements. Two selected percentiles are used to represent the possible temperature range."
      ),
      close = "Close"
    )
  ),
  
  percentiles = list(
    
    de = list(
      title = "Vorhersageintervall",
      tooltip = "Informationen zum Vorhersageintervall",
      paragraphs = c(
        "Für die Temperaturvorhersage werden alle verfügbaren historischen Temperaturdaten herangezogen. Mit dem Schieberegler können Sie festlegen, welche Perzentile der historischen Tagestemperaturen für die Prognose verwendet werden.", 
        "Wie funktioniert beispielsweise ein Vorhersageintervall von 25 bis 75?", 
        "25. Perzentil: Es werden Temperaturen berücksichtigt, die höher sind als 25 % und niedriger als 75 % der historischen Tageswerte.", 
        "75. Perzentil: Es werden Temperaturen berücksichtigt, die höher sind als 75 % und niedriger als 25 % der historischen Tageswerte.", 
        "Ein Vorhersageintervall von 25 bis 75 umfasst die mittleren 50 % der historischen Temperaturwerte. Die tatsächliche Temperatur liegt somit unter der Annahme, dass die historischen Daten repräsentativ für die zukünftige Entwicklung sind, mit einer Wahrscheinlichkeit von etwa 50 % innerhalb dieses Intervalls.", 
        "Wichtig: Auch ein Vorhersageintervall von 0 bis 100 garantiert keine korrekte Vorhersage der phänologischen Entwicklungsstadien. Prognosefehler und außergewöhnliche Wetterverläufe können weiterhin zu Abweichungen führen." 
      ),
      close = "Schließen"
    ), 
    
    it = list(
      title = "Intervallo di previsione",
      tooltip = "Informazioni sull'intervallo di previsione",
      paragraphs = c(
        "Per la previsione delle temperature vengono utilizzati tutti i dati storici disponibili. Con il cursore è possibile selezionare i percentili delle temperature giornaliere storiche da utilizzare per la previsione.",
        "Come funziona, ad esempio, un intervallo di previsione dal 25° al 75° percentile?",
        "25° percentile: vengono considerate le temperature superiori al 25% e inferiori al 75% dei valori giornalieri storici.",
        "75° percentile: vengono considerate le temperature superiori al 75% e inferiori al 25% dei valori giornalieri storici.",
        "Un intervallo di previsione dal 25° al 75° percentile comprende il 50% centrale dei valori storici di temperatura. Supponendo che i dati storici siano rappresentativi dell'andamento futuro, la temperatura effettiva ha circa il 50% di probabilità di rientrare in questo intervallo.",
        "Importante: anche un intervallo di previsione dallo 0° al 100° percentile non garantisce una previsione corretta degli stadi di sviluppo fenologico. Gli errori di previsione e gli andamenti meteorologici eccezionali possono comunque causare delle discrepanze."
      ),
      close = "Chiudi"
    ),
    
    en = list(
      title = "Prediction interval",
      tooltip = "Information about the prediction interval",
      paragraphs = c(
        "All available historical temperature data are used to generate the temperature forecast. The slider allows you to select which percentiles of the historical daily temperatures are used for the forecast.",
        "How does a prediction interval from the 25th to the 75th percentile work, for example?",
        "25th percentile: Temperatures are considered that are higher than 25% and lower than 75% of the historical daily values.",
        "75th percentile: Temperatures are considered that are higher than 75% and lower than 25% of the historical daily values.",
        "A prediction interval from the 25th to the 75th percentile covers the middle 50% of historical temperature values. Assuming that the historical data are representative of future conditions, the actual temperature has approximately a 50% probability of falling within this interval.",
        "Important: Even a prediction interval from the 0th to the 100th percentile does not guarantee an accurate forecast of the phenological development stages. Forecast errors and unusual weather patterns can still lead to deviations."
      ),
      close = "Close"
    ) 
  )
)
