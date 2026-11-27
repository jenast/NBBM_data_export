Data export from the Norwegian Bumblebee and Butterfly Monitoring
program
================
Jens Åström
27 November, 2026

**With data formatting for the European Butterfly Monitoring Scheme**

**Verified to work with the 2026 published version of the data
(exporting data from 2009 - 2026 to the eBMS format). This data version
introduces storing the environmental variables in the extended
Measurements or Facts extension, as well as providing a species
tick-list (taxonomic scope) of the survey through the Humboldt extention
for ecological inventories. Essential output files are unaltered.**

``` r
suppressPackageStartupMessages({
require(tidyverse)
require(NinaR)  
require(DBI)
require(RPostgres)
require(sf)
require(maps)
require(tidyjson)
require(xml2)
})
```

    ## Error: package or namespace load failed for 'tidyjson':
    ##  object 'at_depth' is not exported by 'namespace:purrr'

# Introduction

This script downloads observation records from the Norwegian national
bumblebee and butterfly monitoring program, and arranges the data to
suit the formatting needs of the European Butterfly Monitoring Scheme
(BMS). The data is stored within GBIF, and the first section shows how
to download the data from there. The rest of the script deals with
rearranging the data, from the GBIF format to the BMS format. Portions
of the script can be used as an example for projects with other data
formatting preferences. The data is freely available, given that you
site the source appropriately. See “Citation and meta-data” below.

## Data structure

The data has a hierarchical nature, where we have 1) observations of the
individual counts of each bumblebee and butterfly species within a 50
meter transect, 2) several such transects within each survey square (20
transects that of in total 1000m), and 3) several visits to each survey
square throughout the years (typically 3 visits each year). The data
contains a lot of individual counts of zero, as we include also
zero-records of all the species found earlier in the project, plus
potential additional species that think could have been recorded. The
list of species might expand in the future as new species are recorded.

The hierarchical structure is handled within the GBIF structure through
the Darwin Event Core-standard. Here, the observation records of species
are located in an “occurrence”-table, which is linked to an
“event”-table. Within the event table, there can be multiple levels of
“parent-events”. In our case, the 50 meter transect walks represent the
base-level event. The centroid of the transects are used as the point
geometry for the individual observations (latitude, longitude), although
the observations could have been performed along the whole 50 m
transect. The linestring-geometry of the whole 50m section is also
included as a “footprintWKT” for each event. These events are linked to
a parent-event that represents the whole visit to the entire survey
square, thus containing 20 such transect walks. By this design of GBIF,
you can have an arbitrary number of parent events (hierarchical levels)
within the same table, instead of normalizing the data across several
tables. The downside is that you need to keep track of the eventID’s and
the parentEventID’s to recreate the original data structure.

# Finding the raw data and how to cite it

The dataset can be found at <http://gbif.org> by searching for
“Bumblebees and butterflies in Norway”. This will take you to the
webpage of the dataset:
<https://www.gbif.org/dataset/aea17af8-5578-4b04-b5d3-7adf0c5a1e60> Here
you can access the meta-data of the dataset. This data is freely
available, but please cite the source. The citation is visible at the
dataset’s webpage at GBIF. The citation can be fetched programmatically
this way.

``` r
datasetID <- "aea17af8-5578-4b04-b5d3-7adf0c5a1e60" ##From the webpage URL
# Suggested citation: Take the citation as from downloaded from GBIF website, replace "via GBIF.org" by endpoint url. 
tmp <- tempfile()
download.file(paste0("http://api.gbif.org/v1/dataset/",datasetID,"/document"),tmp) # get medatadata from gbif api
meta <- read_xml(tmp) %>% as_list() # create list from xml schema
gbif_citation <- meta$eml$additionalMetadata$metadata$gbif$citation[[1]] # extract citation
```

The citation to use is then:

- Gohli J, Åström J (2026). Bumblebees and butterflies in Norway.
  Version 1.13. Norwegian Institute for Nature Research. Sampling event
  dataset <https://doi.org/10.15468/mpsa4g> accessed via GBIF.org on
  2026-11-27.

# Fetching the raw-data from GBIF

We need an “endpoint_url” to retrieve the actual data set. This is found
at the bottom of the webpage for the dataset. This can also be found
programatically as shown here.

``` r
datasetURL <-  paste0("http://api.gbif.org/v1/dataset/",datasetID,"/endpoint")
dataset <- RJSONIO::fromJSON(datasetURL)
endpoint_url <- dataset[[1]]$url # extracting URL from API call result
```

The endpoint for our dataset looks like this: (Also visible on the
webpage for the dataset)

- <https://ipt.nina.no/archive.do?r=butterflies_bumblebees2020>

With the endpoint, we can download the data in a zipped format.

``` r
# Download from dwc-a from IPT  putting into data folder
system("mkdir -p GBIF_data")
download.file(endpoint_url, destfile="GBIF_data/gbif_download.zip", mode="wb")
```

We unzip it in the same folder.

``` r
unzip("GBIF_data/gbif_download.zip",
      exdir = "GBIF_data")
```

## Read in the raw GBIF files

The data is a simple tab delimited text file. I use `read_delim` here,
which unfortunately parses some columns incorrectly, probably since the
file starts with lots of null values. So here we specify the data types
manually.

``` r
eventRaw <- read_delim("GBIF_data/event.txt", 
                       delim = "\t",
                       locale = locale(encoding = "UTF-8"),
                       col_types = cols(id = col_character(),
 # type = col_character(), #doesn't contain column 'type' anymore
  modified = col_datetime(format = ""),
  ownerInstitutionCode = col_character(),
  dynamicProperties = col_character(),
  eventID = col_character(),
  parentEventID = col_character(),
  samplingProtocol = col_character(),
  sampleSizeValue = col_double(),
  sampleSizeUnit = col_character(),
  eventDate = col_datetime(format = ""),
  eventTime = col_character(),
  eventRemarks = col_character(),
  locationID = col_character(),
  country = col_character(),
  countryCode = col_character(),
  stateProvince = col_character(),
  municipality = col_character(),
  locality = col_character(),
  locationRemarks = col_character(),
  decimalLatitude = col_double(),
  decimalLongitude = col_double(),
  geodeticDatum = col_character(),
  coordinateUncertaintyInMeters = col_double(),
  footprintWKT = col_character(),
  footprintSRS = col_character()
))
```

The occurrence data reads in easier.

``` r
occurrenceRaw <- read_delim("GBIF_data/occurrence.txt", 
                       delim = "\t",
                       locale = locale(encoding = "UTF-8")
                       )
```

    ## Rows: 50199 Columns: 19
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: "\t"
    ## chr  (16): id, basisOfRecord, occurrenceID, lifeStage, occurrenceStatus, eve...
    ## dbl   (1): individualCount
    ## lgl   (1): sex
    ## dttm  (1): modified
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

## A note on terminology

The terminology of the BMS differ from the original dataset in an
important way. In the BMS format, the 20 50 meter transects within the
same 1.5x1.5km survey square are combined, and is referred to as one
“transect”. The original 50 meter transects are referred to as
“sections” within each transect. From here on, we will use the BMS
nomenclature.

# Extracting the data from the GBIF raw format

We have to split the event data into section events (with parent ID),
and transect events (without parent ID’s). This is because GBIF combines
all hierarchical events into one table. If we would have more
hierarchical levels, this would have been more convoluted.

``` r
transectEventRaw <- eventRaw %>% 
  filter(is.na(parentEventID))

sectionEventRaw <- eventRaw %>% 
  filter(!is.na(parentEventID))
```

## Subset the butterflies

The original data also contains bumblebees, but the BMS only wants
butterflies, so we subset the data. This is of course optional. This
subset could also have been performed at a later stage, but it is more
efficient to do it at this stage.

``` r
lepiRaw <- occurrenceRaw %>% 
  filter(order == "Lepidoptera") %>% 
  collect()

lepiRaw
```

    ## # A tibble: 23,032 × 19
    ##    id       modified            basisOfRecord occurrenceID individualCount sex  
    ##    <chr>    <dttm>              <chr>         <chr>                  <dbl> <lgl>
    ##  1 21c3285… 2024-11-20 14:27:17 HumanObserva… b37afe84-c5…               1 NA   
    ##  2 a67e8aa… 2024-11-20 14:27:17 HumanObserva… 01ed6e5b-4e…               2 NA   
    ##  3 9816e96… 2024-11-20 14:27:17 HumanObserva… 68d07216-fc…               1 NA   
    ##  4 0b21a66… 2024-11-20 14:27:17 HumanObserva… 9b3dd6e9-20…               2 NA   
    ##  5 2cd2958… 2024-11-21 14:33:46 HumanObserva… 902a7c67-cd…               1 NA   
    ##  6 eb2e5ae… 2024-11-20 14:27:17 HumanObserva… 6f1855c2-10…               1 NA   
    ##  7 cfcb27b… 2024-11-20 14:27:17 HumanObserva… 0a8b41f5-61…               8 NA   
    ##  8 fe9a43d… 2024-11-20 14:27:17 HumanObserva… 967f52d5-6a…               5 NA   
    ##  9 f639a1b… 2024-11-20 14:27:17 HumanObserva… 6d37340d-9c…               1 NA   
    ## 10 a319705… 2024-11-20 14:27:17 HumanObserva… 6c570966-c4…               1 NA   
    ## # ℹ 23,022 more rows
    ## # ℹ 13 more variables: lifeStage <chr>, occurrenceStatus <chr>, eventID <chr>,
    ## #   taxonID <chr>, scientificName <chr>, kingdom <chr>, phylum <chr>,
    ## #   class <chr>, order <chr>, family <chr>, genus <chr>, specificEpithet <chr>,
    ## #   vernacularName <chr>

## Extract the data that didn’t fit into the GBIF standard

We have additional information that don’t fit into the GBIF data format.
In previous data versions, these were bundled together in to a
JSON-string in a GBIF column named “dynamicProperties”. Now they are
included more robustly throught the extended Measurements or Facts
extention (eMoF). This comes in a separate file in the data download

``` r
eMoF_raw <- read_delim("./GBIF_data/extendedmeasurementorfact.txt",
                       delim = "\t",
                       locale = locale(encoding = "UTF-8"))
```

    ## Rows: 276945 Columns: 9
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: "\t"
    ## chr (9): id, measurementID, measurementType, measurementTypeID, measurementV...
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
eMoF_raw
```

    ## # A tibble: 276,945 × 9
    ##    id           measurementID measurementType measurementTypeID measurementValue
    ##    <chr>        <chr>         <chr>           <chr>             <chr>           
    ##  1 00004674-02… 00004674-02c… cloud_area_fra… http://vocab.ner… 50              
    ##  2 00004674-02… 00004674-02c… air_temperature http://vocab.ner… 17.5            
    ##  3 00004674-02… 00004674-02c… flower_cover    <NA>              1               
    ##  4 00004674-02… 00004674-02c… observer_UUID   <NA>              f35304ca-96ed-4…
    ##  5 00004674-02… 00004674-02c… habitat_type    <NA>              Forest          
    ##  6 00007c99-25… 00007c99-259… habitat_type    <NA>              Forest          
    ##  7 00007c99-25… 00007c99-259… observer_UUID   <NA>              9b98f4cf-9e65-4…
    ##  8 00007c99-25… 00007c99-259… cloud_area_fra… http://vocab.ner… 10              
    ##  9 00007c99-25… 00007c99-259… flower_cover    <NA>              1               
    ## 10 00007c99-25… 00007c99-259… air_temperature http://vocab.ner… 18              
    ## # ℹ 276,935 more rows
    ## # ℹ 4 more variables: measurementUnit <chr>, measurementUnitID <chr>,
    ## #   measurementMethod <chr>, measurementRemarks <chr>

Here, the “id” column refers to the “eventID” column in the events
table. But first we need to make this long column into a wider format,
to get the different types of measurements their own column. We will
skip the additional metadata and just go use the values, following the
naming convention from earlier version of this script.

``` r
eMoF_wider <- eMoF_raw |> 
  select(id,
         measurementType,
         measurementValue) |> 
  pivot_wider(id_cols = id,
              names_from = measurementType,
              values_from= measurementValue) |> 
  select(id,
         observerID = observer_UUID,
         habitatType = habitat_type,
         `cloudCover%` = cloud_area_fraction,
         temperatureCelsius = air_temperature,
         flowerCover0123 = flower_cover
         )
```

This can then be joined with the “sectionEvents”.

``` r
sectionEvent <- sectionEventRaw |> 
  left_join(eMoF_wider,
            by = "id")
```

The new columns contain a habitat type classification, cloud cover in %,
temperature, and a 4 level classification of the total flower cover for
each transect. A sample of the extracted data:

``` r
sectionEvent %>% 
  select(observerID,
         habitatType,
         `cloudCover%`,
         temperatureCelsius,
         flowerCover0123) %>% 
  head()
```

    ## # A tibble: 6 × 5
    ##   observerID        habitatType `cloudCover%` temperatureCelsius flowerCover0123
    ##   <chr>             <chr>       <chr>         <chr>              <chr>          
    ## 1 f35304ca-96ed-43… Forest      50            17.5               1              
    ## 2 9b98f4cf-9e65-41… Forest      10            18                 1              
    ## 3 ef323094-1f26-48… Grassland   0             27                 1              
    ## 4 56239ba0-9c93-40… Grassland   50            18                 1              
    ## 5 812b2ba2-5065-42… Grassland   0             24                 0              
    ## 6 268f004a-9848-4f… Forest      20            17                 1

## Split the event times into start and end times

The GBIF format has a single column for event time, where we have stored
both the start and the end times. These need to be split into separate
columns. First the “section” times, i.e. the survey times for each 50m
section, which range between 2 minutes and 30 minutes depending on the
number of individuals handled. Note that the effective search time
should be the same, irrespective of the handling time for
identification, since the observers are instructed to walk at a set pace
along the transects and stop when handling an individual.

``` r
sectionEvent <- sectionEvent %>% 
    separate(eventTime, 
           c("start_time", "end_time"), 
           sep = "/") %>% 
  mutate(start_time = as.POSIXct(start_time),
         end_time = as.POSIXct(end_time))


sectionEvent %>% 
  select(start_time,
         end_time)
```

    ## # A tibble: 55,389 × 2
    ##    start_time          end_time           
    ##    <dttm>              <dttm>             
    ##  1 2016-06-28 15:12:00 2016-06-28 15:18:00
    ##  2 2011-05-10 11:49:00 2011-05-10 11:52:00
    ##  3 2021-06-02 16:26:00 2021-06-02 16:28:00
    ##  4 2026-07-12 17:35:00 2026-07-12 17:37:00
    ##  5 2025-06-14 15:11:00 2025-06-14 15:12:00
    ##  6 2026-08-04 15:14:00 2026-08-04 15:18:00
    ##  7 2018-06-23 15:12:00 2018-06-23 15:18:00
    ##  8 2009-06-23 15:53:00 2009-06-23 15:57:00
    ##  9 2025-08-16 10:24:00 2025-08-16 10:26:00
    ## 10 2012-07-27 14:54:00 2012-07-27 14:59:00
    ## # ℹ 55,379 more rows

We split the times for the parent events the same way (“transects” in
BMS lingo). Surveying an entire “transect” of 1000m can take anywhere
between 20 minutes and several hours, depending on the amount of
individuals handled, and potential weather breaks. Note that we need to
collect the data from the database and not use lazy queries for many
operations. Also, later joins between lazy queries and tibbles doesn’t
seem to work so we need to collect everything before joining.

``` r
transectEvent <- transectEventRaw %>% 
    collect() %>% 
      separate(eventTime, 
           c("start_time", "end_time"), 
           sep = "/") %>% 
  mutate(start_time = as.POSIXct(start_time),
         end_time = as.POSIXct(end_time)) 

transectEvent %>% 
  select(start_time,
         end_time)
```

    ## # A tibble: 2,805 × 2
    ##    start_time          end_time           
    ##    <dttm>              <dttm>             
    ##  1 2025-08-18 12:47:59 2025-08-18 13:58:00
    ##  2 2011-06-30 14:55:00 2011-06-30 16:14:00
    ##  3 2026-08-21 12:00:00 2026-08-21 13:45:00
    ##  4 2013-07-20 12:15:00 2013-07-20 13:20:00
    ##  5 2016-06-09 13:00:00 2016-06-09 17:30:00
    ##  6 2021-05-17 12:45:00 2021-05-17 14:51:00
    ##  7 2011-08-03 13:10:00 2011-08-03 14:30:00
    ##  8 2014-05-22 12:30:00 2014-05-22 14:30:00
    ##  9 2024-08-03 10:40:00 2024-08-03 11:15:00
    ## 10 2021-06-02 14:30:00 2021-06-02 15:12:00
    ## # ℹ 2,795 more rows

## Join the tables

We can now join the occurrence, section_event, and transect_event tables
into a single large table. This could be a suitable endpoint for other
uses, that don’t need to split up the data into the tables used by the
BMS. Just note that this join contains a lot of columns.

``` r
occTrans <- lepiRaw %>%
  left_join(sectionEvent, 
             by = c("eventID" = "eventID"),
             suffix = c(".occurr", ".section")) %>% 
  left_join(transectEvent,
            by = c("parentEventID" = "eventID"),
            suffix = c(".section", ".transect"))
  
#occTrans %>% 
#  print(n = 1, width = Inf)
```

``` r
sectionEvent %>% 
  mutate(year = year(eventDate)) %>% 
  group_by(year) %>% 
  summarise(n())
```

    ## # A tibble: 18 × 2
    ##     year `n()`
    ##    <dbl> <int>
    ##  1  2009  1065
    ##  2  2010  1125
    ##  3  2011   940
    ##  4  2012  1980
    ##  5  2013  3040
    ##  6  2014  3108
    ##  7  2015  3020
    ##  8  2016  3060
    ##  9  2017  3120
    ## 10  2018  3100
    ## 11  2019  3007
    ## 12  2020  3110
    ## 13  2021  3100
    ## 14  2022  4199
    ## 15  2023  4219
    ## 16  2024  4213
    ## 17  2025  4961
    ## 18  2026  5022

# Further arranging of the data to the BMS format

The following section only pertains to the BMS format, but could be used
as an example for other uses, where you want to normalize the data
(split it into separate tables with unique records for each row).

## Subset the data according to time

This time around, the BMS wants all data including 2023.

``` r
occTrans <- occTrans %>% 
  filter(eventDate.section < '2024-01-01')
```

## Arrange a butterfly count data table.

Here we want the species names, amount of individuals, and enough
identifying information to link these to the transect walks.

``` r
#colnames(occTrans)

lepiCountTab <- occTrans %>% 
  select(visit_ID = parentEventID,
         transect_ID = locationID.transect,
         section_ID = locationID.section, #Note that we use unique identifiers here, not ids that are nested within transects (1, 2, 3, ..).
         date = eventDate.transect, 
         species_name = scientificName,
         count = individualCount
         ) %>% 
  arrange(visit_ID, transect_ID, section_ID, date, species_name)
```

We need to alter some species names to fit the BMS nomenclature. It
turned out to be only one species names that was slightly different.
Here are all the butterfly species in the dataset.

``` r
lepiCountTab %>% 
  select(species_name) %>% 
  distinct() %>% 
  arrange(species_name) %>% 
  print(n = Inf)
```

    ## # A tibble: 60 × 1
    ##    species_name             
    ##    <chr>                    
    ##  1 Aglais io                
    ##  2 Aglais urticae           
    ##  3 Agriades optilete        
    ##  4 Anthocharis cardamines   
    ##  5 Aphantopus hyperantus    
    ##  6 Argynnis paphia          
    ##  7 Aricia artaxerxes        
    ##  8 Boloria aquilonaris      
    ##  9 Boloria eunomia          
    ## 10 Boloria euphrosyne       
    ## 11 Boloria selene           
    ## 12 Brenthis ino             
    ## 13 Callophrys rubi          
    ## 14 Carterocephalus palaemon 
    ## 15 Carterocephalus silvicola
    ## 16 Celastrina argiolus      
    ## 17 Coenonympha arcania      
    ## 18 Coenonympha pamphilus    
    ## 19 Coenonympha tullia       
    ## 20 Colias palaeno           
    ## 21 Cupido minimus           
    ## 22 Cyaniris semiargus       
    ## 23 Erebia ligea             
    ## 24 Erynnis tages            
    ## 25 Eumedonia eumedon        
    ## 26 Fabriciana adippe        
    ## 27 Glaucopsyche alexis      
    ## 28 Gonepteryx rhamni        
    ## 29 Hesperia comma           
    ## 30 Hipparchia semele        
    ## 31 Issoria lathonia         
    ## 32 Lasiommata maera         
    ## 33 Lasiommata megera        
    ## 34 Lasiommata petropolitana 
    ## 35 Limenitis populi         
    ## 36 Lycaena hippothoe        
    ## 37 Lycaena phlaeas          
    ## 38 Lycaena virgaureae       
    ## 39 Maniola jurtina          
    ## 40 Melitaea athalia         
    ## 41 Nymphalis antiopa        
    ## 42 Ochlodes sylvanus        
    ## 43 Papilio machaon          
    ## 44 Pararge aegeria          
    ## 45 Pieris brassicae         
    ## 46 Pieris napi              
    ## 47 Pieris rapae             
    ## 48 Plebejus argus/idas      
    ## 49 Polygonia c-album        
    ## 50 Polyommatus amandus      
    ## 51 Polyommatus icarus       
    ## 52 Pontia edusa             
    ## 53 Pyrgus malvae            
    ## 54 Satyrium w-album         
    ## 55 Speyeria aglaja          
    ## 56 Thymelicus lineola       
    ## 57 Vanessa atalanta         
    ## 58 Vanessa cardui           
    ## 59 Zygaena exulans          
    ## 60 Zygaena filipendulae

``` r
lepiCountTab <- lepiCountTab %>% 
  mutate(species_name = ifelse(species_name == 'Colias croceus', 'Colias crocea', species_name))
```

The butterfly count table is now ready.

``` r
lepiCountTab
```

    ## # A tibble: 17,256 × 6
    ##    visit_ID        transect_ID section_ID date                species_name count
    ##    <chr>           <chr>       <chr>      <dttm>              <chr>        <dbl>
    ##  1 00161ef1-3471-… 20cb4183-0… 154dfcd1-… 2011-06-30 00:00:00 Lasiommata …     1
    ##  2 00161ef1-3471-… 20cb4183-0… 4921b31a-… 2011-06-30 00:00:00 Lasiommata …     1
    ##  3 00161ef1-3471-… 20cb4183-0… 8def0400-… 2011-06-30 00:00:00 Agriades op…     1
    ##  4 00161ef1-3471-… 20cb4183-0… 8def0400-… 2011-06-30 00:00:00 Argynnis pa…     1
    ##  5 00161ef1-3471-… 20cb4183-0… 8def0400-… 2011-06-30 00:00:00 Lasiommata …     1
    ##  6 00161ef1-3471-… 20cb4183-0… 8def0400-… 2011-06-30 00:00:00 Ochlodes sy…     2
    ##  7 00161ef1-3471-… 20cb4183-0… 9deaa4a8-… 2011-06-30 00:00:00 Argynnis pa…     2
    ##  8 00161ef1-3471-… 20cb4183-0… 9deaa4a8-… 2011-06-30 00:00:00 Lasiommata …     3
    ##  9 00161ef1-3471-… 20cb4183-0… 9deaa4a8-… 2011-06-30 00:00:00 Plebejus ar…     1
    ## 10 00161ef1-3471-… 20cb4183-0… aa351fa3-… 2011-06-30 00:00:00 Lasiommata …     3
    ## # ℹ 17,246 more rows

## Arrange a monitoring visit table

Here we summarize the characteristics for the individual transect walks.

In the original data, we have specific data on time, temperature, and
cloud cover for each “section”. In rare occurrences, the “transects” can
also be split over two days, so that there are two dates for a single
“transect”-visit. We therefore have information that is unique to
individual transect sections (50m) that might be worth including. This
isn’t strictly compatible with the BMS format, which expects only set of
conditions for the whole “transect”.

We have two options here. Either provide the data on the original
resolution, with unique values per section-visit, or aggregate the
values to the “transect” (square-visit) resolution. We will show a
solution for both approaches, arranging the data on the “section” level
(our 50m transects), in addition to the “transect” level, which the BMS
asks for.

First we take the section level arrangement.

``` r
monVisTabSection <-  occTrans %>% 
  mutate(wind = NA, #We don't have wind data
         completed = 1, #All recorded transects are implicitly completed
         start_time = strftime(start_time.section, format = "%H:%M:%S"), #Remove the date part of the datetimes
         end_time = strftime(end_time.section, format = "%H:%M:%S")) %>%
  select(visit_ID = parentEventID,
         recorder_id = observerID,
         transect_ID = locationID.transect,
         section = locationID.section,
         date = eventDate.section,
         start_time,
         end_time,
         temperature = temperatureCelsius,
         cloud = `cloudCover%`,
         wind,
         completed) %>% 
  distinct()
    
monVisTabSection
```

    ## # A tibble: 11,654 × 11
    ##    visit_ID       recorder_id transect_ID section date                start_time
    ##    <chr>          <chr>       <chr>       <chr>   <dttm>              <chr>     
    ##  1 1d38565e-70a6… 812b2ba2-5… e485f5da-4… a6e79a… 2021-08-22 00:00:00 14:19:00  
    ##  2 3fda05ec-f877… e14778ce-3… 35e74e81-e… 3bbcc2… 2023-05-12 00:00:00 09:40:00  
    ##  3 7af71d64-a894… ce3db7f3-8… b42e2807-9… 75c081… 2021-06-30 00:00:00 11:17:00  
    ##  4 c49a4d0c-b20c… a6495896-d… 27a24f9d-2… 21aa0e… 2017-05-26 00:00:00 16:08:00  
    ##  5 d150f63a-1be0… e67031d2-1… df94d08e-b… 6e79ab… 2009-06-29 00:00:00 14:21:00  
    ##  6 ddca2859-73ec… a939d930-1… e3756fff-2… feef5a… 2018-06-09 00:00:00 12:12:00  
    ##  7 e61cde7d-5e0c… 6a478010-e… a082628c-6… 4e4dba… 2015-07-20 00:00:00 16:00:00  
    ##  8 36287b4e-1c42… e67031d2-1… 67ebbd07-3… dba92d… 2009-07-22 00:00:00 10:33:00  
    ##  9 9b1a13dc-a176… 99c120bf-8… 7bb92922-4… 01328f… 2020-05-25 00:00:00 15:44:00  
    ## 10 b26bfbc4-1143… f7cffa74-5… e93b061a-7… a0454e… 2010-07-25 00:00:00 18:23:00  
    ## # ℹ 11,644 more rows
    ## # ℹ 5 more variables: end_time <chr>, temperature <chr>, cloud <chr>,
    ## #   wind <lgl>, completed <dbl>

Then the corresponding operation on the transect level (survey square).
We first select the columns of interest.

``` r
#Select the data of interest
monVisTabTransect <-  occTrans %>% 
  mutate(wind = NA, #We don't have wind data
         completed = 1, #All recorded transects are implicitly completed
         start_time = strftime(start_time.transect, format = "%H:%M:%S"), #Remove the date part of the datetimes
         end_time = strftime(end_time.transect, format = "%H:%M:%S")) %>%
  select(visit_ID = parentEventID,
         recorder_id = observerID,
         transect_ID = locationID.transect,
         date = eventDate.transect,
         start_time,
         end_time,
         temperature = temperatureCelsius,
         cloud = `cloudCover%`,
         wind,
         completed) %>% 
  distinct()
```

Then we aggregate the data to the transect (survey square) level.

``` r
monVisTabTransect <- monVisTabTransect %>% 
  group_by(visit_ID) %>% 
  summarise(recorder_id = min(recorder_id), #Use the first recorder, if several has divided the sections up between them
            transect_ID = min(transect_ID), #Has only one value per survey event
            date = min(date),
            start_time = min(start_time),
            end_time = max(end_time),
            temperature = mean(temperature),
            cloud = mean(cloud),
            wind = mean(wind),
            completed = mean(completed))
```

    ## Warning: There were 3618 warnings in `summarise()`.
    ## The first warning was:
    ## ℹ In argument: `temperature = mean(temperature)`.
    ## ℹ In group 1: `visit_ID = "00161ef1-3471-4aba-9b0d-b69ffcf8fdca"`.
    ## Caused by warning in `mean.default()`:
    ## ! argument is not numeric or logical: returning NA
    ## ℹ Run `dplyr::last_dplyr_warnings()` to see the 3617 remaining warnings.

``` r
monVisTabTransect
```

    ## # A tibble: 1,809 × 10
    ##    visit_ID      recorder_id transect_ID date                start_time end_time
    ##    <chr>         <chr>       <chr>       <dttm>              <chr>      <chr>   
    ##  1 00161ef1-347… 9b98f4cf-9… 20cb4183-0… 2011-06-30 00:00:00 14:55:00   16:14:00
    ##  2 005b7cff-026… fc6b9ecf-7… e0a3c18a-3… 2016-06-09 00:00:00 13:00:00   17:30:00
    ##  3 0087893a-932… e8bd886a-6… 97cf7d8b-f… 2021-05-17 00:00:00 12:45:00   14:51:00
    ##  4 008d7abe-c1b… a939d930-1… e3756fff-2… 2011-08-03 00:00:00 13:10:00   14:30:00
    ##  5 009cf41c-d4d… 6a478010-e… 911293b2-2… 2014-05-22 00:00:00 12:30:00   14:30:00
    ##  6 00c6d260-b25… ef323094-1… 33db66ae-4… 2021-06-02 00:00:00 14:30:00   15:12:00
    ##  7 00ef24d4-ca4… 99c120bf-8… 7bb92922-4… 2014-07-10 00:00:00 14:54:00   16:38:00
    ##  8 013b0437-4d4… 2b780a04-1… a2834b8c-8… 2019-06-29 00:00:00 13:30:00   14:30:00
    ##  9 013fd8ae-799… f35304ca-9… 8d59235c-8… 2023-08-05 00:00:00 08:35:00   09:50:00
    ## 10 01725b60-2f1… c2f4a043-e… 4d09c65d-8… 2023-08-02 00:00:00 07:15:00   10:40:00
    ## # ℹ 1,799 more rows
    ## # ℹ 4 more variables: temperature <dbl>, cloud <dbl>, wind <dbl>,
    ## #   completed <dbl>

## Arrange a site geographical information table

This output table contains the geographical information for the
individual survey sections, i.e. the starting points, ending points, and
the centroid for the 50m sections.

``` r
siteGeoInfo <- occTrans %>% 
  select(transect_ID = locationID.transect,
         section = locationID.section,
         decimalLatitude.section,
         decimalLongitude.section,
         footprintWKT.section) %>% 
  distinct()

##Register the geometry as SF object
siteGeoInfoSF <- siteGeoInfo %>% 
  st_as_sf(wkt = "footprintWKT.section",
          crs = 4326) 
#%>% 
 # st_transform(crs = 25833)
```

We can plot the locations of the transects on a simple map for a simple
quality check. We can at least see that the transects lie within Norway,
which rules out transformation and projection errors.

``` r
world1 <- sf::st_as_sf(map('world', plot = FALSE, fill = TRUE))
norway <- world1 %>% filter(ID == "Norway") 
#%>% 
 # st_transform(crs = 25833) #To be able to use st_cast

plot(norway,
     main = NULL,
     reset = F,
     col = "seagreen")

plot(siteGeoInfoSF["transect_ID"], 
     lwd = 4,
     add = T)
```

<figure>
<img src="figure/transect_loc-1.png"
alt="Transect locations of the Norwegian bumblebee and butterfly monitoring" />
<figcaption aria-hidden="true">Transect locations of the Norwegian
bumblebee and butterfly monitoring</figcaption>
</figure>

We now extract the start and end points from the linestring that
represents the section. The eBMS just want the start and endpoints, so
the meandering of transects isn’t captured. It seems you have to jump
through some hoops to get the start and end points from a linestring in
`sf`. When we extract the end points from the linestrings, these are
first stored in separate rows instead of columns, and we have to spread
them into separate columns manually.

!! use this instead to get end points If you only want the endpoints,
then st_line_sample is what you are looking for:

ptns = st_line_sample(ls, sample = 1)

Also get the centroid at this stage.

``` r
# points <- siteGeoInfoSF %>% 
#   st_transform(crs = 25833) %>% 
#   st_cast("POINT",
#           ) %>% 
#   st_transform(4326) %>% 
#   select(section) %>% 
#   as_tibble()

points <- siteGeoInfoSF %>% 
  st_transform(crs = 25833) %>% 
  mutate(points = st_line_sample(footprintWKT.section, sample = c(0, 1))) %>% 
  st_set_geometry("points") %>% 
     st_cast("POINT",
          ) %>% 
  st_transform(4326) %>% 
  select(section) %>% 
  as_tibble()
```

    ## Warning in st_cast.sf(., "POINT", ): repeating attributes for all
    ## sub-geometries for which they may not be constant

``` r
points <- points %>% 
  mutate(which = rep(c("start", "end"), nrow(.)/2)) %>% 
  group_by(section, which) %>%
  mutate(row = row_number()) %>% 
  pivot_wider(values_from = points,
              names_from = which) %>% 
  select(-row)

#Join the points to the original data.
siteGeoInfoTab <- siteGeoInfoSF %>% 
  as_tibble() %>% 
  right_join(points, by = c("section" = "section"))
```

We can plot a transect as a sanity check. Starting points are here shown
in blue, endpoints in red, centroids in black. Notice that the order of
the start and end point of the individual sections doesn’t necessarily
follow the transect in a continuous way. Meaning, some sections go left
to right, while some go right to left. We would need to sort this out in
the source database.

``` r
##Sanity check plot
##Seems to work, but the start and endpoints of the sections seem to be random.

#Register the centroid points as a geometry
tempSection <- siteGeoInfoTab %>% 
  st_as_sf(coords = c("decimalLongitude.section", "decimalLatitude.section"),
           crs = 4326)

tempSection
```

    ## Simple feature collection with 1904 features and 2 fields
    ## Active geometry column: geometry
    ## Geometry type: POINT
    ## Dimension:     XY
    ## Bounding box:  xmin: 5.104642 ymin: 58.05901 xmax: 13.18148 ymax: 64.92705
    ## Geodetic CRS:  WGS 84
    ## # A tibble: 1,904 × 6
    ##    transect_ID       section      footprintWKT.section               start
    ##  * <chr>             <chr>            <LINESTRING [°]>         <POINT [°]>
    ##  1 e485f5da-4acc-4f… a6e79a… (11.57509 59.38871, 11.5… (11.57509 59.38871)
    ##  2 35e74e81-e913-40… 3bbcc2… (5.676368 60.07435, 5.67… (5.676368 60.07435)
    ##  3 b42e2807-99c2-46… 75c081… (10.74226 63.57423, 10.7… (10.74226 63.57423)
    ##  4 27a24f9d-2395-45… 21aa0e… (11.87072 59.72764, 11.8… (11.87072 59.72764)
    ##  5 df94d08e-b569-4e… 6e79ab… (11.29375 59.68796, 11.2… (11.29375 59.68796)
    ##  6 e3756fff-25d6-43… feef5a… (10.94428 59.53581, 10.9… (10.94428 59.53581)
    ##  7 a082628c-6fa4-47… 4e4dba… (11.27079 59.37991, 11.2… (11.27079 59.37991)
    ##  8 67ebbd07-30b9-4c… dba92d… (10.3272 59.34154, 10.32…  (10.3272 59.34154)
    ##  9 7bb92922-409e-45… 01328f… (7.397294 58.24628, 7.39… (7.397294 58.24628)
    ## 10 e93b061a-7627-42… a0454e… (10.48315 62.92627, 10.4… (10.48315 62.92627)
    ## # ℹ 1,894 more rows
    ## # ℹ 2 more variables: end <POINT [°]>, geometry <POINT [°]>

``` r
#Plot the linestring
tempSection %>% 
  filter(transect_ID == 'd53aef1f-7502-4724-9be7-dd49f44dce59') %>% 
  select(transect_ID) %>% 
  plot(reset = F,
       key.pos = NULL,
       main = NULL)

#Plot the start points
st_geometry(tempSection) <- "start"
tempSection %>% 
  filter(transect_ID == 'd53aef1f-7502-4724-9be7-dd49f44dce59') %>% 
  select(transect_ID) %>% 
  plot(add = T,
       col = "blue")

#Plot the end points
st_geometry(tempSection) <- "end"
tempSection %>% 
  filter(transect_ID == 'd53aef1f-7502-4724-9be7-dd49f44dce59') %>% 
  select(transect_ID) %>% 
  plot(add = T,
       col = "red")

#Plot the centroids
st_geometry(tempSection) <- "geometry"
tempSection %>% 
  filter(transect_ID == 'd53aef1f-7502-4724-9be7-dd49f44dce59') %>% 
  select(transect_ID) %>% 
  plot(add = T,
       col = "black")
```

![Example of a few sections of one
transect.](figure/plot_section_points-1.png) We see that we have the
correct start, end, and centroid points of the transect line, although
the order of the start and end points are a little off. We can then
rename the colums and extract the columns of interest.

``` r
siteGeoInfoTab <- siteGeoInfoTab %>% 
  mutate(lon_start_point = st_coordinates(start)[,1],
         lat_start_point = st_coordinates(start)[,2],
         lon_end_point = st_coordinates(end)[,1],
         lat_end_point = st_coordinates(end)[,2],
         SRID_for_all_coordinates = 4326,
         monitoring_type = 2) %>% 
  select(transect_ID,
         section_ID = section,
         lon_start_point,
         lat_start_point,
         lon_end_point,
         lat_end_point,
         lon_centroid = decimalLongitude.section,
         lat_centroid = decimalLatitude.section,
         SRID_for_all_coordinates,
         monitoring_type
         )

siteGeoInfoTab
```

    ## # A tibble: 1,904 × 10
    ##    transect_ID          section_ID lon_start_point lat_start_point lon_end_point
    ##    <chr>                <chr>                <dbl>           <dbl>         <dbl>
    ##  1 e485f5da-4acc-4feb-… a6e79a74-…           11.6             59.4         11.6 
    ##  2 35e74e81-e913-40e8-… 3bbcc219-…            5.68            60.1          5.68
    ##  3 b42e2807-99c2-46a4-… 75c081e2-…           10.7             63.6         10.7 
    ##  4 27a24f9d-2395-45d8-… 21aa0e04-…           11.9             59.7         11.9 
    ##  5 df94d08e-b569-4e7d-… 6e79ab12-…           11.3             59.7         11.3 
    ##  6 e3756fff-25d6-430c-… feef5ab9-…           10.9             59.5         10.9 
    ##  7 a082628c-6fa4-4763-… 4e4dbab6-…           11.3             59.4         11.3 
    ##  8 67ebbd07-30b9-4c6d-… dba92d8e-…           10.3             59.3         10.3 
    ##  9 7bb92922-409e-450a-… 01328f68-…            7.40            58.2          7.40
    ## 10 e93b061a-7627-423c-… a0454e07-…           10.5             62.9         10.5 
    ## # ℹ 1,894 more rows
    ## # ℹ 5 more variables: lat_end_point <dbl>, lon_centroid <dbl>,
    ## #   lat_centroid <dbl>, SRID_for_all_coordinates <dbl>, monitoring_type <dbl>

## Arrange a habitat type table

This contains information on the habitat types for each section. BMS
asks for the habitat type for both sides of a transect. In the national
monitoring program, we haven’t differentiated between the sides of the
transect, but only characterized the individual sections to be in either
“grassland” or “forest”. All sections are located in open/low
vegetation, and most often align with roads or trails.

“Grassland” refers to habitats that are dominated by continuous
clearing/grazing/plowing. A substantial part is lowland semi-natural
grasslands, but the sections also span more intensively managed
farmland.

“Forest” refers to open but otherwise forested areas, which is dominated
by managed forests but can include natural forests. These sections
typically align with smaller gravel roads in conifer forests (mostly
Norway spruce and Pine), but can include powerline clearings.

``` r
habTypeTab <- occTrans %>% 
  select(transect_ID = locationID.transect,
         section_ID = locationID.section,
         habitat_Type = habitatType
) %>% 
  distinct()

habTypeTab
```

    ## # A tibble: 1,904 × 3
    ##    transect_ID                          section_ID                  habitat_Type
    ##    <chr>                                <chr>                       <chr>       
    ##  1 e485f5da-4acc-4feb-b9cd-6a10486048bb a6e79a74-cbef-46f0-8107-cb… Forest      
    ##  2 35e74e81-e913-40e8-9c29-73b71d715fb7 3bbcc219-ed55-4b57-9732-70… Grassland   
    ##  3 b42e2807-99c2-46a4-8b87-f94ce6ac11e4 75c081e2-1528-4877-ab96-e8… Grassland   
    ##  4 27a24f9d-2395-45d8-bf83-4f58afb265dc 21aa0e04-2f05-452a-a48a-8e… Forest      
    ##  5 df94d08e-b569-4e7d-b30c-dacb53e6fb03 6e79ab12-1361-441c-839f-96… Grassland   
    ##  6 e3756fff-25d6-430c-b910-25dd1eea669b feef5ab9-00bd-4769-a267-20… Forest      
    ##  7 a082628c-6fa4-4763-9fc0-23d562e9f33e 4e4dbab6-1efd-4be2-88ac-19… Grassland   
    ##  8 67ebbd07-30b9-4c6d-8a7f-c14f1723e5c2 dba92d8e-1fca-4b22-b30b-66… Grassland   
    ##  9 7bb92922-409e-450a-bba7-433a911c2588 01328f68-c3d5-4e8d-8905-51… Grassland   
    ## 10 e93b061a-7627-423c-bbab-c76faffb0bdb a0454e07-9d22-4329-bc3f-0e… Grassland   
    ## # ℹ 1,894 more rows

## Arrange a species name table

The only discrepancy between the locally used latin names and tha Fauna
Europea latin names is “Colias Croceus”/“Colias crocea”. Note that some
taxa are not distinguished to species. We also include the local
vernacular name (Norwegian).

``` r
speciesNameTab <- occTrans %>% 
  select(national_species_latin = scientificName,
         fauna_europea_species_latin = scientificName,
         local_species_norwegian = vernacularName) %>% 
  mutate(national_species_latin = ifelse(national_species_latin == "Colias croceus", "Colias crocea", national_species_latin)) %>% 
  distinct()

speciesNameTab
```

    ## # A tibble: 60 × 3
    ##    national_species_latin fauna_europea_species_latin local_species_norwegian   
    ##    <chr>                  <chr>                       <chr>                     
    ##  1 Plebejus argus/idas    Plebejus argus/idas         Argusblåvinge/Idasblåvinge
    ##  2 Gonepteryx rhamni      Gonepteryx rhamni           Sitronsommerfugl          
    ##  3 Pieris napi            Pieris napi                 Rapssommerfugl            
    ##  4 Callophrys rubi        Callophrys rubi             Grønnstjertvinge          
    ##  5 Aglais urticae         Aglais urticae              Neslesommerfugl           
    ##  6 Polyommatus amandus    Polyommatus amandus         Sølvblåvinge              
    ##  7 Aphantopus hyperantus  Aphantopus hyperantus       Gullringvinge             
    ##  8 Melitaea athalia       Melitaea athalia            Marimjellerutevinge       
    ##  9 Boloria selene         Boloria selene              Brunflekket Perlemorvinge 
    ## 10 Ochlodes sylvanus      Ochlodes sylvanus           Engsmyger                 
    ## # ℹ 50 more rows

# Check the min and max dates for the data

``` r
monVisTabTransect %>% summarize(min_date = min(date),
                           max_date = max(date))
```

    ## # A tibble: 1 × 2
    ##   min_date            max_date           
    ##   <dttm>              <dttm>             
    ## 1 2009-05-12 00:00:00 2023-08-27 00:00:00

``` r
lepiCountTab %>% summarize(min_date = min(date),
                           max_date = max(date))
```

    ## # A tibble: 1 × 2
    ##   min_date            max_date           
    ##   <dttm>              <dttm>             
    ## 1 2009-05-12 00:00:00 2023-08-27 00:00:00

# Export the BMS data into CSV-files

We are now ready to export the tables. Here, we use the csv-format. We
use the default encoding (UTF-8).

``` r
write_csv(lepiCountTab,
          path = "out/ButterflyCountDataTable.csv")
```

    ## Warning: The `path` argument of `write_csv()` is deprecated as of readr 1.4.0.
    ## ℹ Please use the `file` argument instead.
    ## This warning is displayed once per session.
    ## Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
    ## generated.

``` r
write_csv(monVisTabTransect,
          path = "out/MonitoringVisitTableTransectLevel.csv")

write_csv(monVisTabSection,
          path = "out/MonitoringVisitTableSectionLevel.csv")

write_csv(siteGeoInfoTab,
          path = "out/SiteGeographicalInformationTable.csv")

write_csv(habTypeTab,
          path = "out/HabitatTypeTable.csv")

write_csv(speciesNameTab,
          path = "out/SpeciesNameTable.csv")
```

## Impute zero counts

We don’t include zeroes (absences) in our dataset. We can use the
taxonomic scope that is registered for the dataset using the Humboldt
extention for ecological inventories. This (may) include more species
than has ever been recorded in the dataset.

``` r
tick_list_raw <- read_delim("GBIF_data/humboldtecologicalinventory.txt",
                            delim = "\t",
                            locale = locale(encoding = "UTF-8"))
```

    ## Rows: 55509 Columns: 5
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: "\t"
    ## chr (3): id, targetTaxonomicScope, excludedTaxonomicScope
    ## lgl (2): isTaxonomicScopeFullyReported, isAbsenceReported
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

This contains all potentially observed species in the
“targetTaxonomicScope” column, separated by a pipe sign ” \| “.

``` r
tick_list_raw
```

    ## # A tibble: 55,509 × 5
    ##    id         targetTaxonomicScope excludedTaxonomicScope isTaxonomicScopeFull…¹
    ##    <chr>      <chr>                <chr>                  <lgl>                 
    ##  1 00004674-… Adscita statices | … Apis mellifera         TRUE                  
    ##  2 00007c99-… Adscita statices | … Apis mellifera         TRUE                  
    ##  3 0000954f-… Adscita statices | … Apis mellifera         TRUE                  
    ##  4 0000d64c-… Adscita statices | … Apis mellifera         TRUE                  
    ##  5 00010ed1-… Adscita statices | … Apis mellifera         TRUE                  
    ##  6 000183ed-… Adscita statices | … Apis mellifera         TRUE                  
    ##  7 00024a9d-… Adscita statices | … Apis mellifera         TRUE                  
    ##  8 000279e0-… Adscita statices | … Apis mellifera         TRUE                  
    ##  9 00039930-… Adscita statices | … Apis mellifera         TRUE                  
    ## 10 0003b6b5-… Adscita statices | … Apis mellifera         TRUE                  
    ## # ℹ 55,499 more rows
    ## # ℹ abbreviated name: ¹​isTaxonomicScopeFullyReported
    ## # ℹ 1 more variable: isAbsenceReported <lgl>

This is tied to every eventID by the column “id”. We could principle
have different taxonomic scopes (tick-lists) for different transect
walks, but in this dataset the tick-list is the same for every transect
walk. Essentially all day-active butterflies and all Bumblebee species
in Norway.

``` r
tick_list_raw |> 
  select(targetTaxonomicScope) |> 
  distinct()
```

    ## # A tibble: 1 × 1
    ##   targetTaxonomicScope                                                          
    ##   <chr>                                                                         
    ## 1 Adscita statices | Aglais io | Aglais urticae | Agriades aquilo | Agriades op…

We split out the species names into a “longer” format with every
transect walk id and species name on a separate row. Here we show how to
limit the tick-list to butterflies, which can be defined as as
everything that is not part of genus “Bombus”.

``` r
tick_list_lepidoptera <- tick_list_raw |> 
  select(id,
         scientificName = targetTaxonomicScope) |> 
  separate_longer_delim(cols = scientificName,
                        delim = " | ") |> 
  filter(!grepl("Bombus", scientificName)) |> 
  filter(!grepl("Apis", scientificName)) #adding Apis mellifera that might possibly be included in the future 
```

``` r
tick_list_lepidoptera
```

    ## # A tibble: 5,994,972 × 2
    ##    id                                   scientificName        
    ##    <chr>                                <chr>                 
    ##  1 00004674-02cf-4bf7-9890-0adc41bfa4b1 Adscita statices      
    ##  2 00004674-02cf-4bf7-9890-0adc41bfa4b1 Aglais io             
    ##  3 00004674-02cf-4bf7-9890-0adc41bfa4b1 Aglais urticae        
    ##  4 00004674-02cf-4bf7-9890-0adc41bfa4b1 Agriades aquilo       
    ##  5 00004674-02cf-4bf7-9890-0adc41bfa4b1 Agriades optilete     
    ##  6 00004674-02cf-4bf7-9890-0adc41bfa4b1 Agriades orbitulus    
    ##  7 00004674-02cf-4bf7-9890-0adc41bfa4b1 Anthocharis cardamines
    ##  8 00004674-02cf-4bf7-9890-0adc41bfa4b1 Apatura iris          
    ##  9 00004674-02cf-4bf7-9890-0adc41bfa4b1 Aphantopus hyperantus 
    ## 10 00004674-02cf-4bf7-9890-0adc41bfa4b1 Aporia crataegi       
    ## # ℹ 5,994,962 more rows

The “id” column in this table corresponds to the “eventID” in the event
table from GBIF. As an example, we join this with parts of the
‘occTrans’ table created earlier.

``` r
lepi_present <- occTrans |> 
  select(eventID,
         scientificName,
         individualCount,
         occurrenceStatus)
```

``` r
lepi_with_zeroes <- lepi_present |> 
  full_join(tick_list_lepidoptera,
             by = c("eventID" = "id",
                    "scientificName" = "scientificName")) |> 
  mutate(individualCount = coalesce(individualCount, 0),
         occurrenceStatus = coalesce(occurrenceStatus, 'absent')) |> 
  arrange(eventID, scientificName)
```

And here is the complete records for one transect walk (section),
including all zero accounts of the other butterflies. Adapt this example
to your own needs.

``` r
lepi_with_zeroes |> 
  filter(eventID == '21c3285b-4810-473d-8ba3-31fce36e1a12') |> 
  print(n = Inf)
```

    ## # A tibble: 108 × 4
    ##     eventID                      scientificName individualCount occurrenceStatus
    ##     <chr>                        <chr>                    <dbl> <chr>           
    ##   1 21c3285b-4810-473d-8ba3-31f… Adscita stati…               0 absent          
    ##   2 21c3285b-4810-473d-8ba3-31f… Aglais io                    0 absent          
    ##   3 21c3285b-4810-473d-8ba3-31f… Aglais urticae               0 absent          
    ##   4 21c3285b-4810-473d-8ba3-31f… Agriades aqui…               0 absent          
    ##   5 21c3285b-4810-473d-8ba3-31f… Agriades opti…               0 absent          
    ##   6 21c3285b-4810-473d-8ba3-31f… Agriades orbi…               0 absent          
    ##   7 21c3285b-4810-473d-8ba3-31f… Anthocharis c…               0 absent          
    ##   8 21c3285b-4810-473d-8ba3-31f… Apatura iris                 0 absent          
    ##   9 21c3285b-4810-473d-8ba3-31f… Aphantopus hy…               0 absent          
    ##  10 21c3285b-4810-473d-8ba3-31f… Aporia cratae…               0 absent          
    ##  11 21c3285b-4810-473d-8ba3-31f… Araschnia lev…               0 absent          
    ##  12 21c3285b-4810-473d-8ba3-31f… Argynnis paph…               2 present         
    ##  13 21c3285b-4810-473d-8ba3-31f… Aricia artaxe…               0 absent          
    ##  14 21c3285b-4810-473d-8ba3-31f… Aricia nicias                0 absent          
    ##  15 21c3285b-4810-473d-8ba3-31f… Boloria aquil…               0 absent          
    ##  16 21c3285b-4810-473d-8ba3-31f… Boloria chari…               0 absent          
    ##  17 21c3285b-4810-473d-8ba3-31f… Boloria eunom…               0 absent          
    ##  18 21c3285b-4810-473d-8ba3-31f… Boloria euphr…               0 absent          
    ##  19 21c3285b-4810-473d-8ba3-31f… Boloria freija               0 absent          
    ##  20 21c3285b-4810-473d-8ba3-31f… Boloria frigga               0 absent          
    ##  21 21c3285b-4810-473d-8ba3-31f… Boloria impro…               0 absent          
    ##  22 21c3285b-4810-473d-8ba3-31f… Boloria napaea               0 absent          
    ##  23 21c3285b-4810-473d-8ba3-31f… Boloria polar…               0 absent          
    ##  24 21c3285b-4810-473d-8ba3-31f… Boloria selene               0 absent          
    ##  25 21c3285b-4810-473d-8ba3-31f… Boloria thore                0 absent          
    ##  26 21c3285b-4810-473d-8ba3-31f… Brenthis ino                 0 absent          
    ##  27 21c3285b-4810-473d-8ba3-31f… Callophrys ru…               0 absent          
    ##  28 21c3285b-4810-473d-8ba3-31f… Carterocephal…               0 absent          
    ##  29 21c3285b-4810-473d-8ba3-31f… Carterocephal…               0 absent          
    ##  30 21c3285b-4810-473d-8ba3-31f… Celastrina ar…               0 absent          
    ##  31 21c3285b-4810-473d-8ba3-31f… Coenonympha a…               0 absent          
    ##  32 21c3285b-4810-473d-8ba3-31f… Coenonympha h…               0 absent          
    ##  33 21c3285b-4810-473d-8ba3-31f… Coenonympha p…               0 absent          
    ##  34 21c3285b-4810-473d-8ba3-31f… Coenonympha t…               0 absent          
    ##  35 21c3285b-4810-473d-8ba3-31f… Colias croceus               0 absent          
    ##  36 21c3285b-4810-473d-8ba3-31f… Colias hecla                 0 absent          
    ##  37 21c3285b-4810-473d-8ba3-31f… Colias palaeno               0 absent          
    ##  38 21c3285b-4810-473d-8ba3-31f… Colias tyche                 0 absent          
    ##  39 21c3285b-4810-473d-8ba3-31f… Cupido minimus               0 absent          
    ##  40 21c3285b-4810-473d-8ba3-31f… Cyaniris semi…               0 absent          
    ##  41 21c3285b-4810-473d-8ba3-31f… Erebia disa                  0 absent          
    ##  42 21c3285b-4810-473d-8ba3-31f… Erebia embla                 0 absent          
    ##  43 21c3285b-4810-473d-8ba3-31f… Erebia ligea                 0 absent          
    ##  44 21c3285b-4810-473d-8ba3-31f… Erebia medusa                0 absent          
    ##  45 21c3285b-4810-473d-8ba3-31f… Erebia pandro…               0 absent          
    ##  46 21c3285b-4810-473d-8ba3-31f… Erynnis tages                0 absent          
    ##  47 21c3285b-4810-473d-8ba3-31f… Eumedonia eum…               0 absent          
    ##  48 21c3285b-4810-473d-8ba3-31f… Euphydryas id…               0 absent          
    ##  49 21c3285b-4810-473d-8ba3-31f… Fabriciana ad…               0 absent          
    ##  50 21c3285b-4810-473d-8ba3-31f… Fabriciana ni…               0 absent          
    ##  51 21c3285b-4810-473d-8ba3-31f… Favonius quer…               0 absent          
    ##  52 21c3285b-4810-473d-8ba3-31f… Glaucopsyche …               0 absent          
    ##  53 21c3285b-4810-473d-8ba3-31f… Gonepteryx rh…               1 present         
    ##  54 21c3285b-4810-473d-8ba3-31f… Hesperia comma               0 absent          
    ##  55 21c3285b-4810-473d-8ba3-31f… Hipparchia he…               0 absent          
    ##  56 21c3285b-4810-473d-8ba3-31f… Hipparchia se…               0 absent          
    ##  57 21c3285b-4810-473d-8ba3-31f… Issoria latho…               0 absent          
    ##  58 21c3285b-4810-473d-8ba3-31f… Lasiommata ma…               0 absent          
    ##  59 21c3285b-4810-473d-8ba3-31f… Lasiommata me…               0 absent          
    ##  60 21c3285b-4810-473d-8ba3-31f… Lasiommata pe…               0 absent          
    ##  61 21c3285b-4810-473d-8ba3-31f… Lepidoptera s…               0 absent          
    ##  62 21c3285b-4810-473d-8ba3-31f… Leptidea sina…               0 absent          
    ##  63 21c3285b-4810-473d-8ba3-31f… Limenitis pop…               0 absent          
    ##  64 21c3285b-4810-473d-8ba3-31f… Lycaena helle                0 absent          
    ##  65 21c3285b-4810-473d-8ba3-31f… Lycaena hippo…               0 absent          
    ##  66 21c3285b-4810-473d-8ba3-31f… Lycaena phlae…               0 absent          
    ##  67 21c3285b-4810-473d-8ba3-31f… Lycaena virga…               0 absent          
    ##  68 21c3285b-4810-473d-8ba3-31f… Maniola jurti…               0 absent          
    ##  69 21c3285b-4810-473d-8ba3-31f… Melitaea atha…               0 absent          
    ##  70 21c3285b-4810-473d-8ba3-31f… Melitaea cinx…               0 absent          
    ##  71 21c3285b-4810-473d-8ba3-31f… Melitaea diam…               0 absent          
    ##  72 21c3285b-4810-473d-8ba3-31f… Nymphalis ant…               0 absent          
    ##  73 21c3285b-4810-473d-8ba3-31f… Nymphalis pol…               0 absent          
    ##  74 21c3285b-4810-473d-8ba3-31f… Nymphalis xan…               0 absent          
    ##  75 21c3285b-4810-473d-8ba3-31f… Ochlodes sylv…               0 absent          
    ##  76 21c3285b-4810-473d-8ba3-31f… Oeneis bore                  0 absent          
    ##  77 21c3285b-4810-473d-8ba3-31f… Oeneis jutta                 0 absent          
    ##  78 21c3285b-4810-473d-8ba3-31f… Oeneis norna                 0 absent          
    ##  79 21c3285b-4810-473d-8ba3-31f… Papilio macha…               0 absent          
    ##  80 21c3285b-4810-473d-8ba3-31f… Pararge aeger…               0 absent          
    ##  81 21c3285b-4810-473d-8ba3-31f… Parnassius ap…               0 absent          
    ##  82 21c3285b-4810-473d-8ba3-31f… Parnassius mn…               0 absent          
    ##  83 21c3285b-4810-473d-8ba3-31f… Pieridae spp.                0 absent          
    ##  84 21c3285b-4810-473d-8ba3-31f… Pieris brassi…               0 absent          
    ##  85 21c3285b-4810-473d-8ba3-31f… Pieris napi                  0 absent          
    ##  86 21c3285b-4810-473d-8ba3-31f… Pieris rapae                 0 absent          
    ##  87 21c3285b-4810-473d-8ba3-31f… Plebejus argu…               1 present         
    ##  88 21c3285b-4810-473d-8ba3-31f… Plebejus argy…               0 absent          
    ##  89 21c3285b-4810-473d-8ba3-31f… Polygonia c-a…               0 absent          
    ##  90 21c3285b-4810-473d-8ba3-31f… Polyommatus a…               0 absent          
    ##  91 21c3285b-4810-473d-8ba3-31f… Polyommatus i…               0 absent          
    ##  92 21c3285b-4810-473d-8ba3-31f… Pontia edusa                 0 absent          
    ##  93 21c3285b-4810-473d-8ba3-31f… Pyrgus alveus                0 absent          
    ##  94 21c3285b-4810-473d-8ba3-31f… Pyrgus androm…               0 absent          
    ##  95 21c3285b-4810-473d-8ba3-31f… Pyrgus centau…               0 absent          
    ##  96 21c3285b-4810-473d-8ba3-31f… Pyrgus malvae                0 absent          
    ##  97 21c3285b-4810-473d-8ba3-31f… Satyrium w-al…               0 absent          
    ##  98 21c3285b-4810-473d-8ba3-31f… Scolitantides…               0 absent          
    ##  99 21c3285b-4810-473d-8ba3-31f… Speyeria agla…               0 absent          
    ## 100 21c3285b-4810-473d-8ba3-31f… Thecla betulae               0 absent          
    ## 101 21c3285b-4810-473d-8ba3-31f… Thymelicus li…               0 absent          
    ## 102 21c3285b-4810-473d-8ba3-31f… Vanessa atala…               0 absent          
    ## 103 21c3285b-4810-473d-8ba3-31f… Vanessa cardui               0 absent          
    ## 104 21c3285b-4810-473d-8ba3-31f… Zygaena exula…               0 absent          
    ## 105 21c3285b-4810-473d-8ba3-31f… Zygaena filip…               0 absent          
    ## 106 21c3285b-4810-473d-8ba3-31f… Zygaena lonic…               0 absent          
    ## 107 21c3285b-4810-473d-8ba3-31f… Zygaena oster…               0 absent          
    ## 108 21c3285b-4810-473d-8ba3-31f… Zygaena viciae               0 absent
