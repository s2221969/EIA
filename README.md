**Isle of Arran Field Course Ecological Impact Assessment 2026**
Data, metadata, and annotated code for an Ecological Impact Assessment of two hillsides on the Isle of Arran. Field work took place on the North and South slopes of Lochranza on 13-15 September, 2026. Desk study data used records from NBN Atlas.

**Contents**: Each folder has survey group's raw data, the csv input, the R script, and R outputs
  - Desk Study Data
      - NBNspeciesofinterest.R: Occurrences filtered by accepted records (excluding aquatic), flagging species of interest
      - README.html, citation.csv, headings.csv: citation data, data licenses, and column definitions that came with the downloaded data
      - data.csv: NBN occurrence records downloads
          - columns defined in headings.csv
      - deskstudyspecies.xlsx: lists of species statuses 
      - nbnspeciesofinterest.csv: R output; species with corresponding legal statuses and record counts 
  - Bird and Bat Data
      - birdbat.csv: point counts, audiomoth recordings from BirdNET and Batdetect2
          - occurrenceStatus: 1 = present, 0 = absent
          - unnamed columns = empty
      - birdbatanalysis.R: bird richness, bat richness, and species of interest
      - rawbirdbatdata.xlsx: original bird and bat survey data (input for birdbat.csv)
      - summarbats.png, summarybirds.png, summarybidsbats.csv: R outputs: richness and species of interest separated by slope and survey metho   
  - Bog Data
      - boganalysis.R: Dip site count and number of individuals per taxon 
      - bogdata.csv: Samples from pond dips and kick samples
      - bogpondtaxa.csv: R output: sites and individuals per taxon 
      - rawbogdata.xlsx: original bog survey data (vegetation points, pond dips, kick samples)
  - Insect Data 
       - habitatbyplot.csv: R output: mean taxa and individuals per sample per habitat
       - insectanalysis.R: Richness, species accumulation, ticks, habitat by slope
       - insects.csv: sweep netting and moth trapping
       - rawinsectdata.xlsx: original insect survey data
       - richnessbyplot.csv, summarybyplot.csv: R output: total taxa, mean taxa, individuals per slope
       - ticksbyplot.csv,ticksbyhabitat.csv: tick count per slope and habitat
       - habitatbyplot.csv: R output: mean taxa, individuals per sample per habitat
       - specieslistbyplot.csv: R output: individuals per taxon per slope
  - Mammal Data
      - mammalanalysis.R: number of independent events and events per camera day per species per slope
      - mammals.csv: camera trap records
         - OccurenceTimeStamp: time on the photo
         - AirTemperature: temperature in Farenheit recorded by the camera
         - DayOrNight: time of day of photo
         - CommonName, ScientificName: species names
         - QuantityIndividuals: number of individuals in the photo
         - HabitatType: habitat where the camera is placed
         - ImageID: file name of photo
         - GroupID: survey group ID
         - decimalatitude, decimallongitdue: camera coordinates (longitude misspelled in the original file)
         - Direction: cardinal direction
      - mammalsbyplot.csv: R output: species table by slope 
      - rawmammaldata.xlsx: original mammal survey data 
  - Vegetation Data
       - bogpoints.gpkg: bog sampling locations with target notes
           - locationID, eventIDs: sampling location and recorded event
           - lat, lon: WGS	84	decimal	degrees location
           - note, tn: target notes and their number 
       - northhabitat.csv, southhabitat.csv: phase 1 survey sampling points with habitat codes
           - what3words: W3W localization for each survey point
           - decimalLatitude,	decimalLongitude: WGS	84	decimal	degrees location
           - Habitat type: habitat type classified in the field
           - Phase	1	Habitat	Code (JNCC): JNCC phase 1 code
           - flag	(southhabitat.csv	only): points with errors in coordinates
       - northphase1fixedgeo.gpkg, southphase1fixedgeo.gpkg: phase 1 habitat polygons
           - phase1: JNCC phase 1 code
           - area: polygon area in ha
           - percentplot: habitat percent of the the total plot
       - northtarget.csv, southtarget.csv: target notes points
          - same columns as northhabitat.csv and southhabitat.csv
          - TargetNotes: incidental notes for each point
       - rawvegetationdata.xlsx: vegetation transect surveys and phase 1 habitat codes, with incidental mammal target notes

**Reading Raw Data Event ID's**
- NS = North Slope, SS = South Slope
- dates = day + month (13 September = 139)
- occurrenceID = eventID + record number
- Vegetation
    - SS-Veg-TS-149-2 --> slope, vegetation, transect, date, transect number
- Bog
    - SS-INV-PD-139-1 --> plot, group (BOG = vegetation, INV = aquatic invertebrates), method (BP = bog phase 1 point, PD = pond dip, KS = kick sample), date, sample number
- Mammals
    - NS-Mam-CT-139-1 --> slope, mammals, camera trap, date, camera number
- Insects
    - NS-INS-SN-149-AG1 --> slope, insects, method (MT = moth trap, SN = sweep net), date, habitat code
- Bird point counts
    - BBS-PC-149-1 --> birds and bats, point count, date, point number
- Audiomoths
    - NS-BBS-AUBA-E139-1 --> slope, birds and bats, recording type (AUBA = bats, AUBI = birds), period (M/A/E = morning, afternoon, evening), date, recorder number

**Reproducing Outputs**  
1. download repository
2. downloade necessary packages in Rstudio
3. set the working directory to the script's folder
4. Open	the	.gpkg	files	in any GIS software

**Sources**
1. NBN Atlas (2026) ‘NBN Atlas occurrence download’. Available at: https://nbnatlas.org (Accessed: 13 November 2026).
2. JNCC (2010) Handbook for Phase 1 habitat survey – a technique for environmental audit. Revised reprint. Peterborough: Joint Nature Conservation Committee.

  
    
      
    
  
