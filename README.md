**Isle of Arran Field Course Ecological Impact Assessment 2026**
Data, metadata, and annotated code for an Ecological Impact Assessment of two hillsides on the Isle of Arran. Field work took place on the North and South slopes of Lochranza on 13-15 September, 2026.

**Contents**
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
      - summarbats.png, summarybirds.png, summarybidsbats.csv: R outputs: richness and species of interest separated by slope and survey method
    
  - Bog Data
      - boganalysis.R: Dip site count and number of individuals per taxon 
      - bogdata.csv: Samples from pond dips and kick samples
      - bogpondtaxa.csv: R output: sites and individuals per taxon 
      - rawbogdata.xlsx: original bog survey data (vegetation points, pond dips, kick samples)
  - Insect Data 
       - rawinsectdata.xlsx:
  - Mammal Data
      - rawmammaldata.xlsx:
  - Vegetation Data
       - rawvegetationdata.xlsx: vegetation transect surveys and phase 1 habitat codes, with incidental mammal target notes

**How to read Event ID's**  
  
    
      
    
  
