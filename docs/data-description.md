# Description of Input Data

R scripts for generating mobility indicators from HTS data (France model).

## 1. Required files

### 1.1. HTS data files

The following files are required:

- `personne`
- `deplacement`
- `menage`
- `trajet`

### 1.2. Variable reference file (`variables_ref.csv`)

A `variables_ref.csv` file describing the corresponding variable names in the above files. The following example is for Grenoble.

**For all tables:**
- The pulling sector (secteur de tirage - `TIRA`)
- The sample ID (Numéro d'échantillon - `ECH`)
- The fine residential zone (zone fine de résidence - `DP2`, `MP3`, `PP2`, respectively)

**`deplacement` table:**
- The person ID (numéro de personne - `P0`)
- The displacement number (numéro du déplacement - `D1`)
- The departure and arrival motivations (motif à l'origine de la personne - `D2`, motif à la destination de la personne - `D5`)
- The origin and destination sectors (zone origine du déplacement - `D3`, zone destination du déplacement - `D7`)
- The departure and arrival hour and minute (heure du départ - `D4A`, minute du départ - `D4B`, heure d'arrivée - `D8A`, minute d'arrivée - `D8B`)

**`personne` table:**
- The person ID (numéro de personne - `P0`)

**`menage` table:**
- The redressement coefficient (coefficient de redressement - `COEm`)

**`trajet` table:**
- The trip number (numéro du trajet - `T1`)
- The mode of transport (mode utilisé - `T3`)

### 1.3. Semantic reference file (`semantic_ref.csv`)

A `semantic_ref.csv` file describing each possible answer to the following semantic variables:

- Sex (`P2`)
- Age (`P4`)
- Occupation (`P9`)
- Freedom to choose working hours (`P9c`)
- Working shift (`P9d`)
- PCS (`P11`)
- Use frequency of mode of transport (`P19`, `P20`, `P21`, `P22`, `P23b`, `P23c`, `P24`, `P24b`, `P24c`) — verify this information in the questions sheet.

### 1.4. Activity reference file (`activity_ref.csv`)

A reference file for activities, summarizing the existing activities into the following categories:

- Home
- Work
- Studying
- Shopping
- Leisure
- Other

### 1.5. Transport mode reference file (`modes_ref.csv`)

A reference file for modes of transport, summarizing the existing modes into the following categories:

- Car
- Walk
- Bike
- PTS (Public Transportation System)
- Other

### 1.6. Shapefiles

The shapefiles for fine zones and every other desired territorial partition.

Required columns:
- `code`
- `name`
- `geometry`

### 1.7. Territorial partition reference file

A reference file for the territorial partitions.

Required columns:
- `OD` (origin and destination codes)
- `DTIR` (codes for the pulling sectors)

Other columns can be included for different partitions.

The scripts can be fed with whatever columns you find useful, but the column names must be given in the `partitions` array.

However, so far, eSTIMe is only prepared to receive:
- `DTIR`
- `D30` (a smaller partition)
- `D10` (an even smaller partition)

## 2. Expected HTS files

Four files are expected from the HTS:

- `deplacement.sav`
- `menage.sav`
- `personne.sav`
- `trajet.sav`

In case the data in each of these files is originally split in two, as in the Lyon dataset (face à face and telephone), you can use the `bind_ori_files.r` script to bind them together.

## 3. How to use the files

1. **Create the reference files and transform them into RDS files** using the `csv_to_rds.r` script.
   
   Run:
   ```bash
   Rscript csv_to_rds.r -paths path_to_csv_filt output_path_to_rds_file
   ```

2. **Classify the trajectories**, since the classes are later used for computing the indicators. See the README inside the `traminer` folder for more information.

3. **Prepare the raw data for the indicators.**
   
   Run:
   ```bash
   Rscript prepare_data.r
   ```

4. **Generate the files for each indicator.**
   
   Run:
   ```bash
   Rscript indicators.r
   ```
   
   If you don't have the trajectory classes yet, run:
   ```bash
   Rscript indicators.r -class FALSE
   ```