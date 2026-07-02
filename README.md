# Morphometrics.R
R file containing all code, analyses, and figure generation.
All datasets (*Morphometrics Query.txt*, *Individual Information Query.txt*, *Morph.csv*, *Calibration.csv*, and *SH Calibration.csv*) are loaded and merged within this file.

# Morphometrics Query.txt
- *log_id*: Unique identifier for each drone flight (YYMMDD_F#)
- *ele_id*: Unique identifier of individual elephant
- *date_*: Date of observation (DD/MM/YYYY)
- *Sex*: Sex of elephant (M/F)
- *Group*: Name of elephant group/family
- *Born*: Birth date of elephant (DD/MM/YYYY), 01/01/YYYY if estimated
- *Age*: Elephant age at time of observation (years)
- *height_m*: Distance between drone and elephant measured by laser rangefinder (m)
- *b_length_cm*: Back length of elephant (cm)
- *s_height_cm*: Shoulder height of elephant (cm)
- *bl_side_cm*: Back length of elephant from side (cm)
- *Estimated*: Age of elephant estimated (T/F)

# Individual Information Query.txt
- *log_id*: Unique identifier for each drone flight (YYMMDD_F#)
- *ele_id*: Unique identifier of individual elephant
- *date_*: Date of observation (DD/MM/YYYY)
- *Sex*: Sex of elephant (M/F)
- *Group*: Name of elephant group/family
- *Born*: Birth date of elephant (DD/MM/YYYY), 01/01/YYYY if estimated
- *Age*: Elephant age at time of observation (years)
- *Estimated*: Age of elephant estimated (T/F)
- *height_m*: Distance between drone and elephant measured by laser rangefinder (m)
- *res*: Resolution of image at given height
- *b_length_px*: Back length of elephant (pixels)
- *b_length_cm*: Back length of elephant (cm)
- *distance_m*: Distance between drone and elephant measured by laser rangefinder (m)
- *wide*: Wide angle lens used (T/F)
- *res_zw*: Resolution of image at given distance and lens type
- *s_height_px*: Shoulder height of elephant (pixels)
- *s_height_cm*: Shoulder height of elephant (cm)
- *bl_side_px*: Back length of elephant from side (pixels)
- *bl_side_cm*: Back length of elephant from side (cm)
- *body_cond*: Elephant body condition
  
# Morph.csv
- *id*: Unique identifier for each drone flight (YYMMDD_F#)
- *ele*: Unique identifier of individual elephants
- *sex*: Sex of elephant (M/F)
- *age*: Elephant age at time of observation (years)
- *back*: Back length of elephant (cm)
- *head*: Head width of elephant (cm)
- *body*: Body area of elephant (cm^2)
- *quality*: Quality of measurement (1-5)

# Calibration.csv
- *Height*: Distance measured by laser rangefinder (m)
- *Resolution*: Image resolution at given height

# SH Calibration.csv
- *Distance*: Distance measured by laser rangefinder (m)
- *Camera*: Wide-angle or 5.0x zoom camera
- *Pixel*: Measurement in pixels
- *Resolution*: Resolution at given distance and lens type
