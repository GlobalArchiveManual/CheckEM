# CheckEM User Guide

[ Download PDF
Version](https://docs.google.com/document/d/15Z2rU9MZZj2J4tzwIQaUjgoOBNwsbaONkxJfQU98VVU/export?format=pdf)

[TABLE]

![](https://docs.google.com/docs-images-rt/AIpPl2ADDwjGE-p6rTrxiXi6vQUZReyPzlOesPVyR7T13AqIz-ANs_kTQHzc5ldjo5O2GZW3HSbVFi0N-RoJPOOtmHqy6f2Yg8PsmfS4VauWEV99uSxxlxwKIwEOYO3B0Lind6ZgWbem1Vcsc0etag=s2048)

Table of Contents

[Definitions](#h.gx46nqjgpkix)

[General](#h.q3eohma06bmg)

[Introduction](#h.ifhfiy9cf98q)

[Using this manual](#h.3kxjgqqwdyh2)

[Version Information](#h.3lojiayg85pj)

[Format required for upload](#h.us75ugeoenuk)

[Sample Metadata](#h.1bahh8p4s4vr)

[Defining a sample](#h.wjfyd0jby6r9)

[Column requirements](#h.q7sp799f9dzn)

[Metadata tips](#h.dpsdv788jteq)

[Annotation data](#h.ufkr7l482piq)

[EventMeasure Database Output](#h.afb92yj94ww4)

[Generating database output from EventMeasure](#h.r6iofaokyh8s)

[“Generic” annotation data](#h.vgwl3o4khnjk)

[Uploading data](#h.83240lcrndnu)

[Privacy](#h.bqskt47fjtud)

[How to upload](#h.gnfey2s2rj2q)

[Setting the format of uploads](#h.ao5aur3s85f6)

[Setting the life history information and spatial zoning to
use](#h.w99s33wqk1l7)

[Reading the QC assessments](#h.f8cx6wcni5ji)

[Check Metadata & Periods](#h.na8b7seszym8)

[Sample Metadata Score](#h.o2g3jf8p4ukc)

[Create & Check MaxN (point methods only)](#h.x8i4bk2re2az)

[Check Length & 3D points](#h.lut3onuataog)

[Compare MaxN & length (point methods only)](#h.y448ywhra6kx)

[Downloading Data and QC score](#h.gga92w53uo8u)

[Downloading report of all potential ‘errors’](#h.syon0cvqjqe1)

[Downloading final data](#h.2j7vnmjvy5rc)

[Quality Control Score](#h.nc2uit3opxlc)

[Editing Maximum Lengths of Fish Species](#h.266a6x1vr134)

[Feedback](#h.b07w8ofeqevj)

------------------------------------------------------------------------

Table of Figures

[Figure 1. Example of errors in sample metadata.](#h.7duqbkupnwcg)

[Figure 2. Generating database output from
EventMeasure.](#h.3n86jfrz6zsk)

[Figure 3. Example settings to export database output from
EventMeasure.](#h.9tv7fgjdqsx4)

[Figure 4. Example summary whilst exporting database output from
EventMeasure.](#h.9tgyxjcnhdc0)

[Figure 5. Example database output from EventMeasure.](#h.en6444d0r1m)

[Figure 6. Setting the format of data to be uploaded.](#h.25xg9v1ym5u2)

[Figure 7. Setting the life history information to
use.](#h.gj3os4qt21le)

[Figure 8. Sample metadata preview in CheckEM.](#h.movg72nunsge)

[Figure 9. Example of more detail that is shown when clicking a QC
assessment box.](#h.pey92iuuxn2c)

[Figure 10. Screenshot from the Check Metadata & periods tab showing the
QC assessments.](#h.sa7a6buvjr72)

[Figure 11. Screenshot from the Check Metadata & periods tab of a
map.](#h.3eosffeaqihl)

[Figure 12. Screenshot from the Create & Check MaxN tab showing the QC
assessments.](#h.sgdyw9905wlc)

[Figure 13. Screenshot from the Create & Check MaxN tab showing the
spatial and status plot.](#h.xn4rmmtj7qnu)

[Figure 14. Screenshot from the Check Length & 3D points tab showing the
QC assessments.](#h.fm2gszakp7pk)

[Figure 15. Screenshot from the Check Length & 3D points tab showing an
example length histogram.](#h.kqidizgz9wue)

[Figure 16. Screenshot from the Compare MaxN and length tab showing the
QC assessments.](#h.smx6o8a5j31k)

[Figure 17. Screenshot from the Compare MaxN and length tab showing the
length measurements versus 3D points plot.](#h.qm0x0hh1elfl)

[Figure 18. Screenshot from the Compare MaxN and length tab showing the
length measurements versus 3D points as a proportion
plot.](#h.60uhk3e92apz)

[Figure 19. Adding a project name.](#h.vvgvj7apac6b)

[Figure 20. Setting the limits to download all potential
errors.](#h.4ml08tt41gyp)

[Figure 21. Setting the errors to remove from the final downloaded
data.](#h.a8essdunnb71)

[Figure 22. Example Quality Control Score plots.](#h.10r4cxe43pto)

[Figure 23. The form to edit species maximum lengths.](#h.v640ezri2eb0)

[Figure 24. The form to give feedback on CheckEM.](#h.450i5gf5cbf6)

Table of Tables

[Table 1. Column requirements for the \$\_Metadata.csv
file.](#h.fh6r703cg36v)

[Table 2. An example of the first five rows of a \$\_Metadata.csv
file.](#h.sw171m2ivdbp)

[Table 3. Column requirements for the \$\_Count.csv
file.](#h.1y72e095hl05)

[Table 4. Column requirements for the \$\_Length.csv
file.](#h.81oe516wq3tx)

[Table 5. First 5 rows of a  \$\_Count.csv file for an example
stereo-BRUVs campaign.](#h.yx0ul3lgihen)

[Table 6. First 5 rows of a  \$\_Length.csv file for an example
stereo-BRUVs campaign.](#h.97vezkwq4z5h)

[Table 7. QC assessments on the Metadata tab.](#h.7c7r7klszicl)

[Table 8. QC assessments on the MaxN tab.](#h.5g3g9b6y60uf)

[Table 9. QC assessments on the Length tab.](#h.jdmf1imk5sgs)

[Table 10. QC assessments on the Compare count and length
tab.](#h.y8ygzc6x24yd)

------------------------------------------------------------------------

# 

# Definitions

Campaign

- A discrete set (temporal and spatial) of samples.
- All samples within a campaign use the same sampling and image analysis
  methods.

CampaignID

- A CampaignID is a unique identifier for a Campaign made up of
  YYYY-MM_Campaign_Method. The date is the start date of the campaign
  (\$ is used to denote a CampaignID throughout this guide) e.g.
  2023-12_Rottnest_stereo-BRUVs.
- All files that are to be uploaded in CheckEM need to start with the
  CampaignID (YYYY-MM_Project.name-Method_Metadata.csv). The CampaignID
  is case sensitive and needs to match between files (for example the
  \$\_Count and \$\_Metadata files from the same Campaign need to have
  the exact same CampaignID).

Count data

- A data set containing the number of each species present in a sample.

EMObs file

- An EventMeasure measurement file. Has the file extension .EMObs.

EventMeasure

- A commonly used software for logging and reporting events occurring in
  digital underwater imagery. Available from
  [www.seagis.com.au](https://www.google.com/url?q=https://www.seagis.com.au/&sa=D&source=editors&ust=1797578719992071&usg=AOvVaw0-CZZBoD-ER1o5d4o1GuXI)

Floating point number

- A positive or negative whole number with a decimal point. For example,
  5.5, 0.25, and -103.342. A decimal point can "float" to any position
  necessary.

Generic annotation data

- Historical data that predates EventMeasure or data that has been
  changed or corrected outside of the annotation files.

GlobalArchive

- An online repository of ecological data and science communications. A
  platform for users to store and share ecological datasets and
  synthesis products. Accessed via
  [globalarchive.org](https://www.google.com/url?q=https://globalarchive.org/&sa=D&source=editors&ust=1797578719992795&usg=AOvVaw1Re6bY5cc3_aUqzorqWtnY)

Integer

- A whole number. Not a fraction. For example 1, 16 or 72.

Length data

- A data set containing the body size information of each individual
  present in a sample.

MaxN

- The maximum number of a particular family, genus, and species measured
  in any single image.

OpCode

- Short for Operation Code. A code associated with an EventMeasure
  measurement file. The user enters the OpCode in the information fields
  for each EventMeasure measurement file.

Period

- A portion of time set by the user in an EventMeasure file. The user
  sets the period start time, end time and a name.

Sample

- A single observational unit (e.g. a single stereo-BRUV deployment or
  stereo-DOV transect).

Sampling method

- The technique or equipment used to collect the ecological data e.g.
  stereo-BRUVs (baited remote underwater stereo-video) and stereo-DOVs
  (diver operated stereo-video).

Sample metadata

- A spreadsheet of properties of all samples in the Campaign including
  where the sample is in space and time.

Stage

- Development stage. Either AD, F, M or J (Adult, Female, Male or
  Juvenile respectively).

------------------------------------------------------------------------

# 

# General

## Introduction

CheckEM is an open-source web based application which provides quality
control assessments on metadata and image annotations of fish
stereo-imagery. It is available at
[marine-ecology.shinyapps.io/CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797578719995175&usg=AOvVaw1YYVfTQXQGlHhKm7_n5SPW).
The application can assess a range of sampling methods and annotation
data formats for common inaccuracies made whilst annotating stereo
imagery. CheckEM creates interactive plots and tables in a graphical
interface, and provides summarised data and a report of potential errors
to download.

CheckEM runs up to 30 quality control assessments on uploaded data, for
example it warns users if their metadata is missing information, flags
species that are outside of their documented distribution or are larger
than their maximum size listed on FishBase. It provides a list of all
the potential errors in the annotation files for analysts to easily
integrate into their quality control workflow.

CheckEM is not fully automated; it only flags suspicious annotations. It
is then up to the user to go back to the raw annotations and review the
imagery and annotations. This ensures that the link between the raw
annotations and the data exported is maintained.

A video summarising this user guide is available on
[vimeo](https://www.google.com/url?q=https://vimeo.com/873182345&sa=D&source=editors&ust=1797578719995790&usg=AOvVaw0CvmscVGShF5QfoEXAE5AH) and
walks you through all steps of preparing data, uploading data and
downloading data.

## Using this manual

This manual details the data format requirements, how to set up an
upload, how to read the QC assessments and how to download data from
CheckEM. Because the manual uses links within the document and to
external websites it is best used in electronic form. This manual can be
accessed through the User guide tab on CheckEM or through the PDF
download or online on the R package documentation website
[here](https://www.google.com/url?q=http://globalarchivemanual.github.io/CheckEM/articles/manuals/CheckEM_user_guide.html&sa=D&source=editors&ust=1797578719996297&usg=AOvVaw2HU2XTxHZm7wm-9DcS-tmv).

## Version Information

See the Changelog tab for a summary of the recent changes between
versions of the application.

# Format required for upload

All files to upload need to be saved in one folder (can be on your
computer, harddrive or a network folder). CheckEM reads files based on
the suffix (e.g. \_Metadata.csv or \_Points.txt), therefore all files
uploaded to CheckEM need to be named consistently (CheckEM is case
sensitive).

CheckEM can check multiple campaigns at a time but can only check one
type of [annotation data format](#h.ufkr7l482piq).

## Sample Metadata

Both [annotation data types](#h.ufkr7l482piq) require a sample metadata
spreadsheet saved as a CSV file. The sample metadata is just as
important as the annotations. It is a record of where and when each
sample was collected, if the sample was successfully annotated for count
data and/or length data, who annotated the sample and if the sample was
collected in an area closed to fishing. The sample metadata is partially
collected in the field (e.g. date_time, latitude_dd and longitude_dd)
and partially filled out during annotating (e.g. observer_count and
successful_count). We suggest that the sample metadata collected in the
field is maintained in a shareable, online spreadsheet (e.g.
GoogleSheets or OneDrive) so multiple annotators can fill out the extra
columns whilst they are annotating, an example google sheet version of a
template sample metadata spreadsheet is available
[here](https://www.google.com/url?q=https://docs.google.com/spreadsheets/d/1Cu11abZmN5NgRA9HSOPZMLhzvaUHAuCnU8iVs6yU_HA/edit?usp%3Dsharing&sa=D&source=editors&ust=1797578719997313&usg=AOvVaw2rWEBlPy4GUoUChZ-gG4Ph).

### Defining a sample

There should be one row in the sample metadata file for every sample
collected (e.g. one stereo-BRUV deployment or one stereo-DOV transect).
CheckEM will match the annotation data to the sample metadata using the
columns that are present in the sample metadata. There are three ways to
define a unique sample in the sample metadata:  

1.  opcode only (see example 1)
2.  period only (see example 2)
3.  opcode and period (see example 3)

Example 1. A campaign using stereo-BRUVs.

The annotator creates one EMObs file per stereo-BRUV deployment. They
have filled out the “OpCode” field in the information fields with a
unique identifier, therefore they need to include the opcode column in
their sample metadata. They have used periods to define the sampling
duration (60 minutes) but they have named this column with information
that is not needed to match the samples to the sample metadata (e.g.
“Time seabed” or “seabed”), they do not include the period column in
their sample metadata.

Example 2. A campaign using drop cameras.

The cameras in the drop camera were not turned off throughout a sampling
day. To save time, the annotator has created one EMObs file per field
day rather than creating one EMObs file for each deployment. They have
entered a value into the information field “OpCode” that is not used to
define the sample, therefore they do not need to include opcode in their
sample metadata. They have set a period start and end, and entered a
unique identifier into the period name for each deployment, therefore
they need to include a period column in their sample metadata.

Example 3. A campaign using stereo-DOVs.

The annotator has created one EMObs per site (six transects). They have
filled out the “OpCode” field in the information fields with the site
code. They have set a period start and end, and entered the transect
number in the period name (e.g. T1, T2, T3 …). As both opcode and period
name are needed to create a unique identifier for each sample, they need
to include both opcode and period column in their sample metadata.

It is very important that the opcode and period in the sample metadata
match EventMeasure exactly (case sensitive). Care should be taken when
entering the information fields and period names into EventMeasure, or
use the ‘skeleton’ EventMeasure measurement file generation feature in
EventMeasure (see the EventMeasure manual for instructions). Mismatches
will be flagged in CheckEM as missing sample metadata or missing
annotations.

### Column requirements

The required and optional columns to be included in the sample metadata
are listed in [Table 1.](#h.fh6r703cg36v) These are the same columns
required by
[GlobalArchive](https://www.google.com/url?q=https://globalarchive.org/&sa=D&source=editors&ust=1797578719999427&usg=AOvVaw0mjmnp-5UsFywGxaov1ixT).
If you are missing any required columns CheckEM will add the columns but
they will be blank and you will receive an error message (as shown in
[Figure 1](#h.7duqbkupnwcg)). Any errors in the metadata should be fixed
before proceeding. Additional columns with campaign specific information
can be added to the end of the sample metadata as required. An example
of a stereo-BRUV sample metadata file is given in [Table
2](#h.sw171m2ivdbp) and a google sheet version with examples for a
stereo-BRUV, stereo drop camera and stereo-DOV are available
[here](https://www.google.com/url?q=https://docs.google.com/spreadsheets/u/0/d/1BQbWKHUYnED91CrRS2f5wYNElTUBd4yl-4uWURZzW-A/edit&sa=D&source=editors&ust=1797578719999784&usg=AOvVaw35p9FOMKvESKpyOCVLxDXI).  
![](https://docs.google.com/docs-images-rt/AIpPl2AVB8J6evDSuBnhGdjBl9jSkUyV4coh5edbVp46YKgKPnEhTMO1Ni8JiCNmyRqzXevlbcVoiyaNMo_L0X_GYRlCtlYH6vxC-iwyWsaD4c0Xrvj3AeVd6I1ctHKEKx49cBUOA5jjvi9usO6wxdTV=s2048)  
![](https://docs.google.com/docs-images-rt/AIpPl2DCy3B8kM4qSr0NiMRWlBoz-vJ3e6vJKOwPPoYfCTiniyZO7PP1ckbFZk0FFQyCczhF0HIoR0qM0nb0ilzSIh5kj8dk8Rrd_T1tiAgOE0bKEaY6BYUWYiOfwbatCAjTcSOOCxZSoQxWJ70_ng=s2048)

###### Figure 1. Example of errors in sample metadata. 

These should be fixed before continuing.

### Metadata tips

- We recommended using the sample metadata template for new Campaigns to
  reduce data manipulation and re-formatting before uploading to CheckEM
  and
  [GlobalArchive](https://www.google.com/url?q=https://globalarchive.org/&sa=D&source=editors&ust=1797578720000402&usg=AOvVaw2tc-Ax71nJNOqTz7aG0A_4).

- If your longitude and latitude are not in the required format use a
  batch converter tool such as:
  [www.earthpoint.us](https://www.google.com/url?q=http://www.earthpoint.us&sa=D&source=editors&ust=1797578720000650&usg=AOvVaw0vwbbdsI5i_Zy1B4tCgbvQ).
  A free account can be requested if it is for educational purposes.

&nbsp;

- Errors in latitude and longitude will prevent CheckEM plotting the
  sample metadata and annotations spatially or determining the marine
  region of the samples.

- Beware - Excel will parse any recognisable date and time data into the
  computer’s system default format - which may not match the required
  format for the \$\_Metadata.csv.

&nbsp;

- You may think you have the date format correct, but if you open the
  file in Excel it will change the format!

##### Table 1. Column requirements for the \$\_Metadata.csv file. 

Transposed (rows for columns) for formatting convenience.

[TABLE]

##### Table 2. An example of the first five rows of a \$\_Metadata.csv file.

This is an example for a stereo-BRUVs campaign with additional backwards
facing cameras for habitat annotation where the sample is defined using
the opcode column only.

|  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
| opcode | latitude_dd | longitude_dd | date_time | site | location | status | depth_m | successful_count | successful_length | observer_count | observer_length | successful_habitat_forward | successful_habitat_backward | observer_habitat_forward | observer_habitat_backward |
| 35 | -34.1315 | 114.9236 | 2023-03-15T07:36:19+08:00 | Site 1 | South-west Corner | No-take | 39.6 | Yes | Yes | Hannah Williams | Gidget Mirrabelle | Yes | Yes | Hannah Williams | Hannah Williams |
| 5 | -34.1295 | 114.9292 | 2023-03-15T07:49:41+08:00 | Site 1 | South-west Corner | No-take | 42.7 | Yes | Yes | Hannah Williams | Gidget Mirrabelle | Yes | Yes | Hannah Williams | Hannah Williams |
| 26 | -34.1272 | 114.9284 | 2023-03-15T07:54:35+08:00 | Site 1 | South-west Corner | No-take | 36 | Yes | Yes | Gidget Mirrabelle | Hannah Williams | Yes | Yes | Hannah Williams | Hannah Williams |
| 23 | -34.1283 | 114.9189 | 2023-03-15T08:01:12+08:00 | Site 2 | South-west Corner | Fished | 41 | Yes | Yes | Gidget Mirrabelle | Hannah Williams | Yes | Yes | Hannah Williams | Hannah Williams |
| 29 | -34.1229 | 114.9105 | 2023-03-15T08:07:51+08:00 | Site 2 | South-west Corner | Fished | 42.6 | Yes | Yes | Levi Peters | Gidget Mirrabelle | Yes | Yes | Hannah Williams | Hannah Williams |

## 

## Annotation data

There are two types of annotation formats that you can upload to
CheckEM: EventMeasure database outputs or “Generic” files. An
EventMeasure database upload requires the user to have access to
EventMeasure and the EMObs created during annotation. A “Generic” upload
is a much simpler format and allows users who haven’t used EventMeasure
to QC their annotation data.

We recommend using the EventMeasure upload if the EMObs files are
available and up to date. There are more assessments possible with an
EventMeasure upload than with a “Generic” upload. If you have used
EventMeasure software to annotate your samples but have made corrections
on the exported data (e.g. in Excel), this corrected data is now the
true copy of the data and you should import your data as “Generic”
annotation files.

The opcode and period names in the annotation data must exactly
match the names in the sample metadata if they are [required to define a
sample](#h.wjfyd0jby6r9).

CheckEM can assess multiple campaigns at a time but can only handle one
type of [annotation data format](#h.ufkr7l482piq).

### EventMeasure Database Output

Before exporting an EventMeasure database output you should make sure
that all your EMObs are in one folder, and you know where that folder is
saved on your computer/harddrive/network, note down how many EMObs files
are within this folder. We suggest that you export one database output
per Campaign (e.g. keep a separate folder of EMObs for each Campaign).

You should also create a new folder where you would like to save the
outputs to.

#### Generating database output from EventMeasure

- Open EventMeasure
- Go to Program
- Generate database output ([Figure 2](#h.3n86jfrz6zsk)).

![](https://docs.google.com/docs-images-rt/AIpPl2DMnLkDbABd9NvYBcu1mczIYK2-EpbMeYWarasvmUE_SK5s1REQ_YZMunhTY5x7aeDMQAYX7CG2lWJzAXCG0aQgr-TEdZ-YqGvUr5WYdF0KRQrzU6ItZM7CKrtrFSByIrcZUUle7akgF4e9AsP52rsESkhjghbpkmIbzmM=s2048)

###### Figure 2. Generating database output from EventMeasure. 

- Add the directory where your EMObs from one campaign are saved in the
  Input file directory ([Figure 3](#h.9tv7fgjdqsx4)).
- Add the directory where you would like to save the database outputs to
  in the Output file directory ([Figure 3](#h.9tv7fgjdqsx4)).
- Add the CampaignID as the Base name (ensure this is spelt exactly the
  same as the CampaignID prefix of the metadata file ([Figure
  3](#h.9tv7fgjdqsx4)).

![](https://docs.google.com/docs-images-rt/AIpPl2CtDBTJ7XSxOs2I57VkifRmEj_BVXFeRI17TTGUQw10dQbofPQulkkUgwlWkOFdSOlBP6Bgy2YlS6T3DKSBhyhE1FXBLKcx19H4lvX3IKySQMJF_fB-Zr9WkXM-xrF7Kdzcd4PlGodP-bqHkT7bC2WtmE86YCjIVnz_8Ws=s2048)

###### Figure 3. Example settings to export database output from EventMeasure. 

- Click Process
- Check the summary table that the correct number of EMObs have been
  used (it should equal the number of EMObs in the input file directory)
  and that there are no errors shown. The summary table should look like
  the following screenshot ([Figure 4](#h.9tgyxjcnhdc0)).

![](https://docs.google.com/docs-images-rt/AIpPl2Cevhxk2YzUhM2K2nkXczjUx47txzrDoTiARxmEBrMCVADKBSyvIo5ZZch2SIZ_R8tmSL4HOFmja_STNDRqVB002LREwNS2Puome9vjDv_XX-PF9S4CZ25F1fNlCv_5-Qxy7xlg6PoqXy0YjEhXZ4F6R95Fo1ctObvXR4o=s2048)

###### Figure 4. Example summary whilst exporting database output from EventMeasure. 

- Navigate to the Output file directory in your file explorer. You will
  see the eight files exported from EventMeasure for the first campaign
  ([Figure 5](#h.en6444d0r1m)). Repeat the above process for each
  campaign you would like to assess in CheckEM.

![](https://docs.google.com/docs-images-rt/AIpPl2D1xLJmjLVGPGBZM-_F2yunLnRU_8SHGn4E23US5-AgMmbr-aP-BeqGGXIMWNy0sW2ejnWSqMvR0v5jD-ceHj7nuc65LHkJb2Df4fBYX2x4KcrMP1_l9FyJbPWKTGXAtD0joO39-_hzO8YiEX148gtiFarnxlY_nhGN=s2048)

###### Figure 5. Example database output from EventMeasure. 

The files needed for an EventMeasure upload to CheckEM are:

- \$\_3DPoints.txt
- \$\_Lengths.txt
- \$\_Period.txt
- \$\_Points.txt

### “Generic” annotation data

If you do not use EventMeasure or have historical data that predates
EventMeasure or you have made changes to data or corrected errors
outside of the annotation files and this changed data is now the true
copy of the data (e.g. in excel) you will have to import “Generic”
files.

The files needed for a “Generic” upload are:

- \$\_Count.csv
- \$\_Length.csv

The column requirements for the \$\_Count.csv and the \$\_Length.csv
file are in [Tables 3](#h.1y72e095hl05) and
[4](#h.81oe516wq3tx) respectively. Examples of the \$\_Count.csv and the
\$\_Length.csv file are given in [Tables 5](#h.yx0ul3lgihen) and
[6](#h.97vezkwq4z5h) respectively.

##### Table 3. Column requirements for the \$\_Count.csv file.

Transposed (rows for columns) for formatting convenience.

[TABLE]

##### Table 4. Column requirements for the \$\_Length.csv file.

Transposed (rows for columns) for formatting convenience.

[TABLE]

##### Table 5. First 5 rows of a  \$\_Count.csv file for an example stereo-BRUVs campaign.

|        |              |            |             |       |       |          |
|--------|--------------|------------|-------------|-------|-------|----------|
| opcode | family       | genus      | species     | count | stage | code     |
| NCB606 | Nemipteridae | Pentapodus | porosus     | 2     | AD    | 37347007 |
| NCB606 | Labridae     | Coris      | caudimacula | 3     | AD    | 37384092 |
| NCB606 | Nemipteridae | Pentapodus | porosus     | 2     | AD    | 37347007 |
| NCB607 | Nemipteridae | Pentapodus | porosus     | 3     | AD    | 37347007 |
| NCB607 | Labridae     | Coris      | caudimacula | 10    | AD    | 37384092 |

##### Table 6. First 5 rows of a  \$\_Length.csv file for an example stereo-BRUVs campaign.

|        |              |            |             |       |           |       |          |
|--------|--------------|------------|-------------|-------|-----------|-------|----------|
| opcode | family       | genus      | species     | count | length_mm | stage | code     |
| NCB606 | Nemipteridae | Pentapodus | porosus     | 1     | 150       | AD    | 37347007 |
| NCB606 | Nemipteridae | Pentapodus | porosus     | 1     | 140       | AD    | 37347007 |
| NCB606 | Labridae     | Coris      | caudimacula | 1     | 190       | AD    | 37384092 |
| NCB606 | Labridae     | Coris      | caudimacula | 1     | 180       | AD    | 37384092 |
| NCB606 | Labridae     | Coris      | caudimacula | 1     | 165       | AD    | 37384092 |

# Uploading data

## Privacy

CheckEM does not save any data that is uploaded. Once the application is
closed or refreshed all uploaded data will be erased from the
applications memory. All uploaded data remains the property of the user.

## How to upload

- Navigate to
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797578720060456&usg=AOvVaw1cSUGJk5p2-CWEiovvnUs3).
  We recommend using Google Chrome.

### Setting the format of uploads

- On the Upload data tab, fill out the Format of data box ([Figure
  6](#h.25xg9v1ym5u2)):

&nbsp;

- Type of upload: If you are uploading unedited data from EventMeasure
  choose EventMeasure, otherwise choose Generic (Generic is not
  available for transect campaigns at the time of writing). For more
  information on types of upload see [Annotation data](#h.ufkr7l482piq).
- Type of method: If you are uploading data from a stationary sampling
  platform choose a single point (this will calculate MaxNs) sampling
  method. If you are uploading data from a transect based sampling
  method (e.g. stereo-DOVs or ROVs) choose transect (will not calculate
  MaxNs).

&nbsp;

- If you choose a single point method, you will then be asked if you
  used MaxN by stage. Choose Yes or No.

&nbsp;

- Did you measure fish? If you are uploading length data choose Yes, if
  you did not measure fish or are not uploading length data choose No.
- How did you record the sample name: The options for this question will
  depend on the type of method chosen (single point: either opcode OR
  period, transect: either period OR opcode and period). Choose the
  column names used in EventMeasure or the “Generic” files to identify a
  sample. See [defining a sample](#h.wjfyd0jby6r9) for more information.
- Did you use periods? You will only be asked this question if you are
  uploading single point data that uses opcodes to define the sample. If
  you used periods to standardise the sampling duration (e.g. To ensure
  each stereo-BRUV deployment was 60 minutes long) then choose Yes
  otherwise choose No.

&nbsp;

- Once you have answered the above questions click on the ‘Select
  directory…’ box.
- Navigate to the folder/directory where you have saved your sample
  metadata and annotation files. CheckEM requires the sample metadata
  and chosen annotation files (EventMeasure or “Generic”) to be located
  in one folder.

![](https://docs.google.com/docs-images-rt/AIpPl2Bt_TDfUOvsMebvfv6r7DRr1oNYjFN_li0OKUhjBj_e6no7GbhiXEGBWdEu_Fz9w79sHW3YtR-oi-IEV6AStviuW3yiw5agFqi_0qQOO2RwdedTlj7KuvptZC2OhPysPS0ViloMYuGzO2odm2PJ=s2048)

###### Figure 6. Setting the format of data to be uploaded. 

### Setting the life history information and spatial zoning to use

- On the Upload data tab, fill out the Life history information… box
  ([Figure 7](#h.gj3os4qt21le)):

&nbsp;

- Keep or generate ‘status’ column: If you have filled out the status
  column correctly you can keep the status column, or you can choose to
  generate the column based on the shapefiles hosted in CheckEM
  (caution: there are some known issues in CAPAD and the WDPA, we
  suggest using the uploaded status column).
- Life history and regions: Choose the Australian life history sheet
  based on the Codes for Australian Aquatic Biota (CAAB) or the Global
  list based on fishbase and the World Register of Marine Species
  (WoRMS). The Australian list uses the CAAB distributions but at
  [Australia’s marine
  bioregion](https://www.google.com/url?q=https://www.imosoceanreport.org.au/australias-oceans/&sa=D&source=editors&ust=1797578720063348&usg=AOvVaw3UZpMDhNegefk7pzxcVMlo) scale,
  the global list uses the fishbase distributions at the [Food and
  Agriculture Organisation of the United Nations Major Fishing
  Areas](https://www.google.com/url?q=https://www.fao.org/fishery/en/area/search&sa=D&source=editors&ust=1797578720063558&usg=AOvVaw2MhLe_jEjHJ8shYiQchgud) scale.
- Marine region for your data: Once you have chosen if you want to use
  the Australian or Global marine regions, you need to choose if you
  require one marine region per campaign or a marine region per sample.
  If your data crosses multiple marine regions (e.g. entire West Coast
  of Australia or Multiple Countries) you should choose a marine region
  per sample.

![](https://docs.google.com/docs-images-rt/AIpPl2CYICRA6GwsdF5XM_094eVSjfznFM6e--u21jbQBpkKiqqNNGRvrEChf98Y5Mxb4zLj11uz_i3orCxT98sVR2ja30YQnCPwnpkZu5ws8okHlZObS1gJ2e-7afagDcodQHwm2pAjIuE5hnWgLpzE=s2048)

###### Figure 7. Setting the life history information to use. 

- You can check that the upload and marine regions have worked by
  inspecting the preview of the sample metadata. A new
  marine_region column will be in your metadata. This column will be
  used to identify species that have not been observed in that marine
  region before ([Figure 8](#h.movg72nunsge)).

![](https://docs.google.com/docs-images-rt/AIpPl2C2Ey37lzys6y0ITwdwN-ptgjPKaCbjlqV_IrZSutWAcXCp5aMjvkpI4JxxmHb3QM99bUMboXb24HxlwplyRhk7MO1IIrnoc-6k80VTOQlsDSuCybEJ-kQMkgoeXL-A86wAEHvKsytqDWmxh_3WQO0XRBBybvrJ9dW6TiU=s2048)

###### Figure 8. Sample metadata preview in CheckEM. 

- If you are missing any required columns in the sample metadata CheckEM
  will add the columns but they will be blank and you will receive an
  error message (as shown in [Figure 1](#h.7duqbkupnwcg)). Any errors in
  the metadata should be fixed before proceeding.
- If you haven’t received any error messages you are now ready to start
  checking your data.

# Reading the QC assessments

Each QC assessment in CheckEM is displayed in a coloured box. CheckEM
uses a ‘traffic light’ system to colour the boxes which allows users to
easily identify issues that need their attention.

The colours correspond to:

- Blue: General information (e.g. the number of samples or fish
  observed).
- Green: Passed the QC assessment (e.g. zero samples are missing
  metadata).
- Orange: Should be reviewed, possibly not a problem (e.g. a sample in
  the sample metadata is missing fish).
- Red: Did not pass the assessment and needs to be reviewed (e.g. fish
  outside of the predefined range).

We suggest clicking through the tabs on the left hand side of the
application and checking each of the QC assessment boxes:

- Check Metadata & periods → 
- Create & check MaxN (only displayed if uploading [single
  point](#h.ao5aur3s85f6) data) → 
- Check length & 3D points → 
- Compare MaxN & length (only displayed if uploading [single
  point](#h.ao5aur3s85f6) data) → 
- Create & check mass

Most QC boxes can be clicked, which will display a box detailing more
information, see [Figure 9](#h.pey92iuuxn2c) for an example. The further
information can be downloaded by clicking the Download as csv button (or
[download all errors](#h.syon0cvqjqe1) at once on the Download data and
QC score tab).

![](https://docs.google.com/docs-images-rt/AIpPl2B9fIzVV7wIPKCq7_-brQ9u71X9CiLuiMXbZg-qnRAnyqj8QR6FveDbGHn2apwLVAHIHVQ_mU9lKj-S3J6D4MNLl9nQ9W-u940u-bl_YBi0QEviBWgKkcc68wN1VIdHSagJu8LtuRf9hiFwI7Rg-RWXlN74gb9mcrcf=s2048)

###### Figure 9. Example of more detail that is shown when clicking a QC assessment box.

In this example the “Species names updated” box was clicked.

In the following sections we describe each of the QC assessments on each
tab. Not every QC assessment is appropriate for each sampling method
(point or transect) or for each type of upload (EventMeasure or
“Generic), [Table 7](#h.7c7r7klszicl), [Table 8](#h.5g3g9b6y60uf),
[Table 9](#h.jdmf1imk5sgs) and [Table 10](#h.y8ygzc6x24yd) indicate if
the QC assessment is performed for each sampling method and type of
upload.

## Check Metadata & Periods

On the Check Metadata & periods tab up to 14 QC assessment boxes will be
displayed (the number is dependent on the selections made on the upload
tab, [Figure 10](#h.5615kn2qsxx)). Each assessment is described in
[Table 7](#h.7c7r7klszicl). A map of the sample metadata is displayed
([Figure 11](#h.j9mrkyjm7las)) to allow users to conduct a visual check
of the distribution of samples (make sure none are on land or in a
different hemisphere). Samples that have been identified as being on
land will be displayed in orange. Clicking on the marker icon will
display a pop-up of the metadata for that sample). For Australian
datasets the spatial zoning will also be displayed, clicking on the
polygons will display the type and IUCN category of the zone (e.g.
National Park (IUCN II), Multiple Use (IUCN VI) etc.).

![](https://docs.google.com/docs-images-rt/AIpPl2ADDwjGE-p6rTrxiXi6vQUZReyPzlOesPVyR7T13AqIz-ANs_kTQHzc5ldjo5O2GZW3HSbVFi0N-RoJPOOtmHqy6f2Yg8PsmfS4VauWEV99uSxxlxwKIwEOYO3B0Lind6ZgWbem1Vcsc0etag=s2048)

###### Figure 10. Screenshot from the Check Metadata & periods tab showing the QC assessments.

In this example a stereo-BRUvs campaign that used periods to define the
sampling duration was uploaded using EventMeasure database outputs.

![](https://docs.google.com/docs-images-rt/AIpPl2BDkUgZWfN7k98oXT4VF1AbWCdLKkgwPK6RjCIQhIaced7osdojSg4u5afWgfTisFFU3gVjbnJOLx7NDengKDVDdjB26fzmdqDQypJDZjPOBrziJUOOlrTGsHBP92lrlxloRtE1TF6TKQBHE6-cK3E0x4Qe8I1RpkjEd6U=s2048)

###### Figure 11. Screenshot from the Check Metadata & periods tab of a map.

### Sample Metadata Score

The Sample metadata score indicates if your sample metadata meets the
criteria outlined in the formatting requirements. For example if you
have a dataset with 50 samples, and you are missing the depth
information for 10 samples (the cells are blank) you will receive a
score of 80% (as only 80% of your sample metadata includes all the
necessary metadata).

![](https://docs.google.com/docs-images-rt/AIpPl2Aj-DnS3V_Wd2KVs1Kp-sxmAeATvE9hY3jdkWZqA7Ik29B40C5FJM6cwwQaGqWpFs7Mwpgyk1xk2-znww6LLW78bsH_11XBbVWZ92IuVtM55XpxeoFIxk59bB35R54L7cZXv3f5NnjEZ0izrbgj_NWX6NQjr-jizfKc6oo=s2048)

##### Table 7. QC assessments on the Metadata tab.

[TABLE]

## Create & Check MaxN (point methods only)

On the Create & Check MaxN tab up to five QC assessment boxes will be
displayed (the number is dependent on the selections made on the upload
tab, [Figure 12](#h.sgdyw9905wlc)). Each assessment is described in
[Table 8](#h.5g3g9b6y60uf).

A plot of the 15 most abundant species is created ([Figure
12](#h.sgdyw9905wlc)), the number can be changed using the Species to
plot number input. CheckEM also creates a spatial ‘bubble-plot’ for each
species, with a circle for each sample, the bigger the sample the higher
the abundance at that sample ([Figure 13](#h.xn4rmmtj7qnu)). Hovering
over the circle will display the MaxN for that sample. To update the
species plotted choose a new one in the dropdown (the dropdown is
ordered by total abundance with the most abundant species appearing
first in the dropdown) above the map.

The species dropdown will also update the four bar plots showing the
average abundance per sample for each status, location and site (taken
from the sample metadata) and zone (from the spatial zoning chosen on
the upload tab).

![](https://docs.google.com/docs-images-rt/AIpPl2C9nVnzJu5ry9JX0Z2yJpCtnEUy7KEx_XNCxI4qEZGL8pRIMzvy8yqmx4YqmK79TTLUswm7Czb73pUwy3ZGX7eaIc1tdzioME0uCYGLojvpIQxnWQY_DFfOTubkX6XA_kumzJ-njCyEaDJbJOJuWFkkqpjsb0XjIITkZ4w=s2048)

###### Figure 12. Screenshot from the Create & Check MaxN tab showing the QC assessments.

In this example a stereo-BRUvs campaign that used periods to define the
sampling duration was uploaded using EventMeasure database outputs.

![](https://docs.google.com/docs-images-rt/AIpPl2DvFiCVB7U9IiWyX8bDzaNzLHwwRKx78DpGBoUmKsPE6uRDfGx6cpWBVh_81VuI3JouInc2Ocwss0R5nuukUeCejanu1Iri7pCilUXpg_3jZgLwgc0xGoi_S5YZT84j9mldPpsASzqe8K7w1zBqoIBihGePsp0C8hh4qeg=s2048)

###### Figure 13. Screenshot from the Create & Check MaxN tab showing the spatial and status plot.

##### Table 8. QC assessments on the MaxN tab.

[TABLE]

## Check Length & 3D points

On the Check Length & 3D points tab up to 14 QC assessment boxes will be
displayed (the number is dependent on the selections made on the upload
tab, [Figure 13](#h.xn4rmmtj7qnu)). Each assessment is described in
[Table 9](#h.jdmf1imk5sgs).

CheckEM creates a length histogram for each species, with a vertical
line for the maximum length listed on FishBase (if available) and 15%
and 85% of this value for analysts to visualise the length distribution
of each species and identify any abnormalities in the length data
([Figure 15](#h.kqidizgz9wue)). To update the species plotted choose a
new one in the dropdown (the dropdown is ordered by total abundance,
with the most abundant species appearing first in the dropdown) above
the histogram. Another histogram faceted by status is created to see if
this pattern is consistent inside and outside of no-take areas.

The species dropdown will also update the two box plots showing the
length for each status (taken from the sample metadata) and zone (from
the spatial zoning chosen on the upload tab).

![](https://docs.google.com/docs-images-rt/AIpPl2DdNcbWg0z0FvlO4GXI87xvBZHOGiZKjzAFru9HqmAYEY7bFTTFCgJq-D_SAfk3Ca6j4P5ytAJfmKL6OywobT-v8K5WOdHzr9NjrKlC4pwqAVOwyIlJf-mEE4WkqywxtrzakvYgSAdWsDevjRWc=s2048)

###### Figure 14. Screenshot from the Check Length & 3D points tab showing the QC assessments.

In this example a stereo-BRUvs campaign was uploaded using EventMeasure
database outputs.

![](https://docs.google.com/docs-images-rt/AIpPl2AH0keLESKAeQ-NL5b70Pl9nBs0U-cFVAa8A0E04sQe1k9vD9XYyw4P314dBWQjNXmvmsuYooCtVou_Wb1fWEF1Fina80jxJeHM0lpGftCZb6BtkzbkwmISm_eEGdrAuqjiok5aJnQmLTzdgX3I9vfXpyZ5UB8g6MuDfHQ=s2048)

###### Figure 15. Screenshot from the Check Length & 3D points tab showing an example length histogram.

##### Table 9. QC assessments on the Length tab.

[TABLE]

## Compare MaxN & length (point methods only)

We recommend the [length measurement procedures outlined in the field
and video annotation guide for
stereo-BRUVs](https://www.google.com/url?q=https://benthic-bruvs-field-manual.github.io/image-annotations%23body-size-measurements&sa=D&source=editors&ust=1797578720107773&usg=AOvVaw0tAPG1H9M4d7vZqmUCyJFA) for
all stereo-video methods where MaxN is used. The guide outlines that if
fish cannot be measured, a 3D point measurement may be used for
annotation, which records the 3D location of the fish to ensure it is
within the sampling area. To create a relative abundance metric
standardised to a consistent sample area, abundance should be summed
from the lengths and 3D points at the MaxN for each species. Therefore
it is important to check if the MaxN for each species in each sample is
equal to the sum of the length measurements and the 3D points.

On the Compare MaxN & length tab up to three QC assessment boxes will be
displayed (the number is dependent on the selections made on the upload
tab, [Figure 16](#h.smx6o8a5j31k)). Each assessment is described in
[Table 10](#h.y8ygzc6x24yd).

The first plot compares the MaxN to the number of measurements (length
measurements + 3D point measurements) by plotting the MaxN of each
species from each sample against the number of length measurements
([Figure 16](#h.smx6o8a5j31k)). Each dot represents a species in a
sample, if the MaxN = the number of length measurements the dot will be
on the red line. If a dot is below the red line the MaxN is greater than
the number of length measurements and if the dot is above the line there
are more length measurements than the MaxN for that species in that
sample.

Arguably the most important data from stereo-video data is the length
measurements, it allows you to estimate age, biomass or fishing
pressure. The second plot visualises the ratio of length measurements to
3D point measurements for each sample ([Figure 17](#h.qm0x0hh1elfl)).
The green segment of the bar represents the number of length
measurements, the blue represents the number of 3D points, the pink
represents individuals in the MaxN that were not measured. A \* denotes
a sample where the sum of the length measurements and 3D points is
greater than the MaxN. If you are following the [length measurement
procedures outlined in the field and video annotation guide for
stereo-BRUVs](https://www.google.com/url?q=https://benthic-bruvs-field-manual.github.io/image-annotations%23body-size-measurements&sa=D&source=editors&ust=1797578720108653&usg=AOvVaw2sImU_4wce2o2bjrqYQutz) these
any MaxNs that haven’t been measured should be, and any excess
measurements should be removed.  A similar plot displaying the same data
but as a proportion is displayed to easily compare if there are any
differences in the ratio of length measurements to 3D points across the
samples ([Figure 18](#h.60uhk3e92apz)). An option to facet the plots by
observer_length is available to investigate if the proportion of length
measurements to 3D points differs between length analysts.

The above three plots are available for each species in the campaign.
Use the dropdown to select a species.

![](https://docs.google.com/docs-images-rt/AIpPl2A1O5fPOD57JRdMMqZ8id7-ZBu_TqZEME7HIU9bDzQCmmHVsB9r8xjAiAJrp_Bas7AhhZPpmg25psjcLyaJTOPRjk2mK3IH1xbf0siuZ6IaVbEctzeiCG15uPRLLpL0bM7x6s6VSG6a2RgDKIXABVMUFlRcnNnYsK2RErE=s2048)

###### Figure 16. Screenshot from the Compare MaxN and length tab showing the QC assessments.

In this example a stereo-BRUvs campaign was uploaded using EventMeasure
database outputs.

![](https://docs.google.com/docs-images-rt/AIpPl2AjwrqUv1bntYrbF54fOrNh5KuLXcZgFu-THfdAIu7Kvlug6ygvu_ezZ8S1Cwg_LjYjXIa5-_cZXYFr-gA4CSxFCt2a_anMrZMVPlPjaSRejMYD1SHBLzXlLYFl4D5kbg0TTq32JeMbOPouOX9LKkW90WlNVJsTw6ub=s2048)

###### Figure 17. Screenshot from the Compare MaxN and length tab showing the length measurements versus 3D points plot.

In this example a stereo-BRUvs campaign was uploaded using EventMeasure
database outputs.

![](https://docs.google.com/docs-images-rt/AIpPl2BMGN6guvpvnlsPjHs8hOmiSatLiYHTep2MG_rf1g348OeEgVhcNLH_6CDqZ0bUteDJ9OEEcSNnV-r61dL-NvKGZo2gsqEzt5RGJVV_bLwjPT0SPKBeE0k-f6vLC8LxbEQ2ONl_LabrnijdBqIarBBLiKcZFMEsPfX-5BM=s2048)

###### Figure 18. Screenshot from the Compare MaxN and length tab showing the length measurements versus 3D points as a proportion plot.

##### Table 10. QC assessments on the Compare count and length tab.

[TABLE]

# Downloading Data and QC score

Once you are ready to download a report of all the ‘errors’ (or the
final ‘cleaned’ data), add a project name ([Figure
19](#h.vvgvj7apac6b)).

![](https://docs.google.com/docs-images-rt/AIpPl2AQRMazRBORmRzb19dFx5AyWRb87SpaOsTNyFWFbBnfHlaXjx4Ft1pVdX-9p_Dr74TRIp03J629kZWteetI8DwPiIi33y6it8Sg-iPT0YOEPoKRBgRy17Mni0WCw_Y3FfeKbCtIwMjizGhw5ZPHLveaFyCR2K5KVwKI=s2048)

###### Figure 19. Adding a project name.

## Downloading report of all potential ‘errors’

A report of all potential errors is available to download. Before
downloading the ‘error’ report, you need to set some limits, the limits
will depend on what type of sampling method you have used and if you
have used periods to define the sampling duration ([Figure
20](#h.4ml08tt41gyp)). For example, for a single point campaign, using
EventMeasure exports, that has used periods to define the sampling
duration you will need to set the correct period time, the acceptable
range limit, the RMS limit and the precision:length ratio limit. Once
you have entered the limits, click the download all errors in the EMObs
button to download a CSV file of all the potential errors. The list is
ordered by opcode and period so analysts can fix the issues in one EMObs
at a time. Once you have edited the EMObs or generic data to fix up the
errors, we recommend running the data through CheckEM once more to
ensure you have removed all the errors.

![](https://docs.google.com/docs-images-rt/AIpPl2Bl5W6O3ZJjJYtU-QqiGJNP8zPRuv5jjiXG2M_qhptZ5KuPly3JtF_MC16icO8BHhNgEPFHVr57F5kmJYBrnyEbhPIIvtLmIATPa2OZIdaD9ntmWTzzjvyos0d7bcPLNyj2QyDQExbcZaPCL0Gs__NWAPHS6bI6kBwS=s2048)

###### Figure 20. Setting the limits to download all potential errors.

## Downloading final data

Once you are happy that you have tidied the data and double checked all
the errors have been fixed as much as you can outside of CheckEM, you
can download the formatted data. Although we recommend fixing the data
outside of CheckEM, you can use CheckEM to remove some “errors”, for
example species that haven’t been observed in the area before or filter
out length measurements that are too small or too big (based on the
FishBase maximum sizes). Filtering out these errors is turned off by
default, to filter them out you need to check the checkbox next to the
error you would like to remove ([Figure 21](#h.a8essdunnb71)).

The default download in CheckEM adds zeros for every species for every
sample that it was not present in. If the default is selected, the files
downloaded will have the sample metadata included in them e.g. the
count.csv file downloaded will have the count columns as well as the
sample metadata columns. If adding the zeros is not selected, the sample
metadata file will be downloaded as a separate csv file.

Clicking the Download all files button will download a zip file
containing files for each campaign that was uploaded.

![](https://docs.google.com/docs-images-rt/AIpPl2Du9RWUElYNs0VxZ5gOk_xXpB0rwv5eE5yQ9HUrl7Di0oHVo9yHLZ0N0ejO5myPCJqs4NOOgT0GBW6x_hB-EteIsoqFJOZfZz65T7YP8xVOkOyc5EE6zbE4nPnCrGBoX5--2HC2xo4z82RvPgQc7DFd8QUElMSGPNPRGGQ=s2048)

###### Figure 21. Setting the errors to remove from the final downloaded data.

## Quality Control Score

The quality control score infographic is a quick and easy way to
visualise your data against five key QC assessments. This is only
available for single point uploads, with transect based uploads coming
soon. We have chosen the five assessments that we think are the most
important. The five scores are defined below:

- The Sample metadata score indicates if your sample metadata meets the
  criteria outlined in the formatting requirements. For example if you
  have a dataset with 50 samples, and you are missing the depth
  information for 10 samples (the cells are blank) you will receive a
  score of 80% (as only 80% of your sample metadata includes all the
  necessary metadata).

![](https://docs.google.com/docs-images-rt/AIpPl2BZ0SkFWcnafXJY1pKY9xxPUrM6zwfmxAlQE0PeezrIFA3QiciU0WltHhtfOtQ_FBy5rySqEowIVqz7NUKqKu3ffElUjZXtHXK4qj_tb3BVmTB09qbBJNgHefXjlPwlAwDbCaYotfVS8O-m1AtaLyLF-9uxLMLYO_3z=s2048)

- The Count score indicates if all the samples in your count data have a
  match in the sample metadata. For example if you have a count dataset
  with 10 samples, and three samples do not have a match in the metadata
  because (they are misspelt) you will receive a score of 70% (as only
  70% of your count data matches the sample metadata). Matching the
  sample metadata is important because you need to be able to match both
  datasets together to analyse patterns in depth, no-take status or
  locations.

![](https://docs.google.com/docs-images-rt/AIpPl2BAkQB1boys-l4ezH_uKJRZQvS6oejNMQFaw9Ur6jeyF_IGRy8Sf1sQWu-qNiRS2QpUyjxlmw0PTtUfCXyApGvhQgla17VUdbpzWriMQ75XUKFP-HdDhDi-rla23bvajGYoIlRW5FUorM-c07fLYg7f4AJM1OeXqpvpFw4=s2048)

- The Count vs. length score indicates if the MaxNs are equal to the
  number of length measurements + number of 3D point measurements. A
  score of 100% indicates that every individual at the time of MaxN has
  been length measured or 3D pointed once. A score of 0% means that
  there are either too many or not enough length measurements compared
  to the MaxN.

![](https://docs.google.com/docs-images-rt/AIpPl2Dgp69eXjnF7QUfcb6doeeZhq2hjkc14QixpQcK9zL71BmcLdOwBDiM0khoIUPVnbQJt4cCkuEscUAsFf3cFeJmjR2tOGWGGsbtLtpPPAx2YRG4Lx0C35RlnVfZ9u8ZhXi_yKI5VTd7Bu97Dhp5736_ko_9e61prD_maD4=s2048)

- The % Length score indicates the proportion of measurements that have
  a value in length. If you have not used 3D points to ensure that every
  individual at the time of MaxN has been accounted for then ignore this
  check. If you have, we suggest aiming for a score above 70%, a score
  below this could indicate low visibility, habitat obstruction or other
  issues preventing length measurements and should be investigated. If
  you upload “generic” data you will not have this segment present in
  the QC plot.

![](https://docs.google.com/docs-images-rt/AIpPl2CNDkr99JnMb1C-DFhrPmHPuao7aDXzJT7tn391X9g6NRnJ_YT4w0yHd-uCxYSsxXN6-DKlU4nl7KK69yFLx0qqxBkD_dYVCS7MYxOT0aeu5kkZsVXKWCuLmmMm9dxYKdLP2IFGmgpix-Yz5oqMCvN-i89s8LWeTxot-n0=s2048)

- The Length score if all the samples in your length data have a match
  in the sample metadata. For example if you have a length dataset with
  10 samples, and three samples do not have a match in the metadata
  because (they are misspelt) you will receive a score of 70% (as only
  70% of your length data matches the sample metadata). Matching the
  sample metadata is important because you need to be able to match both
  datasets together to analyse patterns in depth, no-take status or
  locations.

![](https://docs.google.com/docs-images-rt/AIpPl2A_UTW9vkx7UCxRTQQx0KjzstiUzxa3T7j_d1DWt9mzzjllaZbKqiRxZquePxOiHqHN_vacZBg5iJ6reCY9acXo64OSN5nKluQ7q1hUh0TkdZDof0Y7dAcMSOb9VFD-VuMDNgg0rWHg1Epu6AaiAas2K_e0d2QlPBkq3qE=s2048)

Three example quality control score plots are shown below ([Figure
22](#h.10r4cxe43pto)). In example A and C the user has uploaded sample
metadata where every row is formatted correctly and is not missing data.
In example B 96.7% of the samples in the sample metadata have all the
required information. The solid green line represents the score users
should aim for, in example A and C this goal is met, in example B the
goal is not met.

In example A and B, every sample in the count data has a match in the
sample metadata. In example B, only 99.14% of samples in the count data
have a match in the sample metadata. The solid yellow line represents
the score users should aim for.

In all examples, the user has uploaded data where a MaxN does not equal
the number of measurements, therefore they have not received a score of
100% for Count vs. Length and the segment is below the solid orange
line.

In example A, 71.53% of the measurements have length, this is above the
goal of 70%. In example B, only 59.57 of measurements had length, this
is below the target of 70%. The dark blue segment is not included in
example C because it is a “generic” upload (does not have 3D points).

In example A and C, every sample in the length data has a match in the
sample metadata (light blue segment). In example B, 99.66% of samples in
the length data have a match in the sample metadata. The solid light
blue line represents the score users should aim for.

![](https://docs.google.com/docs-images-rt/AIpPl2Ah6ORmKMRwv9LcNam2b1zzGEo8jJkLI3cQI2LlQXHTMQnBflCeUvWfwLEAS_-r5FN0W9Vj3B1BB7pIEUiP6-qObby5I8112PMZaZIEIOoJbW0djQ0X4BQ-PYjqXouDsooonsSoR2VCt7oZhsCMrq8llXrTfiNFlxvTVTo=s2048)

###### Figure 22. Example Quality Control Score plots.

The five quality control assessments are shown as different segments of
the circle. The solid lines in each segment represent the target for
that quality control assessment.

# Editing Maximum Lengths of Fish Species

CheckEM uses maximum lengths for fish species from FishBase, sometimes
this length is smaller than that listed on [Fishes of
Australia](https://www.google.com/url?q=https://fishesofaustralia.net.au/&sa=D&source=editors&ust=1797578720118940&usg=AOvVaw24UjSUQc2Hng97UBzVRUzQ) or
other reputable sources. A google form is hosted in CheckEM to collect
information on maximum lengths that are greater than those on FishBase.
The form is available through the CheckEM tab Exit maximum lengths or
through [this
link](https://www.google.com/url?q=https://docs.google.com/forms/d/e/1FAIpQLSfDIxlLuxzdsXgWtdp6YI8s_LxpFLANnSHDnk9Io5USOyKGrQ/viewform&sa=D&source=editors&ust=1797578720119229&usg=AOvVaw3mmW1o8Sw3krucz5Ejpi4x).
To fill out the form you will need the Family, Genus and Species of the
fish species to update, the new maximum length (in centimetres), the
type of length measure (e.g. Total Length or Fork Length) and a link to
the source material ([Figure 23](#h.v640ezri2eb0)). Any maximum lengths
submitted will not be immediately reflected in CheckEM and will go
through a verification process.

###### Figure 23. The form to edit species maximum lengths.![](https://docs.google.com/docs-images-rt/AIpPl2BEndWg6Laabylv9IsRc4d1VjOtUjYHm6QKe4hYSwJzXKdYNxxcrY53YJdNGk77IdDH4VC3NbUUEwK5EkvFeQA6RLoUJFAEqrE4DO9GQWNxGuPSLAnYVLuz4YNx4zu1qdqkMl9K2I2sWw-v3ux6q_BTuwA3B9plVC7IcN4=s2048)

# Feedback

Our development process has been heavily influenced by user feedback. We
strongly encourage and incorporate feedback on CheckEM, a feedback form
is available on the Feedback tab in CheckEM ([Figure
24](#h.450i5gf5cbf6)) or through this
[link](https://www.google.com/url?q=https://forms.gle/vMjymdYaEpMDvUYM8&sa=D&source=editors&ust=1797578720119808&usg=AOvVaw2cmnX_Z8H6_29zVk29jeSu).

![](https://docs.google.com/docs-images-rt/AIpPl2BFCUEC30Pcrur2Ywo0626BwYe9XJETPzdhSK1jyPdlAfnrPMpvKhTYHRiLLnGf3KOY8g71DeUPn6dT1f9tw3AAmlXQxUDPAcrCR4egMFZpewQWlEbkTqxcMOGYRWjRH7NIiwnKJrmEKtduOY3CLMFh8kgmQnXRpDawuyY=s2048)

###### Figure 24. The form to give feedback on CheckEM.
