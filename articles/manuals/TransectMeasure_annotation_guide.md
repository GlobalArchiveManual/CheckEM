# TransectMeasure Annotation Guide

[ Download PDF
Version](https://docs.google.com/document/d/1c0lo-wQbJqHk0GPm824wP3o2zVROBeT_G25M46eV6js/export?format=pdf)

![](https://docs.google.com/docs-images-rt/AIpPl2AaQND2nVERugHXZ6DO4B_K9eyfpdsp7lUe6uFEqhzeVh2En4AwuLQ2wxwGH6k0mWObjpC7078LvKX1M6SjAHdrA0f-vWCsS-mBtaSQQiqnFzOMupL70_bn7oBHzS8Hfh_k16Tm-uZv3NeJrTct80RPvYX5-zNUcWRcF8U=s2048) 
     
![](https://docs.google.com/docs-images-rt/AIpPl2ARePOWMuaQRIijPTr3qAV7pJfQG0mmEpjiJ6cCs_HyP9eAsZZTgP1HDaq1c0QWR6CPBdrETn9niSTcyXls7e5caRT94Wtn7c4gQ0IDy-vjDsocGSXGcsV14MHTZBo2GRgx2LkOK0TYCx5a2jnfNyjbI_wre882sjoJOmA=s2048) 
 
 ![](https://docs.google.com/docs-images-rt/AIpPl2B0NkYx-N4p3qz5QVD1pHMN7fHT7oU9zK48tECUGG_Sw4Agl7otz5gBdQ_8nT_Fk4aSoRWBpA9OM7wKD7mbu9hc_9904v_HHWuX1yIbcDmHuZrZsZQiTVKIyjp4eVq6SQkEaIX1vAHiqckPEAtPsLu8cBgQt-C2slYHCoU=s2048)

Annotation guide: benthic composition and relief for horizontally facing
imagery

Updated: July 2024

![](https://docs.google.com/docs-images-rt/AIpPl2AwMrtKoI3GIpDIIT8o_AD2zANTzwQL2kDHzos-xe2Z-LvxFKGT4en411ZbzE5LHRwx1edc08Yl4VA_RJ4UJ4xAA1ubJeDBsa-IWechb3066uBg5zKX7uN5pFE3JH55HNaM1xUsegakCr88gtFx6vOD8mGxIgusOUsU_24=s2048)

------------------------------------------------------------------------

Table of Contents

[Introduction](#h.f26m14x8fsxb)

[Brief explanation of the methodology](#h.7f6qcane86ek)

[Levels in annotation schema](#h.cf5m2n6emqar)

[TransectMeasure - Standard Operating Procedure](#h.y1ockp53guw1)

[1. Load images and attribute file](#h.qynxz9u1xouc)

[2. Setting and overlaying the annotation points and adding frame
information](#h.skp19kwegw3j)

[Single imagery e.g. BRUV](#h.wp91lalbvzu0)

[Composite imagery e.g. BOSS](#h.6lcxtks4h31n)

[3. Classifying the benthic composition in an image](#h.83oq21wyw0f)

[4. Classifying the relief of an image](#h.yqphnd44ciy)

[Single imagery e.g. BRUV](#h.9tl006grml9p)

[Composite imagery e.g. BOSS](#h.s192u55p4dy)

[To annotate relief for all methods](#h.mbcbyrnhudub)

[5. Exporting from TransectMeasure](#h.hu53atdsw2u9)

[Annotation summary and quality control](#h.c6e9xoqrv312)

[Examples of publications that have used this or earlier versions of
this SOP](#h.oxbhkpip7byt)

List of Figures

[Figure 1: TransectMeasure initial opening screen.](#h.3hytau3jewf2)

[Figure 2: Creating a new measurement file in
TransectMeasure.](#h.xxy7mnve9pur)

[Figure 3: Setting the picture directory and loading the image in
TransectMeasure.](#h.5braz3xbt2)

[Figure 4: Loading the attribute file in
TransectMeasure.](#h.q30uqg3kyd86)

[Figure x: Setting the information field names.](#h.8p2h1jz8ywc9)

[Figure x: Saving the measurement file.](#h.2xhkj75vez8w)

[Fig x: Information field value editor, with values for “campaignid” and
“relief_annotated” entered for a benthic annotation measurement
file.](#h.cb2j9s5vzctf)

[Figure 6: Setting the dot configuration in
TransectMeasure.](#h.os61v9twewhf)

[Figure XX. Total number of images/measurements in the TMobs
file.](#h.lnb6ithxlbql)

[Figure 7: Adding dots in TransectMeasure.](#h.qh787v4trzww)

[Figure 8: Example of a stereo-BRUV image with random points added to
the lower 50% of the image ready for annotation.](#h.eqtnf1e6bf4z)

[Figure 9: Example of adding frame information fields to a stereo-BRUV
image using the “ctrl + t” shortcut.](#h.rog6gjoaa2bm)

[Figure 10X: Adding sticky notes to your monitor to accurately define
the lower 50% of each of the panels.](#h.48qx7qqjkob2)

[Figure 9: Example of a panoramic drop camera image with random points
added to the lower 50% of each pane. The red box in the bottom right
image denotes the custom area of interest used to overlay the annotation
points in TransectMeasure.](#h.qnk4279hd9t3)

[Figure 10: The ‘attribute editor’ window within
TransectMeasure.](#h.bjtbnjqmd6a5)

[Fig xx. An example polygon selection made around multiple annotation
points. This selection allows multiple points to be assigned the same
attribute.](#h.q5ffqt5qasck)

[Fig xx. Editing a polygon selection to assign multiple annotation
points the same attribute selection from the schema.](#h.thzefyhjzih1)

[Figure 11: Setting the dot configuration in
TransectMeasure.](#h.nwm5h82z8bk5)

[Figure 12: Adding dots to an image in
TransectMeasure.](#h.llw1ov5j1i6f)

[Figure 14: Example of a stereo-BRUV image annotated for
relief.](#h.u2hkjbjmrr2x)

[Figure 15: Example of a panoramic drop camera composite image annotated
for relief.](#h.mwydz4z6tttw)

[Figure 17: Changing current settings to include frame information
fields in text reports.](#h.u3fzrl3a4d76)

[Figure 18: The ‘batch text file output’ option in
TransectMeasure.](#h.6kr7sdz2ueh)

[Figure 19: Input and output file directory options for batch text file
outputs in TransectMeasure.](#h.b3lvl7wjhven)

[Figure 19: Quality control visualisation of the benthic
annotations.](#h.ewakrht82sbm)

[Figure 20: Quality control visualisation of the relief
annotations.](#h.vv4fc69ndj4r)

[Figure 21: Quality control spatial visualisation of broad benthic
classes annotated.](#h.fiagxoa5czpr)

------------------------------------------------------------------------

## 

## Introduction

We have developed a simple approach to characterise benthic composition
and complexity from horizontally-facing imagery (including Baited Remote
Underwater stereo-Video and Benthic Observation Survey System), adapting
existing standardised schema for benthic composition ([CATAMI
classification
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797581950935699&usg=AOvVaw3gjDdNVoJPGZatMQVesmgW))
and benthic complexity (Polunin and Roberts 1993).

The annotation approach is rapid and produces point annotation-level
benthic composition and mean and standard deviation estimates of
complexity, which enable flexible modelling of benthic class occurrence
and fish-habitat relationships. A set of scripts to ensure quality
assurance and quality control are also provided.

### Brief explanation of the methodology

1.  Classifying the benthos composition

Our recommended approach to characterise benthic composition utilises
[TransectMeasure](https://www.google.com/url?q=https://www.seagis.com.au/transect.html&sa=D&source=editors&ust=1797581950936348&usg=AOvVaw1u-7gSEiCifdAwY165EZas),
a flexible software designed for the analysis of marine imagery. Benthic
composition is classified using a random-point approach, wherein the
biota directly under twenty randomly assigned points per image are
analysed. To increase annotation efficiency, random points are only
allocated to the lower 50% of the image, to avoid numerous unscorable or
‘open water’ annotation points in the top half of horizontal-facing
benthic imagery. Benthic composition is classified using a hierarchical
scheme that allows for standardised annotation labels which are
consistent across different locations, over a wide range of depths, and
in variable water visibility ([CATAMI classification
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797581950936597&usg=AOvVaw2fRM-O8B2b6Wm156VSssLg)).
 

2.  Classifying the relief

Relief, or benthic complexity, is classified using a six point numeric
scale adapted from Polunin and Roberts (1993). This scale provides a
consistent method to score benthic complexity across a variety of
habitat types, locations and water depths. The scale scores complexity
from completely featureless and flat, up to highly complex benthos with
For the benthic relief annotation, a 5 x 4 grid composing 20 rectangles
across the entire image are assigned. During annotation, each grid-cell
is analysed individually, and scores for mean and standard deviation
across an image or deployment can be calculated.

### Levels in annotation schema

The annotation schema we provide, adapted from the [CATAMI
classification
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797581950937173&usg=AOvVaw19nzMBEQIJE20FbkboJU-S),
uses a hierarchical system to allow for accurate and consistent
annotation labels. This schema uses ‘levels’ that increase in taxonomic
and morphological resolution, with low levels representing coarse
classifications (e.g. ‘macroalgae’, ‘sponges’) and high levels
representing fine classifications (e.g. ‘branching octocorals). We also
provide a scientific name level, where some easily identifiable and
ecologically meaningful species can be annotated to full taxonomic
resolution (e.g. Ecklonia radiata).

The hierarchy of this annotation schema means that the level of detail
can be decided by the custodians of the project, with annotators
choosing to leave annotation labels at a lower level where high
morphological or taxonomic resolution is not required. We recommend
interrogating the required outcomes of a project and choosing the lowest
annotation level required to meet the outcomes. This will increase
annotation efficiency and allow for rapid data analysis.

------------------------------------------------------------------------

## 

## TransectMeasure - Standard Operating Procedure

### 1. Load images and attribute file

- Open the program TransectMeasure and you will be welcomed with a blank
  screen ([Fig. 1](#h.3hytau3jewf2)).

![](https://docs.google.com/docs-images-rt/AIpPl2D0n9YnYrKDJ-buNpAcsA7Fvkuf9TOmB4zorLhaHZEbAi-cDtoOf-stl6UbmkKXUT5iVDFklbHTIqpqcbUfiEZH5ltyWRQ0UnP5VGDYNOOpGSo4He91nNLjczm05liLHWuNC5mMSxL-FisozcOsKDkTqNasx3w82Xc=s2048)

##### Figure 1: TransectMeasure initial opening screen. 

- To start an analysis for a new set of images: Go to “Measurement” \>
  “New measurement file” ([Fig. 2](#h.xxy7mnve9pur)).

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2Do7o5F1FXHyWAZV_4VAUv8hURzfx34RBTvZxPzo3-PrrbUfYJA5eXfxv9jl6Q07DOFLujPMXcdPkt-GFut32zpvhlCkvTcPWzJlf1fEm0IJZvNxppr7p_bc0nL24u8y_aA2ZC2LkBVAKCaLYKcaDh-zeRBjVXgd7QTrQ=s2048 "image_tooltip")

##### Figure 2: Creating a new measurement file in TransectMeasure.

- Locate the folder where your images have been stored: Go to “Picture”
  \> “Set picture directory ...” ([Fig. 3](#h.5braz3xbt2)).

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2AbHHv06RAQxXzwLtL0MGIc19NWRvaBvE1o9p6COCeAHCnI6ndsNPZWuWUNLHQ7lGOlYA2LxmYGqdoh_vwkpQf_jEqjPGJqF4hUQrnNSiJXQShAjWV9f9L_bq8hVEsf8YBq-iC2hpQLqkYA_ZS_4YJF-oAeFdPpw_c=s2048 "image_tooltip")

##### Figure 3: Setting the picture directory and loading the image in TransectMeasure.

- Load the first image to be analysed: Go to “Picture” \> “Load picture
  ...” \> click on the first image in the folder (Fig. 3).

&nbsp;

- Note: It is important that the benthos is unobstructed by
  bubbles/fish/sediment plumes, retake any benthic images if they are
  unfocused/blurry or if visibility is low.
- For stereo-BRUV imagery, we recommend that left images are annotated,
  and for panoramic drop camera imagery, we recommend that top images
  are annotated.

&nbsp;

- Press the left arrow key to make sure that you are actually at the
  first image in the sequence (TransectMeasure often orders image
  filenames in a different manner to the native Windows filename
  ordering).
- To load the attribute file containing all of the CATAMI habitat
  classifications: Go to “Measurements” \> “Load attribute file ...” \>
  The attribute file is a text file containing the information necessary
  for populating the drop down tabs when classifying your image (Fig.
  4). This is available for download via
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797581950939557&usg=AOvVaw1Pn9RRY4tNXlPckKZ4BM_R) -
  ‘Schema downloads - benthic-habitat-annotation…’. See [Levels in
  annotation schema](#h.cf5m2n6emqar) for more information about
  choosing a schema.

![](https://docs.google.com/docs-images-rt/AIpPl2AQo9EnnHtSvVe_RhTKpOkMhzMGXjtUiVXhfPnLlLv4HBauHmwLEbu2q7sGhFnUXi8a8IAB6j-cmefIpBUsABeK_nRauSSinI7ctMK5DoFdS9rbloUfK-qYxfqwpq_1Dyp8GTn57iMQhkd_qvbSMJXrCd45jmuLuIE=s2048)

##### Figure 4: Loading the attribute file in TransectMeasure.

- Set the information field names: “Measurements” \> “Information
  fields” \> “Edit field names” (This only needs to be done once per
  user per computer).

&nbsp;

- Field heading 11 = “campaignid”
- Field heading 12 = “relief_annotated”

![](https://docs.google.com/docs-images-rt/AIpPl2BVFf8MFD7o65aFtcLFCslE7AW58CQyDoH2iCKxcsASKS5PBeaVkGeV6Lfqp7Yg32RYsmur4SMnwZmaPVS1AFtrrCVYLkjO2JFQ67GF4h4oUD6M-VcbYCbILp-0kN-FktAxBdHSx9cj5537050HWzQyDIdCFW5j3uN4gjI=s2048)

##### Figure x: Setting the information field names.

- Save the observation file: “Measurements” \> “Write to file” (Fig x).
  Our recommended file-naming convention is:
  ‘campaignid_forwards/backwards’ for BRUV imagery, and campaignid for
  BOSS imagery. We recommend saving your measurement files in a
  dedicated ‘TransectMeasure’ folder for each campaign, and periodically
  saving your work throughout the annotation process. 

##### ![](https://docs.google.com/docs-images-rt/AIpPl2B3zEI4CCycuMJpIED9FkAvrFvm05WkUMemgagSXhiyAOoARkUN_XrhAq1nHEvVDAKNDhyBqTvy6DPa-n31_KEgF2qSamYkkjC9huj5qSlBnIywXwT0gjtL1E4v4nuyYJcApPIWEnr9nZ0JDwBeK6JvmtECv0CjS-uO=s2048)Figure x: Saving the measurement file. 

### 2. Setting and overlaying the annotation points and adding frame information

This section is split into two sets of instructions for [single imagery
approaches](#h.wp91lalbvzu0), such as Baited Remote Underwater
stereo-Video (stereo-BRUVs), and [composite imagery
approaches](#h.6lcxtks4h31n), such as stereo Benthic Observation Survey
Systems (stereo-BOSS). Different procedures are required to overlay the
annotation points, due to the multi-pane imagery used for the composite
imagery.

#### Single imagery e.g. BRUV

- Enter the project information fields: “Measurements” \> “Information
  fields” \> “Edit field values” and enter the value for “campaignid”
  (e.g. 2024-05_Investigator_stereo-BRUVs) and “No” for
  “relief_annotated”.

![](https://docs.google.com/docs-images-rt/AIpPl2A1NmO4Ff8ptvf3cAmrtGRuKA1tZDRedddK0kY4QqksxKhc5Q9QKE7SdHcOwclgszZp0F9viwslVBYG1QckC60FY4w5sOOfKBOS_6g9c-SGn8HfQiKASrvPQxiRJRLQIsFZLImA-ypFbIosFD94rxydo8CCo9fsFS6vksM=s2048)

##### Fig x: Information field value editor, with values for “campaignid” and “relief_annotated” entered for a benthic annotation measurement file.

- To set up the area of interest:

&nbsp;

- Go to “Measurements” \> “Dot configuration” \> Select “Gridded Dots”
  and change the settings to: , ‘Dots across image’ = 1, ‘Dots down
  image’ = 2 and check the “Overlay rectangles” box) \> Right click on
  the image and select “Overlay dots”.
- Use the border of the rectangles as a guide to set the area of
  interest. Hold down the shift key and left click on the four corners
  of the rectangle that forms the lower 50% of the image \> then Right
  click \> Click “Add new area of interest” (Fig. 5).

![](https://docs.google.com/docs-images-rt/AIpPl2B2umYJNSIH03YkxrHKRHHrChH44tn68Kfw1uv8RoKqtMmUBO2Bf5nl1JzdYFLYsUPuFCBtNqfveCbTWXWcKYSnTaLlRMv0wESAxQFRvokQdbo4-ZVi-mckUEVd2JWCHwHpVIi6O9cN4ev15r6OpvnTh_vSR_7DVdC9TQ=s2048)

Figure 5: Adding a new area of interest in TransectMeasure.

![](https://docs.google.com/docs-images-rt/AIpPl2DK2rE3ShXe5nZqB7B0WAM4X8OVgi7hocE3r6joTHjW6_0LokMmEKPWV9k2wp3bUSMRVuJIFM7VvkbspSnJuZLRy9GtM40ohcSufco6iKEiRl7BNPJxzTNERTof0xH5Pi344sjZJskVXrjNJ1EZDcz7CtfzwUiVLZpvt3I=s2048)

- To set up the random points:

&nbsp;

- Go to “Measurements” \> “Dot configuration ...”. And change the
  settings to: Random dots, ‘Number of dots’ = 20 (Fig. 6). This will
  allow you to classify the benthic composition according to 20 randomly
  generated points over the lower 50% of the screen.

![](https://docs.google.com/docs-images-rt/AIpPl2CTuAopVvdpSIq-C-zGpOrN4bn2hzSQqEfRP8dsbjwcl_6Y3fqYsI0OFURVUCWHPNTIWHqpwKW2xBZph2nKWZ758EEanXPqwGaTc6Hr5CpmIjB4XAsjLUA3maVN1YamTJ6ezKdwufQc09mQdU0-eoo8MIzBMDJKW2en5Q=s2048)

##### Figure 6: Setting the dot configuration in TransectMeasure.

- To overlay the points: Right click on an image and select “Overlay
  dots” (Fig. 7). The name of the image will then appear in the table to
  the left of the image.
- Press the right arrow key to move to the next picture in the picture
  directory. Use “ctrl + i” to add the last used area of interest and
  overlay random dots (Fig. 8). Repeat this step until all pictures in
  the picture directory have the dots overlaid.

&nbsp;

- NOTE: Check to see if the number of images with dots overlaid matches
  the total number of successful images recorded in your metadata (Fig
  XX).

![](https://docs.google.com/docs-images-rt/AIpPl2AzgPYSxThzPJonvjRZWDxqiHtBkXLNoeg0Lper4TdR79olGu7pzfLML7WdW_GqB4iNCRc3X7IRdhS8iw_nm69PzJDgRwFSfmiqtmNHzpDIF23ZXGuL0FWZGMNsFf5feT9UTu0Ln4MyQpVKh1CdltksSamUx9vAp3mrGZw=s2048)

##### Figure XX. Total number of images/measurements in the TMobs file.

![](https://docs.google.com/docs-images-rt/AIpPl2DgRE4bkdsGWtiBxbdveNPKhCw0mBCCnTuPpxWEyHRfL54O7CEIlf1_Jy36IT5gZ61PBQ9lnE9_v5gu3iXz_yOdC7f3gLoDQLxQmqI1OIbqwvLh6k1N7r7dzZObdQTw6LvVbD1kICAO5ug_8hEauxvnPNUwUVJmWjefcw=s2048)

##### Figure 7: Adding dots in TransectMeasure.

![](https://docs.google.com/docs-images-rt/AIpPl2BpjODuBhLh0QlkH5T_3w5vVZ5EaPjR4B4KTSu3G34zfQazGPjDYlx49OuMh6ru9aL9_D-vDpvfYt7QTGHk3_Zkn2XsT_aLl9UPKJ68yuJNYz1VxDyoqrGwyFQhnP5nPOR8EssR22ILBuI3mQnIy7nxofn8ALBQMCwbig0=s2048)

##### Figure 8: Example of a stereo-BRUV image with random points added to the lower 50% of the image ready for annotation. 

- To set the frame information: After the image has had dots added, use
  “ctrl + t” to automatically fill information stored in the image
  filename into the frame information fields (when prompted review the
  autofill information and select “Yes”).

NOTE: The frame information fields are important to match the benthic
data to the sample metadata. The “ctrl + t” autofill information uses
the filename structure that is automatically generated when exporting
benthic images from EventMeasure (Right click \> “Save as  jpeg”. If you
wish to use this feature, you must either export your images from
EventMeasure, or name your images to match the following structure -
‘OpCode_Period_ImageName’. TransectMeasure will detect the first 2
underscores as separators and parse the information from these into the
frame information fields.

![](https://docs.google.com/docs-images-rt/AIpPl2CpWH80CE-qM27AEwQ0czv6Bh1OEA24MtLmn_mkiQDTeROAKXa_vMe7X8bpEaz2e3ehNq-1jwNaq0T-MFXEboapfWvJ3VyAFdkAxZGh9rhWcCpH0Bo8m4aMPCHZnoKHybXYH6WjdD2HDsnQ3Gi-9Ph0t0MVYotqQBkD=s2048)

##### Figure 9: Example of adding frame information fields to a stereo-BRUV image using the “ctrl + t” shortcut. 

#### Composite imagery e.g. BOSS

- Enter the project information fields: “Measurements” \> “Information
  fields” \> “Edit field values” and enter the value for “campaignid”
  (e.g. 2024-05_Investigator_stereo-BOSS) and “No” for
  “relief_annotated”.

Figure

- Go to “Measurements” \> “Dot configuration” \> Select “Gridded Dots”
  and change the settings to: Overlay gridded dots with rectangles
  (“Measurements” \> “Dot configuration ...”. Set accordingly: Gridded
  dots, ‘Dots across image’ = 2, ‘Dots down image’ = 4 and check the
  “Overlay rectangles” box).

Figure

- Once you have added an area of interest you will not be able to
  overlay the grids again without overwriting any existing random point
  data. Our high-tech solution to this problem is to grab some sticky
  notes or another device to mark the corners of the rectangles on your
  screen (Fig. 10X). We have requested a change to TransectMeasure and
  will update this guide once the changes have been made.

![](https://docs.google.com/docs-images-rt/AIpPl2CTD6avLg4bABVu6Iw5kWFFL3aPrYCUXVA_lyvkNl8EsFpNDUFGYPqqtCxvJ9KCN_Nl8_rcaYoC2b-48ZdBTdHPmk7raVT8K_v4rUoRTzepy9xROJTMWqvvFOpTRCI418tG3QqiHYL_O03zLDEiUdcoEGVJQRD0qnM6-kM=s2048)

##### Figure 10X: Adding sticky notes to your monitor to accurately define the lower 50% of each of the panels.

#####  

- To set up the area of interest for the first pane of the image: Hold
  shift and left click on the four corners of the rectangle that forms
  the lower 50% of one pane of the composite image \> Right click \>
  “Add new area of interest” (Fig. 9).

Figure

- To add the random points: Go to “Measurements” \> “Dot configuration
  ...”. Set accordingly: Random dots, ‘Number of dots’ = 20 (Fig. 6).
  This will allow you to classify the benthic composition according to
  20 randomly generated points over the lower 50% of the screen.

Figure

- To overlay the points: Right click on an image and select “Overlay
  dots” (Fig. 10). The name of the image will then appear in the table
  to the left of the image.

Figure

- Press the right arrow key to load the next picture in the picture
  directory. Use “ctrl + i” to add the last used area of interest and
  overlay random dots (Fig. 8). Repeat this process until all pictures
  have the first area of interest and random points.

Figure

- Move back to the first image in the sequence (this will appear at the
  top of the list in the left hand side of TransectMeasure). Use the
  sticky notes or markings as a guide to set the second area of
  interest.

Figure

- To add points to the second pane of the image: “ctrl + right click +
  Add dots” \> “Add to the existing points” (Fig. 9). For all subsequent
  images in the image directory, “ctrl + shift + i” will overlay the
  last area of interest and add additional random dots to the image.

Figure

- Repeat this process for the third and fourth panes.

![](https://docs.google.com/docs-images-rt/AIpPl2CyeyQifxyymD-n0FXXcmSbqKQqF7rK08nJGgZSSTPJcqKVjfYlyPLKd1yNeVE_ke9nliucqD_rYF9Cm33NZ9nr8c-5QNHXwNVGXyNTEJQoWFsAFAebM4lCWt10l4_Uh8GVxom2RZIiAe_WYzMVp7ykQmzf6pbPMONN=s2048)

##### Figure 9: Example of a panoramic drop camera image with random points added to the lower 50% of each pane. The red box in the bottom right image denotes the custom area of interest used to overlay the annotation points in TransectMeasure.

- To set the frame information: After the image has had dots added, use
  “ctrl + t” to automatically fill information stored in the image
  filename into the frame information fields (when prompted review the
  autofill information and select “Yes”).

Figure

### 3. Classifying the benthic composition in an image

- Left click on a random point to display the “Attribute editor” (Fig.
  10)

&nbsp;

- If the benthos is not obscured

&nbsp;

- Then select the biota that lies directly underneath the point in the
  “level_2” dropdown (Cnidaria, Sponges etc.).
- Continue to populate each level drop down (i.e. “level_3” \> “level_4”
  \> “level_5” \> “scientific” \> “qualifiers”) until you reach the
  highest level you have decided to annotate to (See [Levels in
  annotation schema](#h.cf5m2n6emqar)). Available selections will change
  depending on the value selected in the previous level.
- If you can not determine a level e.g. you know the level_2 category is
  Macroalgae but you are not sure of the level_3 category then leave the
  level you are unsure of blank.
- Select “Clear” to reset the dropdowns for all of the categories (Fig.
  10).

&nbsp;

- If the benthos is obscured (e.g. point lands on a bait arm, bait bag,
  part of a frame) or not visible (e.g. point lands on open water or the
  benthos is not distinguishable due to bad visibility), you should
  select “Unscorable” in the “level_2” dropdown (Fig. 8).

&nbsp;

- Repeat for all other points to annotate.

![](https://docs.google.com/docs-images-rt/AIpPl2AKvaz00fUAWb5P5wY5qW6puPNW2vMfzq_MGQJFiAPs4uC-ePRFu1IfdD5eo-7fFrWaPYpKYjiE9gctzCtG4-s7JzBcVNfapYOD2awS9ApzrF_pf4p1oN7LSqj4URaWXQOf2v1h29CNHKcKJya_Q67XjACFH-37solYjPI=s2048)

##### Figure 10: The ‘attribute editor’ window within TransectMeasure.

Tips & annotation approaches:

- To zoom into an image, you can either hold “ctrl” and move the mouse
  towards the area you want to zoom to, or, you can use the scroll wheel
  on the mouse to zoom into an area of the image.
- In the attribute editor, points from the history can be quickly
  assigned to an annotation point using ‘hot keys’, which are called
  using the ‘function’ keys on the keyboard (e.g. f2, f3 etc…). The
  keyboard shortcuts for the history items are dynamic, and care must be
  taken when using them to ensure that incorrect annotations are not
  accidentally assigned.

Figure

- To assign the same label to multiple points, a polygon selection can
  be made: hold shift + left click around the desired points (Fig. x) \>
  right click and “Edit attributes (polygon selection)” (Fig. x).

![](https://docs.google.com/docs-images-rt/AIpPl2Dyi21EE-FIAkUbjyy6EUY2Y8PyrnCxL2Vv26V4YAPnoCgsNoE-vDj7Zp0-cmiksvoy2aMXybH21rBeADmGmTSMHZOtTBxwxLCYabti0XRSB5rp6cjuiph9afFHXdrqmXVaEPALcN1_MK1bHc2SuwYv20tp4-7gOtjaiSM=s2048)

##### Fig xx. An example polygon selection made around multiple annotation points. This selection allows multiple points to be assigned the same attribute.

![](https://docs.google.com/docs-images-rt/AIpPl2AtxUGGFICWy-srel8D_hYuQg9tSfY8c6E58l97UZuVZCh8iDn6UwizrE4bmG6lYuTlPPkOpJ96mBApZHoPofWShKeb8ohJAl38qF040gN-7eExTfoKJIffoAVLjbmSixtlU_TfoPbQSUsmBMLG1OaJLN8CDlfnHxM2dQw=s2048)

##### Fig xx. Editing a polygon selection to assign multiple annotation points the same attribute selection from the schema.

- How to change level of schema

##### 

### 4. Classifying the relief of an image

A separate schema for relief is available for download via
[CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797581950949628&usg=AOvVaw0ItDeyIb_9jOttS_cL2Tyj) -
‘Schema downloads’. 

[Here](https://www.google.com/url?q=https://docs.google.com/presentation/d/17UJJwhTpNy2hRC4jBb_Hz24ppvlwIHj1dMp-URR7bc8/edit?usp%3Dsharing&sa=D&source=editors&ust=1797581950949896&usg=AOvVaw0hki9pqd6rxsC-eZvpenUM) are
some examples of relief annotations.

This section is split into a set of instructions for [single imagery
approaches](#h.wp91lalbvzu0), such as stereo-BRUVs, and a set of
instructions for [composite imagery approaches](#h.6lcxtks4h31n), such
as stereo-BOSS. Different procedures are required to overlay the
annotation points, due to the multi-pane imagery used for the composite
imagery.

#### Single imagery e.g. BRUV

- Annotation of relief will need to be annotated in a separate
  TransectMeasure file (.TMObs), which can be set up by following the
  same steps defined in ‘[1. Load images and attribute
  file](#h.qynxz9u1xouc)’.

&nbsp;

- A separate attribute file is required for annotation of benthic
  relief, which is available for download via
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797581950950579&usg=AOvVaw0ukedtPedaI0eqldim-jBv) -
  ‘Schema downloads - benthic-relief-annotation…’.

&nbsp;

- Enter the project information fields: “Measurements” \> “Information
  fields” \> “Edit field values” and enter the value for “campaignid”
  (e.g. 2024-05_Investigator_stereo-BRUVs) and “Yes” for
  “relief_annotated”.

Figure

- To set up the grid: “Measurements” \> “Dot configuration ...”. Set
  accordingly: Grided dots, ‘Dots across image’ = 5, ’Dots down image’ =
  4 and check the “Overlay rectangles” box (Fig. 11). This will allow
  you to classify the relief according to 20 gridded rectangles.

![](https://docs.google.com/docs-images-rt/AIpPl2CrDnHddEEUGJi7tFUudjmcxat8D6Xu9d6-4NSohB2M7ZQs-YjnwKH68HTF2sWA3WJdaS9ro9KtkcT-auvE52FDyzZDwlauUxvzqLA_NUZbvA59TFxTIIyWmv6VOQeV5tg_j8AFYdrFW7-Ywg9LW4t5MIjckLIUySlfvw=s2048)

##### Figure 11: Setting the dot configuration in TransectMeasure.

- To overlay the grid: Right click on an image and select “Overlay dots”
  (Fig. 12). The name of the image will then appear in the table to the
  left of the image.

![](https://docs.google.com/docs-images-rt/AIpPl2DgRE4bkdsGWtiBxbdveNPKhCw0mBCCnTuPpxWEyHRfL54O7CEIlf1_Jy36IT5gZ61PBQ9lnE9_v5gu3iXz_yOdC7f3gLoDQLxQmqI1OIbqwvLh6k1N7r7dzZObdQTw6LvVbD1kICAO5ug_8hEauxvnPNUwUVJmWjefcw=s2048)

##### Figure 12: Adding dots to an image in TransectMeasure.

#### Composite imagery e.g. BOSS

- Annotation of relief will need to be annotated in a separate
  TransectMeasure file (.TMObs), which can be set up by following the
  same steps defined in ‘[1. Load images and attribute
  file](#h.qynxz9u1xouc)’.

&nbsp;

- A separate attribute file is required for annotation of benthic
  relief, which is available for download via
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797581950952193&usg=AOvVaw3THpbmfO3zImxyAjj86FP7) -
  ‘Schema downloads - benthic-relief-annotation…’.

&nbsp;

- Enter the project information fields: “Measurements” \> “Information
  fields” \> “Edit field values” and enter the value for “campaignid”
  (e.g. 2024-05_Investigator_stereo-BOSS) and “Yes” for
  “relief_annotated”.

Figure

- To set up the grid: “Measurements” \> “Dot configuration ...”. Set
  accordingly: Grided dots, ‘Dots across image’ = 10, ’Dots down image’
  = 8 and check the “Overlay rectangles” box (Fig. 11). This will allow
  you to classify the relief according to 80 gridded points. You should
  only need to change these settings the first time you use the program
  on your computer.

Figure

- To overlay the grid: Right click on an image and select “Overlay dots”
  (Fig. 12). The name of the image will then appear in the table to the
  left of the image.

Figure

#### To annotate relief for all methods

- Left click on a point to display the “Attribute editor” (Fig. 13)

Figure

- Select the relevant relief score for the whole rectangle from the
  “level_5” dropdown (Figs. 14 & 15). The remaining drop downs will
  populate after you select the appropriate value in “level_5”.

Figure

- The dropdown for “level_5” indicates the structural complexity of the
  substrate and associated benthos. This dropdown includes six distinct
  categories adapted from Polunin and Roberts (1993), which are;

&nbsp;

- 0. Flat substrate, sandy, rubble with few features. ~0 substrate slope
- 1. Some relief features amongst mostly flat substrate/sand/rubble.
  \<45 degree substrate slope
- 2. Mostly relief features amongst some flat substrate or rubble. ~45
  substrate slope
- 3. Good relief structure with some overhangs. \>45 substrate slope
- 4. High structural complexity, fissures and caves. Vertical wall. ~90
  substrate slope.
- 5. Exceptional structural complexity, numerous large holes and caves.
  Vertical wall. ~90 substrate slope.

NOTE: Any ‘rectangle’ that has more than 50% benthos/substrate visible
should be classified for Relief. Any rectangle with less than 50%
benthos/substrate visible (e.g. more than 50% open water) should not be
annotated. The relief score for rectangles that are entirely composed of
open water should also be left blank.

#### 

------------------------------------------------------------------------

#### 

#### 

![](https://docs.google.com/docs-images-rt/AIpPl2B28wFXd_7lKQc3E-M26GBq1joEzhchPBvYZDL0xiFlEHxR9NFVfTY5Tqe2wFaruUImPgDzpjqyjBaTN5IghMzEA834sM2Rw_ytLIlsKHbwohPdLwq_K0DqdQ21CC5qnS1p-QXfZuD3q04_gXo6f_4u-0kb2NDMK6WbMv8=s2048)

Figure 14: Example of a stereo-BRUV image annotated for relief.

------------------------------------------------------------------------

#### 

##### ![](https://docs.google.com/docs-images-rt/AIpPl2BOjO1auLHZGF-0IXlgmVat7M-3PPmRgi1ir9WPyg2j0vXgRT3PXrYXoWJSTZHocMK0IZrsVyEYVNGSZnYYQTeHa8knK-W5aNaZx4TCCScwe5GdT8wKNShP7TNeSJCIWebaGhcAQ75Noz9whPeGzO6ixOTsZdpluK4zSAA=s2048)Figure 15: Example of a panoramic drop camera composite image annotated for relief.

### 5. Exporting from TransectMeasure

##### 

- To include frame information fields in the data output: “Program” \>
  “Current settings” \> “Include frame information fields in text
  reports” = “True” . You will only need to do this once per computer.

![](https://docs.google.com/docs-images-rt/AIpPl2B_PU-1Gz_T0qE-4IvHF-MrBdWj0QRrI4JLWeDlpUUmHQ5CyoWppMRmcIYWh3tbNxgj6OG-WjhEausKFtO3_q40iYOP-H6h39MNwyZRUD1oVwuCHVFk1LYX2Upz_wSof7U0D2nTmItaEd2RvKS_JgX3zlSZV7YezI48lco=s2048)

##### Figure 17: Changing current settings to include frame information fields in text reports.

- To export text file summaries of annotation data: “Program” \> “Batch
  text file output ...” (Fig. 18)

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2BlrGuh0lHwUtRt8SHatPCy0oT2KpFNAhH40vzRb9c8ZCCkK_mJ0RpVx5fxPjH2RO0Wze4v6nqMhq9nOeSfzYjaqVrJu6svAnO8NP1DOGWPaKFSWcgHzUlRNeQhU7JjOon35B3WUfBrYSRayFlwjwrUcZd6teWPBytrig=s2048 "image_tooltip")

##### Figure 18: The ‘batch text file output’ option in TransectMeasure.

- The following box should appear: Double click to the right of the ✓
  (under “Data”) in the “Input file directory” row, then locate the
  folder where your \*.TMObs files have been saved, do the same for the
  “output file directory” to specify the folder location for saving your
  text file (Fig. 19). Now select “Process”. This will generate an
  output text file that can be processed using the scripts included in
  the GitHub repository (see ‘[Annotation summary and quality
  control](#h.c6e9xoqrv312)’). 

#### 

#### 

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2AXE7G9a4epzEWyElGG4-N91FVAjg1n9daWThpNNN9waFEh27JZeSnartnzu8aE7RidgCrsNpEtQrsOPKvwpet7GM2BOSuiIjhFwoCDb8mcVrn0F93HgcUz0LisYrd9nJwssh9Epl1QM5RpEgBFQ6iux0rtaTVDnpU=s2048 "image_tooltip")

##### Figure 19: Input and output file directory options for batch text file outputs in TransectMeasure.

## Annotation summary and quality control

All corrections should be made within the original annotation files to
ensure data consistency over time. We recommend the following approaches
to ensure quality control:

- Check that all annotation points have been assigned values (see R
  scripts included in the GitHub repository -
  ‘[forward-facing-benthic-composition-annotation](https://www.google.com/url?q=https://github.com/UWA-Marine-Ecology-Group-projects/forward-facing-benthic-composition-annotation&sa=D&source=editors&ust=1797581950959087&usg=AOvVaw2yJmWlKe7CcGdfv6G7_WQq)’).
- Check that the image names match the metadata sample names.
- Check all successful deployments have benthic composition data.
- Visually assess data for trends, outliers and potential errors (Figs
  19-20).
- Spatially visualise the data for patterns in the distribution of key
  benthic classes (Fig. 21).

![](https://docs.google.com/docs-images-rt/AIpPl2BQIJyXOmkq1Y-dNc2U43xiHKanKBSq2UBiiV5ijqREOu-o0GzCJvJqWT9Kq-hWUbfrbDdwtCVAXm7TlGTarXsn82ajmE-N_8m_1jMGPq91RfSXikY3WI5UIypSNH6yktZHaLyRcfXlrvrfPKNdxoBGeGxVUm7qnO2gyMA=s2048)

##### Figure 19: Quality control visualisation of the benthic annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2C4Ybw1Y3yNNggdnugdnAIu6wqjiMh5CjiId8nWXMua9yovkmCD5tdwfPLyENuMGmlBHl3RvkmpADAo5Kjq_ebqsS3LQXXhc9lILN9MP88IzwUznJomoP0GEm9RK1ERuftlcsZw1xu0WkdG8pacajA2jw4HlnkgHogxTxk=s2048)

##### Figure 20: Quality control visualisation of the relief annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2B_D366j1j4-aMpKmKr146QQJuHk-Pni4mk0pncVzYFUcenlYvWy6hJDUVvYZdxbPh43_WUe5vM7T5BlqqJ-ccgd0wyb8nuyuCLV2vjI_4anaePxP8leYMAOraYn-ucRCZHQ73pUK_iuHVltx35E81Kl5WjzV6TfmUBbLE=s2048)

##### Figure 21: Quality control spatial visualisation of broad benthic classes annotated. 

## Examples of publications that have used this or earlier versions of this SOP

1.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797581950961036&usg=AOvVaw1VtJqDqB7IAdX-fb2goTWo)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797581950961176&usg=AOvVaw3vRg7wzkDmFrAIBCRF8hwA)[ Distribution,
abundance, diversity and habitat associations of fishes across a
bioregion experiencing rapid coastal
development.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797581950961337&usg=AOvVaw27EL00O-T9NNJT2EMdlKZg)
[Estuarine, Coastal and Shelf
Science](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797581950961436&usg=AOvVaw32k3X-bVmNJLWvFhrvN2KI)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797581950961523&usg=AOvVaw2EdaFHgTAtelQ0biN50iL6)[178](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797581950961606&usg=AOvVaw2cN3vIpHhMYXgi1L0-wbGv)[,
36–47
(2016).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797581950961698&usg=AOvVaw06gtMDIoCvXjgwQfzSKcuo)

2.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797581950961891&usg=AOvVaw0AItoBSSCz5pt1TkAW-S1A)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797581950961980&usg=AOvVaw1xks7-25JsfVoiPOroWv27)[ Using
industry ROV videos to assess fish associations with subsea
pipelines.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797581950962096&usg=AOvVaw29B0z_rpOaaJW63DbGBhpo)
[Cont. Shelf
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797581950962188&usg=AOvVaw1tA4NJa2B3EvfAJKsjvQF7)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797581950962299&usg=AOvVaw0Xypcuxgp59lFrDixznaXG)[141](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797581950962392&usg=AOvVaw1BqZQoPBmMjG5Nk0kLEmOE)[,
76–97
(2017).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797581950962483&usg=AOvVaw02pTxOv1OpfZJNOgKlwDHa)

3.        [Bond, T., Partridge, J. C., Taylor, M. D., Cooper, T. F. &
McLean, D. L. The influence of depth and a subsea pipeline on fish
assemblages and commercially fished
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797581950962713&usg=AOvVaw1anjXoMhgzw3B14SU84kx0)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797581950962804&usg=AOvVaw2Zrxg3jSsSWEZPS_RFrNfs)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797581950962886&usg=AOvVaw1mrDTm06iu1Vp6C_k_DiuP)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797581950962982&usg=AOvVaw2I-c59eDVeduVM3zQP1HG9)[,
e0207703
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797581950963114&usg=AOvVaw0NeQWC_Haa6SRqGGnKDdcE)

4.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797581950963333&usg=AOvVaw2kfDGxmx1PDmtfxTN62U8A)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797581950963426&usg=AOvVaw0m1KAWY88pg-9aBGlw97si)[ Fish
associated with a subsea pipeline and adjacent seafloor of the North
West Shelf of Western
Australia.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797581950963540&usg=AOvVaw0_dnCeaCAwDVnxWrwasf4U)
[Mar. Environ.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797581950963690&usg=AOvVaw3LoDbePRu7Q6q9BtN4L3lx)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797581950963783&usg=AOvVaw2UoTA8jchtXxGkHHy6w6At)[10.1016/j.marenvres.2018.08.003](https://www.google.com/url?q=http://dx.doi.org/10.1016/j.marenvres.2018.08.003&sa=D&source=editors&ust=1797581950963895&usg=AOvVaw0ZFy0MX7IJ_DhCpmA-ZX6D)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797581950964027&usg=AOvVaw3gBzCxbTtTAP8ukCAj2IbA)

5.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797581950964241&usg=AOvVaw3DRrOO336qvoGh39SwwBfq)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797581950964339&usg=AOvVaw0kX2JRO1cj-ObGQP01E2Iu)[ Diel
shifts and habitat associations of fish assemblages on a subsea
pipeline.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797581950964452&usg=AOvVaw34gNldYAVOy-FHIu-w0TAx)
[Fish.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797581950964543&usg=AOvVaw1TJOq7rxhxj0sm0tIm2HT8)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797581950964631&usg=AOvVaw1yBPhXncUCmDEm9gHOjLSS)[206](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797581950964716&usg=AOvVaw33q2lPK3C7Ws7sHF0huAV6)[,
220–234
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797581950964804&usg=AOvVaw3L_HPjoraXej-ue5Bu4tEI)

6.        [Lester,
E.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797581950964997&usg=AOvVaw2zl6j9R7eEFyYUmKxegGDp)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797581950965098&usg=AOvVaw3Tt2uo5eZP8Zm-6l5JVHMx)[ Drivers
of variation in occurrence, abundance, and behaviour of sharks on coral
reefs.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797581950965207&usg=AOvVaw0hca0_SF7x2S7CMNyNlNpj)
[Sci.
Rep.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797581950965302&usg=AOvVaw3yMPc75P-KOz__tNuUptY-)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797581950965387&usg=AOvVaw2-ytawd0zl4rn3F2QkOfP6)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797581950965484&usg=AOvVaw1ob-5MmpoDGi2c2drVnlfw)[,
728
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797581950965582&usg=AOvVaw2a-w15KGpdg2nHl76ZaVZR)

7.        [Lester, E.
K.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797581950965766&usg=AOvVaw21LF6xrY4Psm7iwxnIeIgM)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797581950965866&usg=AOvVaw2zYNDWC_gM4L2602s6OYoy)[ Relative
influence of predators, competitors and seascape heterogeneity on
behaviour and abundance of coral reef
mesopredators.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797581950965974&usg=AOvVaw19cRvu5lw8UATaxNWCoCvW)
[Oikos](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797581950966069&usg=AOvVaw2WDp9ehoZK3PPgENDSOUe7)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797581950966160&usg=AOvVaw0fCXs3-xKpIZJu3Od2f5o0)[130](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797581950966256&usg=AOvVaw3oTmiLWM_pln9EG28dAr9a)[,
2239–2249
(2021).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797581950966357&usg=AOvVaw3beFVppfo7xEPPtpdM-BjE)

8.        [Rolim, F.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797581950966595&usg=AOvVaw2AFF7zXNPanp4-HyVXE1s3)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797581950966685&usg=AOvVaw3sY1WThRgPLqZDDUn9dphY)[ Network
of small no-take marine reserves reveals greater abundance and body size
of fisheries target
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797581950966796&usg=AOvVaw1H8EL4OvU0HDDCezFrd6PT)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797581950966883&usg=AOvVaw1Ac97LlMYAUO6E_6PMUdpP)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797581950966961&usg=AOvVaw0kLNuRQi-4eIE3p-QbBxqo)[14](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797581950967049&usg=AOvVaw2E9MXjkEtYaMcfgUCCqwJP)[,
e0204970
(2019).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797581950967157&usg=AOvVaw3gHxLJeTJboltpbwzSsJtJ)

9.        [Rolim, F. A., Rodrigues, P. F. C. & Gadig, O. B. F. Baited
videos to assess semi-aquatic mammals: occurrence of the neotropical
otter Lontra longicaudis (Carnivora: Mustelidae) in a marine coastal
island in São Paulo, Southeast
Brazil.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797581950967423&usg=AOvVaw1b3ZsUt_xW9pPhoIbP85po)
[Mar.
Biodivers.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797581950967531&usg=AOvVaw17W_dy2VXGItAkmVvapFqa)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797581950967616&usg=AOvVaw1-gms6ySsnJjBzncqdhcpy)[10.1007/s12526-018-0868-7](https://www.google.com/url?q=http://dx.doi.org/10.1007/s12526-018-0868-7&sa=D&source=editors&ust=1797581950967708&usg=AOvVaw2VjS_S3D3xiE9jU26mZWbZ)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797581950967787&usg=AOvVaw3rPdFonE1QVAV3sigPsXNc)

10.        [Haberstroh, A. J., McLean, D., Holmes, T. H. & Langlois, T.
Baited video, but not diver video, detects a greater contrast in the
abundance of two legal-size target species between no-take and fished
zones.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797581950967965&usg=AOvVaw3Qn63Q6bEyIBQfFrp_xSLn)
[Mar.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797581950968029&usg=AOvVaw0vCeyioTYuVjNyRguS2eES)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797581950968091&usg=AOvVaw1Hnqv-gNv6ikwcvKPc3FwE)[169](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797581950968150&usg=AOvVaw3858jnsT5QV-XRHqFcprxj)[,
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797581950968217&usg=AOvVaw0zWG56wjk5bFKgV7RHrt9Z)

11.        [Piggott, C. V. H., Depczynski, M., Gagliano, M. & Langlois,
T. J. Remote video methods for studying juvenile fish populations in
challenging
environments.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797581950968368&usg=AOvVaw3As9eG3rkc8Gp23IGaqHZz)
[J. Exp. Mar. Bio.
Ecol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797581950968435&usg=AOvVaw02RaWpozYTBM-3Dl9Ks9On)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797581950968492&usg=AOvVaw0tw42q7OJTE-ZRTgy7Q-2k)[532](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797581950968549&usg=AOvVaw205z7IGt9uW4zq7sWvT6_T)[,
151454
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797581950968610&usg=AOvVaw1vHW6MiBgcsA7MZMCKus2t)

12.        [MacNeil, M.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797581950968745&usg=AOvVaw1BOKlYqoTbSEuYDdcObaQe)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797581950968810&usg=AOvVaw0h1ciDPw4hBn7-LpQHFNd9)[ Global
status and conservation potential of reef
sharks.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797581950968885&usg=AOvVaw1ZpiuFNFuU63qehqblJjxg)
[Nature](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797581950968944&usg=AOvVaw14xNevvppmABt32J56QN4-)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797581950969001&usg=AOvVaw3i90uY0hxtvQSZc_KCZW60)[583](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797581950969062&usg=AOvVaw15uSrmsX8JZ0EfWq15JAMO)[,
801–806
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797581950969131&usg=AOvVaw3YRqv_ecyNmF5ePMT_A5H5)

13.        [Goetze, J.
S.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797581950969276&usg=AOvVaw3eAP9vpIeDPPHJp3l2iuS1)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797581950969342&usg=AOvVaw2bMSJUUODtmKbxdtbKkpoH)[ Drivers
of reef shark abundance and biomass in the Solomon
Islands.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797581950969409&usg=AOvVaw1Tzr9mVw1lmtWVTW5hyhcx)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797581950969468&usg=AOvVaw1YKBmrRYJB4eulq3jVoHjb)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797581950969529&usg=AOvVaw1net38n0mwWJB8PEAc-Y7x)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797581950969590&usg=AOvVaw16YWiKiFSqSHgQxa_HaYch)[,
e0200960
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797581950969658&usg=AOvVaw1MEi-OJ_vlKfbrkH8NpTPf)

14.        [Wilson, S. K., Graham, N. A. J., Pratchett, M. S., Jones, G.
P. & Polunin, N. V. C. Multiple disturbances and the global degradation
of coral reefs: are reef fishes at risk or
resilient?](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797581950969808&usg=AOvVaw0uXwrfr9NH0c1bw78cFO2r)
[Glob. Chang.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797581950969870&usg=AOvVaw3dAmpwUeqwsCpDUhirG2pB)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797581950969927&usg=AOvVaw1MEKsyH3uk7vYrfwpZXijV)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797581950969984&usg=AOvVaw1RtSPa07v7cFuia0UCG_h6)[,
2220–2234
(2006).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797581950970044&usg=AOvVaw0yyZyaVYGwKB8R9zqWyCMR)
