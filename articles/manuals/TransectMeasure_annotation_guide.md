# TransectMeasure Annotation Guide

[ Download PDF
Version](https://docs.google.com/document/d/1c0lo-wQbJqHk0GPm824wP3o2zVROBeT_G25M46eV6js/export?format=pdf)

![](https://docs.google.com/docs-images-rt/AIpPl2Bc6Igv2M6KD3c3WlQkc5ecu_XoA_asrwitQVA5kpODxUudf0_3Q6Hcp1KWdQ9toP2S1uVHOEmFeI6sKLWh3sn3StObjKlaVeryygMeRJWm8Ajtiqw6eEzkT1N2QFRNMNFdeyl5jkDPo7GhPhOstkJ-hTl0WcvwfojC-Ps=s2048) 
     
![](https://docs.google.com/docs-images-rt/AIpPl2AZL5IReE8knv9lWR3JDFV5pKwBKvvCZoLuP9SFSCSbUp2NakX-b3lqQS4Z0o9-pKMsJbHDdnuov6I51mJel7HbkEtEEL8vtfwUeSnjReyRjTF3NFlv1oO8JgMM7Oa52LLsMl-NAxG0BDUHdCHKo8mzLEB9g8-ZGah99KI=s2048) 
 
 ![](https://docs.google.com/docs-images-rt/AIpPl2A_5ZIuV2hDIVtavoQzaYuf4yBnzAlhXMD-lhzmfXdppLHtDqmBduSafxAzRY0PN-N9YBDhGBFAzS5aea3YDHvikSWcTFjwhgEdfLeBydutDH3DhrSlBO6IioJuyuitVN49-3B5p6WzaLlXQyIH_6MNNsiLNPu39pz-Ux4=s2048)

Annotation guide: benthic composition and relief for horizontally facing
imagery

Updated: July 2024

![](https://docs.google.com/docs-images-rt/AIpPl2DlJiZYNTWR22L-quah6pM79RAEABi-uOEHCKjnXm7vGvz6ab9S9wtmPgWYKV8bjfUFi190_A-FUiUWkv9qbgR531LLXEVnrzGnrzfM8DAl31KjxIvJ8nTBy0quxOgo5F12hrXVWY3mpqoEiv2E6MhLDq7u04Yz2G3rTLU=s2048)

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797572409416726&usg=AOvVaw3qFjgNh4ckX6I92e6xrbZn))
and benthic complexity (Polunin and Roberts 1993).

The annotation approach is rapid and produces point annotation-level
benthic composition and mean and standard deviation estimates of
complexity, which enable flexible modelling of benthic class occurrence
and fish-habitat relationships. A set of scripts to ensure quality
assurance and quality control are also provided.

### Brief explanation of the methodology

1.  Classifying the benthos composition

Our recommended approach to characterise benthic composition utilises
[TransectMeasure](https://www.google.com/url?q=https://www.seagis.com.au/transect.html&sa=D&source=editors&ust=1797572409417069&usg=AOvVaw1JObg_z1Tr9A-H_gMFYDZV),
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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797572409417227&usg=AOvVaw2ehuU9LuCniU5brZ2dKwiG)).
 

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797572409417532&usg=AOvVaw3AlVkYlm18UD4uG7XKbsWa),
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

![](https://docs.google.com/docs-images-rt/AIpPl2DW02Bw7Axxm-HTbT3HMoJOgg-coYe_mXlZdmgSQCizlP6vYPLKfhPEspiS2A2tp6CF2MpB4H41OaYJRL6gJeuu5wlJ5u1NGILRiw15_Ip_cRXfKyhtgo6GxrLEHsxiSokH390O4S8SceLx6QnOc1uROONvyOTm0Qw=s2048)

##### Figure 1: TransectMeasure initial opening screen. 

- To start an analysis for a new set of images: Go to “Measurement” \>
  “New measurement file” ([Fig. 2](#h.xxy7mnve9pur)).

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2DkpLe4TVevEeAlCNWjuGIDmludskTtjP7QG04j_rE_tRewP4jxsqrHQ8jq_NQwJ-QqlI6nd7rYl6141NODqJCRdm6rK0YTFo1sdBtiyfP2TDb11He1ombL9ykjgUNXMdJD4cauBDpIohhW8Q3nLfduHokOWIt6Gujfzw=s2048 "image_tooltip")

##### Figure 2: Creating a new measurement file in TransectMeasure.

- Locate the folder where your images have been stored: Go to “Picture”
  \> “Set picture directory ...” ([Fig. 3](#h.5braz3xbt2)).

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2DsXVKsq2-KPfgTiyp9wGv8trHMnLimqc515yIEXTcJsWzfyYG0Jkwz3wknO5eCKQKRavkjUgG_rKg4fIn0HJIALv6p1A2txwEKaxsTZpRLrp-ABwL2acCIo_E2nh20bu2yHl5MRG9k9y8fJC1t_ZpPVajgXbkJcrA=s2048 "image_tooltip")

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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797572409418746&usg=AOvVaw2N0v-mHv2zr0DjW9-_729g) -
  ‘Schema downloads - benthic-habitat-annotation…’. See [Levels in
  annotation schema](#h.cf5m2n6emqar) for more information about
  choosing a schema.

![](https://docs.google.com/docs-images-rt/AIpPl2BvpiJL9c8xSIf2ADSNka1FW2PQPnKSdbTG_MwY71-j8B5pUfLDSBrNuDUJcEWt1XaTGLRjbbIcSzDwYm-OBo4FUQckLZ4VLhGWuMrZyAsk6tR2BcLaU0M4taG6lnqwM2tFdQI77rQSoy3SFT6W-lv4mPnV1Kd_URg=s2048)

##### Figure 4: Loading the attribute file in TransectMeasure.

- Set the information field names: “Measurements” \> “Information
  fields” \> “Edit field names” (This only needs to be done once per
  user per computer).

&nbsp;

- Field heading 11 = “campaignid”
- Field heading 12 = “relief_annotated”

![](https://docs.google.com/docs-images-rt/AIpPl2A9viSS9R3AdJnGTYHN0vJ5Mj0kEMoWrtxc-SAbyXRAIUppXkeG1FLUbPlAqdbOMlRZmGQatN9v5eg3SL68eSbNRGYWXq4Tiac9cjF_fq4Sc8evP4YEOXQM-yHxYpb3zWnbDgIO0lAj1GhTDpyUFbnuYZaOTIsamHPtLMA=s2048)

##### Figure x: Setting the information field names.

- Save the observation file: “Measurements” \> “Write to file” (Fig x).
  Our recommended file-naming convention is:
  ‘campaignid_forwards/backwards’ for BRUV imagery, and campaignid for
  BOSS imagery. We recommend saving your measurement files in a
  dedicated ‘TransectMeasure’ folder for each campaign, and periodically
  saving your work throughout the annotation process. 

##### ![](https://docs.google.com/docs-images-rt/AIpPl2DqP3Cm-DszlLHprZM2z1wfJkYvx3Vj8FSR2FunsLRfCZOCR1bWSfgD8lP7UsXEb5FrXx_4PEnKm9Sz7rXUrEDyA61oRe_r56hfeNWLPmbqchCS6sDC56O7vgb3k97dhYOsYyLG6snFWcLVMoGJvRP9neVhzvI2lVwJ=s2048)Figure x: Saving the measurement file. 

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

![](https://docs.google.com/docs-images-rt/AIpPl2DISpDwTczOp9dpI8Q99vW7O3TldWacteaPnhonb02Xsu-lTzQKBXNd1yvdgNP_9UfFvWON7xAAaiEZHCaIV2GDIzoEkR5b9bAZIYWnDxILNwXE2X3gMNoE7egdEbkX6Soek301cwa_I9oCZPnnqEc-VnZuqJVMCfsBtJg=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2Cf5YCkPgwbvfSZyoMflG4BQRyaNkhIGktMaW40SQsHh0ChvnaYcQZtnpeLig369nxIkQ5oZNfM6CwzklezbDQAZSWIxdElqjUSiVWlfIf_WtPwxsHJ7raOxxmQmSeOCxY5ar5G9evrJZzSxIwxfgCgcpzXfKH-IgCmiw=s2048)

Figure 5: Adding a new area of interest in TransectMeasure.

![](https://docs.google.com/docs-images-rt/AIpPl2DNcjl0JT369q9LH-zqNFMf4Q8DVsBLbjbDTIlb6Vlxsc0b2zriPBlEJ95tfm_2Y7_U1J0AxzA0Sr9NKLo7kuVMoNNVn7nQGJiPx-QKhRhcamgviNgLYrvEHikU0UcE2ysa4CP7U2gV1z77khFz0li8vuizRTzWhmGJrqk=s2048)

- To set up the random points:

&nbsp;

- Go to “Measurements” \> “Dot configuration ...”. And change the
  settings to: Random dots, ‘Number of dots’ = 20 (Fig. 6). This will
  allow you to classify the benthic composition according to 20 randomly
  generated points over the lower 50% of the screen.

![](https://docs.google.com/docs-images-rt/AIpPl2AwQnDktUWTk-CVYlSTxD3yQj2x5nT6qXWZptMmWG_gsdxgdwmyTI2H67qP5zXN15GqGkQgW9a_CxH5kRpjPGz8kGAMFgu7H_ecPm7GDyj3az6fcpPdmdYWAJUHy4OHxxqucR1ekX7wPEg5TiIV3-kkx6PnqapNMFviFQ=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2BVNiWO2VodOjau6hZDVRjKxxbECIm2-vjaAuUYKXuZ-uKFtDcuRPUtbhGxPKJvm-FKWdHIHfTPC7FfJ0Wwe9BKYNGPeiriHxlAp-C8ZygVzMViY54QrAY7Quj-hpReSsQkti63CF2qJKcXeCdLBVCXqlu7PWDUBx1Y3tI=s2048)

##### Figure XX. Total number of images/measurements in the TMobs file.

![](https://docs.google.com/docs-images-rt/AIpPl2AhxrsKI36SvFPV2v2rfb_myBq-XHbrBisZkWmaX_hSw2YK3JdqyUga6oZVGifIYZd4Je2P9lxn-ppV9FMDD9i9tsC1vSDl_VF4OqIkuKQqu0lqSUoHBb1QAXjexXbitkhE7D-TmdPdQZTVs3NBytfXSnpkSL5yTOBx5A=s2048)

##### Figure 7: Adding dots in TransectMeasure.

![](https://docs.google.com/docs-images-rt/AIpPl2BIjS8jxZ8n2OY6DnbLNJsoBSXf9dyZLZ-7QU9uuBm7jLZl0emO89ZGaaj_B12fmzNPo1FN4hT-C8_EpzAgGT5StGbkPmS12OuJmimR-LEPpxYTxpKW1TcQH6hb_tm7N0bzKHDdl0hR6BgfzcBhIANHPXmExe2HgVN7xVc=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2AoUzxrIRBMFL42UDM_6Ztv1ftpruVtavkfrC9Yov9xrxDVJjaTrT-XptFX7gLYI531EXcwvOfYMP6Ok8HgXHZB-5x0uFZF2TwvdVPuUYLfunwSDR37uCUArD0OSO9RxI6vYnIKgqeDi0Hh92iAjqvDs5t9rXbsQQn3=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2CWsY25Np6vXGczQ51gPSn_bRCLdl3S0ZcewrNcKea0uv51N6JT9SbZ_YY8QJ73Jh6QHE9jm0ro8LgsIBQv6uMvhTT26quc8rA3203JRtLhGmWgQKMiYPhtqPuzrq-lPubatqHocqz9XxLsTTl0kC5lcHh0qKNMitUYIlY=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2DOPRZlvCAQXvz12hUp8cd39CQbf5ym4uRg90eND8UfAOC2pr2Nfw0stAtAkGqASyJHUbeZeuSFPB8q0R2qDWDxiwXVLDmGDeKsuklYuiCJuQ3L8c9sV1ybCFLEzXd1MtbdYWxWgbWojDdwaMo3xXStNb3yjff3dvs0=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2CXEp-Kb30JUfmyWmmp7KLU9dtw8IpKKgqPa8zWbgkGuFlH9b8TNxG2MfRqU-88eurr8DwglRCZEK2Lt8wUkis9AO_XBv8Sppn8D_SwEFAA4CU8l5MvLSB_VS-fMBgBQXRSRDPxxD5VH5-s1yQGg8eMNlcmOmt6NpLxpZA=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2CNSf3k34tHQrdOtYW5wT_F3I4Atbu8ES1LEWPoibczoZ1oF1NxHtDb-ihPJKwmFbdFVXys2BbzJdQFm6votdWk3Gdl3uMyJFFLTwkWrwBrng3pWXiWtM-otHDAMjp8kag3Y7gG8gFzioJDvnfQFB2LQzWqgHgu60OLQEA=s2048)

##### Fig xx. An example polygon selection made around multiple annotation points. This selection allows multiple points to be assigned the same attribute.

![](https://docs.google.com/docs-images-rt/AIpPl2D6vFkZEZkmR0zd9Yn0Alt1r9QxRryUjU-OJl5d062kzFDIF_Bl1DZq1H_wd0WFQaw4rKUp4s-L0ZlAtXweAsWvAH16Ock4OA1svEuqBmHaq2q5sQzgaOOgRWZs-_id2kiB7uKBiq0TKlhTsYnHyDy40bcHKujBR9wqcHU=s2048)

##### Fig xx. Editing a polygon selection to assign multiple annotation points the same attribute selection from the schema.

- How to change level of schema

##### 

### 4. Classifying the relief of an image

A separate schema for relief is available for download via
[CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797572409423595&usg=AOvVaw1fJLK9qRq4ZLuVXyhSbDkq) -
‘Schema downloads’. 

[Here](https://www.google.com/url?q=https://docs.google.com/presentation/d/17UJJwhTpNy2hRC4jBb_Hz24ppvlwIHj1dMp-URR7bc8/edit?usp%3Dsharing&sa=D&source=editors&ust=1797572409423773&usg=AOvVaw0DNYyo5iBqDSHDfr1sUoEO) are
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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797572409424119&usg=AOvVaw0RpMHZLEy6hfSjMdDWiJUF) -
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

![](https://docs.google.com/docs-images-rt/AIpPl2ABQgLmC1XpkScvXu2X6Hm9TqVrS650twvWdO1UM6iUQOodBXUbfMHA8__yVXYJg25BOTAZiLNhzKsZ0O053otLIIjpU31dePxk_tjGzg8O01fgvpE9tYqJ7zwJHZyF8NnNPCjZkhxX_mtgvpfi2ld1E5Rg_5KRL0Jv8g=s2048)

##### Figure 11: Setting the dot configuration in TransectMeasure.

- To overlay the grid: Right click on an image and select “Overlay dots”
  (Fig. 12). The name of the image will then appear in the table to the
  left of the image.

![](https://docs.google.com/docs-images-rt/AIpPl2AhxrsKI36SvFPV2v2rfb_myBq-XHbrBisZkWmaX_hSw2YK3JdqyUga6oZVGifIYZd4Je2P9lxn-ppV9FMDD9i9tsC1vSDl_VF4OqIkuKQqu0lqSUoHBb1QAXjexXbitkhE7D-TmdPdQZTVs3NBytfXSnpkSL5yTOBx5A=s2048)

##### Figure 12: Adding dots to an image in TransectMeasure.

#### Composite imagery e.g. BOSS

- Annotation of relief will need to be annotated in a separate
  TransectMeasure file (.TMObs), which can be set up by following the
  same steps defined in ‘[1. Load images and attribute
  file](#h.qynxz9u1xouc)’.

&nbsp;

- A separate attribute file is required for annotation of benthic
  relief, which is available for download via
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797572409424713&usg=AOvVaw3vSNtwIx3YkzbDqMdBtNh1) -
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

![](https://docs.google.com/docs-images-rt/AIpPl2DXEVwJ_cYoUajm0tQnLn7Vz5FJrD9TdolGisekwCVcYG9KKScb9BcqSs1yXt9D-85YuMupaS6KAhlW5l-V6AAKmTLKF_ks-Lj7iohdzmHOyYER5wFObgqTfWAPPu2raQs2ww9oYT7AQMWiwnbDilhn9XXnDQmhmUAAOEA=s2048)

Figure 14: Example of a stereo-BRUV image annotated for relief.

------------------------------------------------------------------------

#### 

##### ![](https://docs.google.com/docs-images-rt/AIpPl2A-euy-XP8tqkAxWynY7KFfza-1sDcMN8D8WOgjY3O-U93IgpNUWjRHz-yG1M0PVkkMWC80AsVRIKR1aIh6j17aSJ1mivPHdEizm413d39zGB8P69j-cZ0bGQgOVMHq1JwOpOjoDy88dp_A9Zx0KrQS6OOWVNol_XyC7pI=s2048)Figure 15: Example of a panoramic drop camera composite image annotated for relief.

### 5. Exporting from TransectMeasure

##### 

- To include frame information fields in the data output: “Program” \>
  “Current settings” \> “Include frame information fields in text
  reports” = “True” . You will only need to do this once per computer.

![](https://docs.google.com/docs-images-rt/AIpPl2Bl1DPSZ2-tA2G3Qba4dGWge7ywTpm2KIcSAws_qpP3M8LWBMhzgpNZJxVVKrdi6yt14PHyITquDsUSth9zXHwkh7jqjccGrXnbirGy3eAOKEqzdHfMAwD2WVyM1JI8DR9t3dTA-h4DdoXTBnhPmVPnS3x1pAzofsqoA2o=s2048)

##### Figure 17: Changing current settings to include frame information fields in text reports.

- To export text file summaries of annotation data: “Program” \> “Batch
  text file output ...” (Fig. 18)

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2BYTyLnelXiGnctUUGUUrLZV51rxX2A6S8hP0VkL_Hh13Zh1lQkeev59ZzLe1HPb7VGKewIF5Y0bRSi7cJr94mpE1LkPvDkhjwJNUwcDGw94zMbbkfVB-5QBOH6xeAMkWUWPxmbiD7wkCm9ysil12zn_PMjHJcjayzVTA=s2048 "image_tooltip")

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

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2Aewo0OFHrHQEj0h0_LXEx9w9Z9eTx0k1VVRdXf3OmkUtC31eGFsaOy1id_ZSV4RpLHeTBc4NwnbgfK1TIGOXzfMPUiU47GgikVa_WfsVJCCjpehKx5HamQd2dShwObbfr3hnGAOiY9xt8JjfCrdveHyTcatEx0aek=s2048 "image_tooltip")

##### Figure 19: Input and output file directory options for batch text file outputs in TransectMeasure.

## Annotation summary and quality control

All corrections should be made within the original annotation files to
ensure data consistency over time. We recommend the following approaches
to ensure quality control:

- Check that all annotation points have been assigned values (see R
  scripts included in the GitHub repository -
  ‘[forward-facing-benthic-composition-annotation](https://www.google.com/url?q=https://github.com/UWA-Marine-Ecology-Group-projects/forward-facing-benthic-composition-annotation&sa=D&source=editors&ust=1797572409427063&usg=AOvVaw1w4fV3wZVhVTP3IQwdFFPM)’).
- Check that the image names match the metadata sample names.
- Check all successful deployments have benthic composition data.
- Visually assess data for trends, outliers and potential errors (Figs
  19-20).
- Spatially visualise the data for patterns in the distribution of key
  benthic classes (Fig. 21).

![](https://docs.google.com/docs-images-rt/AIpPl2Dm-OfH0QnJF0S0ErwVyX2B5i_mFGd5Qn8NSQYqh2hzdvDogF-KQT4aVQ9JlljnqFipcenlJds_frfB6sAovy1xSxDxnhedSwxvdMNK04BifIeodJD6fksBEXU2vLSwMa03WaL27rQhxYYMZuR4l3GjKyq6D-PV099aeLE=s2048)

##### Figure 19: Quality control visualisation of the benthic annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2DRenfeNjembRnmd44Wk_iBuX3QsMTX9T5xj6TT1DP9LSPt63NE-BOinplulAAUFGNbymMFnRdZd0mlLEMkefIQnR8UYMR-aZLBrmDBvbZ6N2BtYTx57tnGMS4r6RqLJ2fjqj0YWktrWsPrg0vhUA2lsjrFApLjp3Lutnc=s2048)

##### Figure 20: Quality control visualisation of the relief annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2CsLGwrYlVcsnSlZfOQzouF5U1KinN7HQeKlZhkkqVSPehwTfwu2x7nsvQ5884bht1cpRyy0iO5DTkIolEg17tr1NQBn7TP-GzQnIJsvxgquBtlkiaKJnY07klM9lC2xbBCxhWTblJqii39RXBME6vhHrzf1n85UTa-rvs=s2048)

##### Figure 21: Quality control spatial visualisation of broad benthic classes annotated. 

## Examples of publications that have used this or earlier versions of this SOP

1.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797572409427659&usg=AOvVaw1t4uASirceH4G5hCM7pOPO)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797572409427701&usg=AOvVaw27papMz1KFdlVocd8NJnuI)[ Distribution,
abundance, diversity and habitat associations of fishes across a
bioregion experiencing rapid coastal
development.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797572409427743&usg=AOvVaw16eh1QSDa1TcmwQDgP8jIW)
[Estuarine, Coastal and Shelf
Science](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797572409427778&usg=AOvVaw2bTZpsVDGnZxnQ307KawZi)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797572409427810&usg=AOvVaw2k8W4XPHDkOEORFaSY__9y)[178](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797572409427847&usg=AOvVaw0Z_nlmhiK9EWHIbUjCl9GX)[,
36–47
(2016).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797572409427882&usg=AOvVaw2Mgn6r0JPXgms2fF9gqty_)

2.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797572409427950&usg=AOvVaw19ebov8PcmsT61fKcVO2pA)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797572409427982&usg=AOvVaw1vbe2hS1S_mk0urNQPxhqX)[ Using
industry ROV videos to assess fish associations with subsea
pipelines.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797572409428018&usg=AOvVaw0ncydqZOfEuSVQ6_6dYAtM)
[Cont. Shelf
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797572409428060&usg=AOvVaw2FmENDcZz8k_ZXnlN2xkbn)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797572409428098&usg=AOvVaw3ODaRhqID_b-5NZgvDLinH)[141](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797572409428131&usg=AOvVaw3Y9VviPPLwr91uVJgtegN6)[,
76–97
(2017).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797572409428168&usg=AOvVaw1L7X5Clv0ZVn190xkEVAHi)

3.        [Bond, T., Partridge, J. C., Taylor, M. D., Cooper, T. F. &
McLean, D. L. The influence of depth and a subsea pipeline on fish
assemblages and commercially fished
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797572409428248&usg=AOvVaw0P5f6Cs0cXjMYKnfOZAbWK)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797572409428284&usg=AOvVaw3ylFJjBwoTT2HZjtFXPFgI)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797572409428316&usg=AOvVaw2h0l2hMXwZTnAat29cnLMj)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797572409428347&usg=AOvVaw3FbnskZ-9hNjIve8EqizbN)[,
e0207703
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797572409428379&usg=AOvVaw06JsWMpxPmGs4SgBr7VrDY)

4.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797572409428445&usg=AOvVaw3jOuqYQswVxg84av5RvWqW)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797572409428478&usg=AOvVaw0u_qjswqtdkLNCfGa1PMaY)[ Fish
associated with a subsea pipeline and adjacent seafloor of the North
West Shelf of Western
Australia.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797572409428516&usg=AOvVaw0E9rJB32c6fuXUSrNuPxNe)
[Mar. Environ.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797572409428549&usg=AOvVaw1fLPFAtPjKuATm5-CjaMnI)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797572409428585&usg=AOvVaw1PDQUldOfCpXoXQiUDcvun)[10.1016/j.marenvres.2018.08.003](https://www.google.com/url?q=http://dx.doi.org/10.1016/j.marenvres.2018.08.003&sa=D&source=editors&ust=1797572409428628&usg=AOvVaw1bjB1R3HfMXGBYjCF7soKx)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797572409428660&usg=AOvVaw3bJAiZp_CN7VCaJJ9fbtrR)

5.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797572409428732&usg=AOvVaw0TJjhQW6zF9YP-XqBTs2Kq)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797572409428769&usg=AOvVaw0l_6BZfxrZ2boWGBn6t4aJ)[ Diel
shifts and habitat associations of fish assemblages on a subsea
pipeline.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797572409428807&usg=AOvVaw2L404KkTdTYnudV1rUAT72)
[Fish.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797572409428839&usg=AOvVaw1ThjA1JHgTzlCADLvHkUv_)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797572409428869&usg=AOvVaw0babjLYiQwnQ536c2BEevm)[206](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797572409428898&usg=AOvVaw3lbMT5sTwal_NMP5rJmWVE)[,
220–234
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797572409428930&usg=AOvVaw0eqY222ajHIM64Iw5JAKVg)

6.        [Lester,
E.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797572409428994&usg=AOvVaw1BaR1OUT0AcF6mJmfKCYqR)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797572409429024&usg=AOvVaw05_dX4rO99DnAXPJ3oXHXu)[ Drivers
of variation in occurrence, abundance, and behaviour of sharks on coral
reefs.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797572409429068&usg=AOvVaw2KE10c2KNSaluyVZw9hngI)
[Sci.
Rep.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797572409429104&usg=AOvVaw1safdRZEHj77cat5xsTZFl)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797572409429136&usg=AOvVaw2DqKQg5hwqx7Xelz56rxDE)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797572409429167&usg=AOvVaw2ibpnJH8BQlWot1wJNTZDA)[,
728
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797572409429198&usg=AOvVaw1pJ_1PBTrfM2S7-Cc0QGzw)

7.        [Lester, E.
K.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797572409429291&usg=AOvVaw1Xsqce1uz0IxrDgs7NrYRt)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797572409429325&usg=AOvVaw1qctEo8lKd8gc2CGLO9ABN)[ Relative
influence of predators, competitors and seascape heterogeneity on
behaviour and abundance of coral reef
mesopredators.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797572409429363&usg=AOvVaw0cLhsK5H555NnE7QPLLI70)
[Oikos](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797572409429394&usg=AOvVaw3QiLZjVmD1_GIPN4cO2qrY)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797572409429424&usg=AOvVaw2WCtOBbSdjRvxmSRxz293s)[130](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797572409429453&usg=AOvVaw3LALZANzd04BFP1ZZl-KA9)[,
2239–2249
(2021).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797572409429485&usg=AOvVaw2hsIUsJpNewtx9wr4piSxw)

8.        [Rolim, F.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797572409429550&usg=AOvVaw2VctpEHGnmjU5ktnhcxalB)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797572409429587&usg=AOvVaw0zz92nR3Dsra4EFZj3KHkx)[ Network
of small no-take marine reserves reveals greater abundance and body size
of fisheries target
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797572409429625&usg=AOvVaw1FRPfUs6e7uC5Y34oASGsu)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797572409429655&usg=AOvVaw2NF4K9Q7UJObFHrZ7z1QiL)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797572409429685&usg=AOvVaw3dbrobSLkt5hRG0WmXGz4s)[14](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797572409429715&usg=AOvVaw3ogJCHWT3WCe5DHt6eGy0g)[,
e0204970
(2019).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797572409429746&usg=AOvVaw1lxutHfqNwMLNIZwE13AI6)

9.        [Rolim, F. A., Rodrigues, P. F. C. & Gadig, O. B. F. Baited
videos to assess semi-aquatic mammals: occurrence of the neotropical
otter Lontra longicaudis (Carnivora: Mustelidae) in a marine coastal
island in São Paulo, Southeast
Brazil.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797572409429825&usg=AOvVaw1IypNJPz69BhL-R28Za88Q)
[Mar.
Biodivers.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797572409429856&usg=AOvVaw34-0OXdyQAo3jO_59-k_zo)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797572409429886&usg=AOvVaw3maOg5_27TjndbtkoIfvxI)[10.1007/s12526-018-0868-7](https://www.google.com/url?q=http://dx.doi.org/10.1007/s12526-018-0868-7&sa=D&source=editors&ust=1797572409429923&usg=AOvVaw13bGj4zWhg_M7dRALkhmu7)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797572409429954&usg=AOvVaw2YA2_JIA_T41COPfCmXtQD)

10.        [Haberstroh, A. J., McLean, D., Holmes, T. H. & Langlois, T.
Baited video, but not diver video, detects a greater contrast in the
abundance of two legal-size target species between no-take and fished
zones.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797572409430032&usg=AOvVaw2wSZV6CPWLpZi-3zLkMz4G)
[Mar.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797572409430070&usg=AOvVaw1oDlIncJDuvLygKroOjRH0)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797572409430102&usg=AOvVaw3MZS8zRWFeWdZoMGhZzCcC)[169](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797572409430133&usg=AOvVaw1kZP1iuLPBb6b8Syvvyi22)[,
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797572409430167&usg=AOvVaw3qGNH3i5UqQvCAkp6-3Zxw)

11.        [Piggott, C. V. H., Depczynski, M., Gagliano, M. & Langlois,
T. J. Remote video methods for studying juvenile fish populations in
challenging
environments.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797572409430247&usg=AOvVaw26FYPihfJQseKW1-1-mqED)
[J. Exp. Mar. Bio.
Ecol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797572409430279&usg=AOvVaw1S-idIpjBl43s5qy5SozAe)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797572409430310&usg=AOvVaw3vBiVg63UBVARfkf1qFKtZ)[532](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797572409430340&usg=AOvVaw0dCOXUgF8ff2EqNIGQH9cd)[,
151454
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797572409430372&usg=AOvVaw0-Q579_ANaSn4tNBvBH8PZ)

12.        [MacNeil, M.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797572409430444&usg=AOvVaw0TTOVFvZmsj5guhQA6maB5)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797572409430478&usg=AOvVaw2qfSyv1xAr4pFaPoph0uE5)[ Global
status and conservation potential of reef
sharks.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797572409430513&usg=AOvVaw3TswrxDi74RYdiyw0bzQAH)
[Nature](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797572409430543&usg=AOvVaw2ld2wwss-SuBI3uP_zD5O4)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797572409430573&usg=AOvVaw1KgLy0OdpL5YIr_8JkwVSs)[583](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797572409430603&usg=AOvVaw3gTHMeWhO6WOvtkxYY1a0e)[,
801–806
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797572409430634&usg=AOvVaw2zZrV3_a9Npy8qD4_Z37rp)

13.        [Goetze, J.
S.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797572409430738&usg=AOvVaw1iKqX52zRcpEJ7I2ju_LhZ)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797572409430772&usg=AOvVaw1JbeSM4sIDyU5p34_FCxov)[ Drivers
of reef shark abundance and biomass in the Solomon
Islands.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797572409430807&usg=AOvVaw2_ofbq3BqlD0W4mlelmp9V)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797572409430837&usg=AOvVaw0Lo5DHN2I4sS6N5lweSWFS)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797572409430867&usg=AOvVaw1hvBgOzEPcD3l0uw-Lh5r9)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797572409430897&usg=AOvVaw2DfSGshAgG6VKzux_JhqZ3)[,
e0200960
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797572409430928&usg=AOvVaw32JJntNoA_GqWP0nf1pCVO)

14.        [Wilson, S. K., Graham, N. A. J., Pratchett, M. S., Jones, G.
P. & Polunin, N. V. C. Multiple disturbances and the global degradation
of coral reefs: are reef fishes at risk or
resilient?](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797572409431010&usg=AOvVaw33jg01p6wjRj0vMv6faXzV)
[Glob. Chang.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797572409431048&usg=AOvVaw1aPUn6Zc8ljO6SNzW1j4Nx)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797572409431083&usg=AOvVaw3EUQ62WTud_3ZA_wp8XoSk)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797572409431117&usg=AOvVaw2fghEyxmH6K8OGr9gTau2c)[,
2220–2234
(2006).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797572409431151&usg=AOvVaw0ElsJe1O_S288MOgT3Rzdl)
