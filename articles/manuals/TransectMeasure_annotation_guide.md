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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797571668636265&usg=AOvVaw2r9kdnHtz3STD-8x5NFurp))
and benthic complexity (Polunin and Roberts 1993).

The annotation approach is rapid and produces point annotation-level
benthic composition and mean and standard deviation estimates of
complexity, which enable flexible modelling of benthic class occurrence
and fish-habitat relationships. A set of scripts to ensure quality
assurance and quality control are also provided.

### Brief explanation of the methodology

1.  Classifying the benthos composition

Our recommended approach to characterise benthic composition utilises
[TransectMeasure](https://www.google.com/url?q=https://www.seagis.com.au/transect.html&sa=D&source=editors&ust=1797571668636828&usg=AOvVaw2KaAD0e8koMmCnn7UOcNoc),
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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797571668637067&usg=AOvVaw01N77X7FugJ9MFmm2vMTx9)).
 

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797571668637631&usg=AOvVaw3DSvGfuQEedkIR3q4LMLCF),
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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797571668639793&usg=AOvVaw3ywF5UX411Zn6FZk5TTmd5) -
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

##### ![](https://docs.google.com/docs-images-rt/AIpPl2Am2g2t2mUyjhFHRCbCua1IDpTjg8xPAkypdW5UL8kcFigIz-ZYB6AeNghfrXolhzNJG7ASCoUn305kROTozQsyM-SC6SXnDF6wL82EuYsIApomwgNIJDygDJ7jgiv4qryasWElX-dWovLHoe4qAgvdXsa7rG-ZGVmv=s2048)Figure x: Saving the measurement file. 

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

![](https://docs.google.com/docs-images-rt/AIpPl2CRfoM1Uyu_YDnPR1Aj4W-YGu_KLv-bBOVD6Z-DnhWwZAOSVq2pBn-uvS9AgKmtk8zKk6lQX_q7AXIjATj64rlPB4PeJASc_CJJW6pwylmU5aJDxoTqbvC6PUeVRCSO8ej8hi38Kkq4p4yPv1EkJfIplzcwOkKe6Rab8PY=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2C1H7y7m9MJM6TlOiJQDOciOCjN-MAfvXeJWqfZHgUVzBRIpqNyh0FFCvp1I5YS1PLrxg3p4Ft_tfrnjVRcWo6ubfGDjdpvn3sk67GdchU2zbC42I7Lic_a2rkRDQadJLecSOJ7zvMgeDyoh4og6b7dYiSk7yRRM5c6e9Y=s2048)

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
[CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797571668648882&usg=AOvVaw3XL7JpOXYlByLfYqZSd96w) -
‘Schema downloads’. 

[Here](https://www.google.com/url?q=https://docs.google.com/presentation/d/17UJJwhTpNy2hRC4jBb_Hz24ppvlwIHj1dMp-URR7bc8/edit?usp%3Dsharing&sa=D&source=editors&ust=1797571668649134&usg=AOvVaw0GRH3gdkA7iK2FrhWTOf50) are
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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797571668649782&usg=AOvVaw0Cfkifs6wWWEtj_kbCxEAr) -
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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797571668650979&usg=AOvVaw0eDW8mW1TyVI3e_y3OzmG2) -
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
  ‘[forward-facing-benthic-composition-annotation](https://www.google.com/url?q=https://github.com/UWA-Marine-Ecology-Group-projects/forward-facing-benthic-composition-annotation&sa=D&source=editors&ust=1797571668655447&usg=AOvVaw1BJMhyIaKHdloaq0Xwr0ly)’).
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
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797571668656644&usg=AOvVaw3sj4oUo9HTUZZEIHsZHLjH)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797571668656730&usg=AOvVaw1NhiQg16GGcVrIsOrurjUh)[ Distribution,
abundance, diversity and habitat associations of fishes across a
bioregion experiencing rapid coastal
development.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797571668656805&usg=AOvVaw1AVNmFvFRqhxlbLH0fS30u)
[Estuarine, Coastal and Shelf
Science](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797571668656870&usg=AOvVaw0UucwTW7SnIa45cHK6Zi7p)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797571668656932&usg=AOvVaw1m75A90yyP9pa80MXjmCzc)[178](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797571668657006&usg=AOvVaw18tcdTay2FL0ad8l3dPJJa)[,
36–47
(2016).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797571668657071&usg=AOvVaw0ItL3vy51MrTCEgQ53S54r)

2.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797571668657204&usg=AOvVaw1htEW5r3hyTilO4lvejaMo)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797571668657266&usg=AOvVaw3Q-4LuLazIYoqBqmAi14pL)[ Using
industry ROV videos to assess fish associations with subsea
pipelines.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797571668657335&usg=AOvVaw0XZFWW1eXdxHo4zeIkQnmo)
[Cont. Shelf
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797571668657398&usg=AOvVaw2KfmPyXBBmGYwCzy5A0MsX)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797571668657457&usg=AOvVaw0a-bvzmZ-e_IEgKIzBPk1k)[141](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797571668657518&usg=AOvVaw1Ld4SVd6DymL2yHsylOFEq)[,
76–97
(2017).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797571668657583&usg=AOvVaw0AIHGR0bCWoAgXpjJXs5DT)

3.        [Bond, T., Partridge, J. C., Taylor, M. D., Cooper, T. F. &
McLean, D. L. The influence of depth and a subsea pipeline on fish
assemblages and commercially fished
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797571668657731&usg=AOvVaw3cCikfN3zswHiVGJ6jtw73)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797571668657794&usg=AOvVaw3HsQw0k8FbHojiAtw7Jpeo)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797571668657855&usg=AOvVaw2TzwsaFsK_H_cCE4I7gRvr)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797571668657916&usg=AOvVaw3-kuMS-ITs3kWphuVANnAs)[,
e0207703
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797571668658003&usg=AOvVaw2xY9D5g_vZwn_8XC-lgyB9)

4.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797571668658139&usg=AOvVaw1VwldcbTwPHcA26tujeIN1)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797571668658203&usg=AOvVaw280xM4mA6GUiHz6IGssVn8)[ Fish
associated with a subsea pipeline and adjacent seafloor of the North
West Shelf of Western
Australia.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797571668658277&usg=AOvVaw3DEu60SXzfvtRGcoqftS_6)
[Mar. Environ.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797571668658340&usg=AOvVaw1ERsXwmpa6s7xVFGNn_D1z)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797571668658401&usg=AOvVaw3OdeTnPWbCN0gBtN1MMrYP)[10.1016/j.marenvres.2018.08.003](https://www.google.com/url?q=http://dx.doi.org/10.1016/j.marenvres.2018.08.003&sa=D&source=editors&ust=1797571668658473&usg=AOvVaw0C5Iq_PRiw8IOP1W4oBj3m)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797571668658535&usg=AOvVaw31Bco6tcmauCohMRmlSX19)

5.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797571668658665&usg=AOvVaw18dlFzD9wimtIf7-vMjE0u)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797571668658725&usg=AOvVaw2nzkuGpWz7GwxgNqfCaRBQ)[ Diel
shifts and habitat associations of fish assemblages on a subsea
pipeline.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797571668658794&usg=AOvVaw3LXFu5n1X5ebPT-Y8KQVqi)
[Fish.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797571668658857&usg=AOvVaw2qJr0bncmbqgrEyV7lmDyc)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797571668658967&usg=AOvVaw37PoGKyRq7D2lKTtZEVgKx)[206](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797571668659033&usg=AOvVaw1UYyj3okd5Sh7cGKQGmBSX)[,
220–234
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797571668659110&usg=AOvVaw2zhC3H4RNs9UWlZeo-f2jY)

6.        [Lester,
E.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797571668659246&usg=AOvVaw3dBUGWyVRbJGpdMLCBqASt)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797571668659310&usg=AOvVaw1vspZNkAdgKjEk1S-a6aCz)[ Drivers
of variation in occurrence, abundance, and behaviour of sharks on coral
reefs.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797571668659380&usg=AOvVaw2GofMv-cJ-7_4P0lPH-kDW)
[Sci.
Rep.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797571668659443&usg=AOvVaw2kJzSQU61LS7eGuQRKjbex)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797571668659502&usg=AOvVaw0OxJt5viIill7WbBfDJJL5)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797571668659563&usg=AOvVaw1pBM5zx99XLSWIiNMDFe2l)[,
728
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797571668659624&usg=AOvVaw1XgDdlK76JyMTqoehFLOFu)

7.        [Lester, E.
K.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797571668659753&usg=AOvVaw08r1aRKgF7_t3_ESIKctj8)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797571668659815&usg=AOvVaw2O8JZbLm5V71CSg2DirNu_)[ Relative
influence of predators, competitors and seascape heterogeneity on
behaviour and abundance of coral reef
mesopredators.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797571668659889&usg=AOvVaw1IHSvA5SAtb9DTyEfsaCSg)
[Oikos](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797571668659969&usg=AOvVaw1lsjTYxpFKSMRGEKoiza7r)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797571668660034&usg=AOvVaw2f_v_LzW8KpRJFeTLht08J)[130](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797571668660094&usg=AOvVaw3y76evc_eC-SaC4tSry0lm)[,
2239–2249
(2021).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797571668660159&usg=AOvVaw3UYApumPkgpIkn-6goW71o)

8.        [Rolim, F.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797571668660289&usg=AOvVaw0989dTQRRs1Mog7npvsUcr)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797571668660356&usg=AOvVaw0fte8GyFSyqFlePYZkjsP3)[ Network
of small no-take marine reserves reveals greater abundance and body size
of fisheries target
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797571668660429&usg=AOvVaw2fWnWMy-8ir_NmB5oqoxds)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797571668660490&usg=AOvVaw1GuVNmc-ys3Det2JG3Vvl3)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797571668660550&usg=AOvVaw2jEwVHqt__F2dYU_V6DMca)[14](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797571668660610&usg=AOvVaw3i6nWbcAb1n0ZKLodic-Bo)[,
e0204970
(2019).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797571668660672&usg=AOvVaw0nvI1iY3VkR6RJY46AZIGF)

9.        [Rolim, F. A., Rodrigues, P. F. C. & Gadig, O. B. F. Baited
videos to assess semi-aquatic mammals: occurrence of the neotropical
otter Lontra longicaudis (Carnivora: Mustelidae) in a marine coastal
island in São Paulo, Southeast
Brazil.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797571668660828&usg=AOvVaw2e0JUXV-ue9Vcs-gGKX2_8)
[Mar.
Biodivers.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797571668660891&usg=AOvVaw14JKCegfhdgpn4bNMn5xRo)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797571668660960&usg=AOvVaw1Nu2EVbnTaqWXkWemNgay1)[10.1007/s12526-018-0868-7](https://www.google.com/url?q=http://dx.doi.org/10.1007/s12526-018-0868-7&sa=D&source=editors&ust=1797571668661031&usg=AOvVaw2R8yxZ3NJS2nlTiuHtsalK)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797571668661093&usg=AOvVaw2V0KH33xciShbdFR-uw9Ad)

10.        [Haberstroh, A. J., McLean, D., Holmes, T. H. & Langlois, T.
Baited video, but not diver video, detects a greater contrast in the
abundance of two legal-size target species between no-take and fished
zones.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797571668661244&usg=AOvVaw33LnCN-Z7vTRdp51eFtHSu)
[Mar.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797571668661310&usg=AOvVaw2uiXvL9qwujcVFrL3ivG_l)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797571668661375&usg=AOvVaw1Z_zUF2cxd6Wip82fymXKU)[169](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797571668661435&usg=AOvVaw2W_Wq_Wz0UbDGF93bJ_PQe)[,
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797571668661495&usg=AOvVaw0-md_A-cSX02EDO0G2f7IW)

11.        [Piggott, C. V. H., Depczynski, M., Gagliano, M. & Langlois,
T. J. Remote video methods for studying juvenile fish populations in
challenging
environments.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797571668661640&usg=AOvVaw1YVEQ1MYQdDEgak1w219BD)
[J. Exp. Mar. Bio.
Ecol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797571668661704&usg=AOvVaw0CaLJBdVdy3KuxsfWyTtCA)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797571668661765&usg=AOvVaw1MsqeLw_boIZof-NUU-xf-)[532](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797571668661825&usg=AOvVaw1574OXn4DQPnCe0OiXMbO0)[,
151454
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797571668661886&usg=AOvVaw0QNlK-MPw9b0r3vEv2mRlS)

12.        [MacNeil, M.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797571668662022&usg=AOvVaw1taGdJIt2Qu9fEZWZP1sV_)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797571668662087&usg=AOvVaw2nhDoaRa3K37VI6432nAGf)[ Global
status and conservation potential of reef
sharks.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797571668662155&usg=AOvVaw0oi1GwutlSOzenyD25hQ3f)
[Nature](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797571668662215&usg=AOvVaw1icqLO9OGIm_1fvH2njk8J)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797571668662277&usg=AOvVaw1i0hQ7KUzPG3pZjhEwZ_IF)[583](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797571668662337&usg=AOvVaw1KVeG7Hi2z4Mbui186-l8d)[,
801–806
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797571668662402&usg=AOvVaw3ELzLih_YR9GQPmrxFGOyh)

13.        [Goetze, J.
S.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797571668662531&usg=AOvVaw17IQdVv6yxQEVf-uNHVtfw)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797571668662594&usg=AOvVaw3gNCs7kFCC1a8rWBaj9gCZ)[ Drivers
of reef shark abundance and biomass in the Solomon
Islands.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797571668662661&usg=AOvVaw2RZqxJKIn2OLtQQITsYh45)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797571668662722&usg=AOvVaw1czZMsyfpsGLNCvSjDXr3p)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797571668662782&usg=AOvVaw2wCKxgesy1bXFU977SWRuV)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797571668662842&usg=AOvVaw0CVl0sCXuZsFDYy1i44NfG)[,
e0200960
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797571668662904&usg=AOvVaw2fvU68seh53MfDP1EI7jJL)

14.        [Wilson, S. K., Graham, N. A. J., Pratchett, M. S., Jones, G.
P. & Polunin, N. V. C. Multiple disturbances and the global degradation
of coral reefs: are reef fishes at risk or
resilient?](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797571668663061&usg=AOvVaw0Aq4nTyAv3gctoH5evS5oQ)
[Glob. Chang.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797571668663125&usg=AOvVaw3VHoc466z2ER76mDL_86R2)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797571668663185&usg=AOvVaw0ubJ4_mFIuR-FpknaERyrD)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797571668663244&usg=AOvVaw3_r7aUXKVZyEfXaxagLrVZ)[,
2220–2234
(2006).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797571668663307&usg=AOvVaw1nHI6aS4hx_Z9MKUS583Uw)
