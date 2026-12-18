# TransectMeasure Annotation Guide

[ Download PDF
Version](https://docs.google.com/document/d/1c0lo-wQbJqHk0GPm824wP3o2zVROBeT_G25M46eV6js/export?format=pdf)

![](https://docs.google.com/docs-images-rt/AIpPl2BV4eN4wRI5bSyJqknmaYN-eDGykPmIdVuw5Vq70ha7nQ6N9Zjy2srdKACYB8Ezir97dcBVlLrcBqO4F2FBpt-zh8jVi1PRhXyPo2i-7go9RBoxluXRxyQUIWEagY41vi2sNnMCttxUnv_nHT4vKq3heQAJFdWA7spd_qA=s2048) 
     
![](https://docs.google.com/docs-images-rt/AIpPl2AmJZ5Sg3imj-IVLXtq8dBpSELwWmpZOGJAtHl-UlpbBhoghEjRiETmAf4EQEUIgyABrjwNF6uS-bNKAdNg_rKdU33QYe5GhxJW2CVK7JFKS2rvEMJh7om6_tSvmz9UjRwbXN1cEW6fKAK0GMPNoVo5lEbM6OPQpo27V7I=s2048) 
 
 ![](https://docs.google.com/docs-images-rt/AIpPl2AN_lI0jkALZRW5tgTak4t65xX0zPk8gCwPZh2r5bfsxdRaTv-kK7jD6PHMRdFV65rglGvPfCwmLVONPBPHZGyfU2HJK005kPhbLXYR9wMbZuMr5x2igwqr0IM5GYl3k8ybwxmHKpK_zpKcOLSBunuCMGY7a3crPV0ph_E=s2048)

Annotation guide: benthic composition and relief for horizontally facing
imagery

Updated: July 2024

![](https://docs.google.com/docs-images-rt/AIpPl2AdHR_NRpWVbtsy3ZHYIGzq31NOVWApxlkMXavKCNaiAbxGO2nZRb43GDzr78bZHDBHDwWksrMBCSyq9BtPrRDh_d0b7fjUIHu2UCcDPMqa4lO3m4E_6kcackWY5ZnNLhuYU5Ihoid7zt2Zduk44vlY_lh1h5ptzTGMrxQ=s2048)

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797564588035001&usg=AOvVaw0NBG1JmqN7WxCXCtCtHn44))
and benthic complexity (Polunin and Roberts 1993).

The annotation approach is rapid and produces point annotation-level
benthic composition and mean and standard deviation estimates of
complexity, which enable flexible modelling of benthic class occurrence
and fish-habitat relationships. A set of scripts to ensure quality
assurance and quality control are also provided.

### Brief explanation of the methodology

1.  Classifying the benthos composition

Our recommended approach to characterise benthic composition utilises
[TransectMeasure](https://www.google.com/url?q=https://www.seagis.com.au/transect.html&sa=D&source=editors&ust=1797564588035621&usg=AOvVaw0FPaixbuvidclTtCrDuXW5),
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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797564588035854&usg=AOvVaw2PAxI8EhiWg6pbYBIONgD8)).
 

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797564588036398&usg=AOvVaw3q3ZtBDJYbtKf1h_Mu0Dpr),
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

![](https://docs.google.com/docs-images-rt/AIpPl2BmQieECfKfWPCqB4y64KnKsypwQVYEe1avaMLR1qlsTxoQcJu-Jlf8O11Dtf1gIxlOr74SXT_e7-PwRMtFqwvveKPFV5DKwAYxGjtRB5RtUSUYljl5jHezZFr15xPTnljfiwC0uM3x3Tma767ri7PZgLkWvevsiuE=s2048)

##### Figure 1: TransectMeasure initial opening screen. 

- To start an analysis for a new set of images: Go to “Measurement” \>
  “New measurement file” ([Fig. 2](#h.xxy7mnve9pur)).

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2D7VYZ8LnSB8oUo_1o0QmjqSs3xdySC7tvJZtM_Di5-epH1E1Fcsd121IRLcSr7FQOSsF1BYHHAfBeHb0fvmW2wYilvXQgTWz6-HSm6mcSw73moR_R4DsmdmtR1e0Et52TAK8RbrLmnfe-mifjduyoC4UUlhdgCCiv8lA=s2048 "image_tooltip")

##### Figure 2: Creating a new measurement file in TransectMeasure.

- Locate the folder where your images have been stored: Go to “Picture”
  \> “Set picture directory ...” ([Fig. 3](#h.5braz3xbt2)).

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2AodYZk2ILaahrDMcJsa95M75RmaT6QO8QEyP75rb5gj3TiNOLfyh2fSeyPZExuKjVqgUanzIobU6y-xxIB4jQNX3rvNADSiEajCC8Q-LMDwgRncB5nCxia7nbfqJlkFZicIpD-6-rdAn2NC8pq6YgKVXO_tiB0bEg=s2048 "image_tooltip")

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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797564588038690&usg=AOvVaw0iGwPlPCI3ZMWo5Ez87ls8) -
  ‘Schema downloads - benthic-habitat-annotation…’. See [Levels in
  annotation schema](#h.cf5m2n6emqar) for more information about
  choosing a schema.

![](https://docs.google.com/docs-images-rt/AIpPl2A3lUc--5D56GkajzC5jL7FS1qxKA_hNkvBqReG9a7IguXu4ikrkM6Ofotk1e3Z68KRtRK2S-QBFumvjs6CO7-kT0v1Ke7iqu-UX9dN8KpW6LCE37BjOOywDE8ICa0b-oJuDMVUN4eaxlAPwfYwyi7-S8_2NEXNFTU=s2048)

##### Figure 4: Loading the attribute file in TransectMeasure.

- Set the information field names: “Measurements” \> “Information
  fields” \> “Edit field names” (This only needs to be done once per
  user per computer).

&nbsp;

- Field heading 11 = “campaignid”
- Field heading 12 = “relief_annotated”

![](https://docs.google.com/docs-images-rt/AIpPl2D734g6eX8TzjIEWThHXr36f4YS3QTgoJS47CQ0RwNaegzcJsAUSaP0Dqe3pTGnWPTciOXusYXgtD-ijuZjvFRu5d0Mk6L8yuWYpHLzzEXG5V2gOHWccKHUVuklW5OfDCnbmJu_FHhhjakDzw_tUzudsTGno87madjl2rw=s2048)

##### Figure x: Setting the information field names.

- Save the observation file: “Measurements” \> “Write to file” (Fig x).
  Our recommended file-naming convention is:
  ‘campaignid_forwards/backwards’ for BRUV imagery, and campaignid for
  BOSS imagery. We recommend saving your measurement files in a
  dedicated ‘TransectMeasure’ folder for each campaign, and periodically
  saving your work throughout the annotation process. 

##### ![](https://docs.google.com/docs-images-rt/AIpPl2DtZMbrX26AY00n99BYNoVUmkVr1fDMMjzBeLslEgjv5RDuzth2r84nLKS0gdCoxZu51RbackvVT-617otbnY7HI_B2QSzlfBnYiaS9Y1g3RZCMgxgwn5oSkGv47AJ2Sy8uMpj4TymnxqdiS_NbP0QpE6aFNd52r1fS=s2048)Figure x: Saving the measurement file. 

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

![](https://docs.google.com/docs-images-rt/AIpPl2CeZxG5xpbZk-fPozOl5jNtCPRn36RGVGQohTCh9L02Y7y_baY9l83CyqHk_VfZqff4JIGu4qOmBl94r1aE1hJUqh5ypLZkXAgzTH8aeYvzFzWvd7hhokUnGQXH6T3F--Fch2PmX_vB_wucEL3IBrEbgoHsjm68WMQI2Jg=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2DfFkLzPI5DT6nWz1n25TP4CRSba0bD00Qu0cJKQ-lV5mAijwhdVokLzArBr07sTXvHAGT1y3XgJ_qXelJsB3UdSG6R6Pkp9qYVzygVrTZOsexPfdPqXQAv6mUHxAIgKSE8puIuXVl6wxsReRIQ4589A8zfZcWPoHEQiA=s2048)

Figure 5: Adding a new area of interest in TransectMeasure.

![](https://docs.google.com/docs-images-rt/AIpPl2AKMFB-fhaNRmSpaKGXFc79g9Ghf-gTv5FGFoSkBUNqdY7_aKZ6aI1i8NTbFKEPLWut0tt6thZqWELPop0ddg4DFOZBqwCzokbfgZkx6w4fWR1-b7Pq1lBbB3DItyXyuAHz5Q_u5gcywGlVM9HczsRE-i6b0Hmn02UFVkM=s2048)

- To set up the random points:

&nbsp;

- Go to “Measurements” \> “Dot configuration ...”. And change the
  settings to: Random dots, ‘Number of dots’ = 20 (Fig. 6). This will
  allow you to classify the benthic composition according to 20 randomly
  generated points over the lower 50% of the screen.

![](https://docs.google.com/docs-images-rt/AIpPl2Cq7HUMMo1AqUvsb9vtV5Y08KetVKIbNifAa3TcQOFQrndV6dxKGEpHTD_KyfM1uQoL504thMOsQmAJKkhHozIIX221y-SEpfkqT4QuoxgMQCDInG0tLjmJ7FNsCOtwcS3gS3U4MTC5qCXFki6IsROr8IrBJu1YSDLjJA=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2DYccdOSI5uhZAd8ZZQuFDvL1f5Pa8PxgLQMweNhj6adYI4PTNpP_pe4G-7ft6EU3CE3JMYy5HDAloZhp8HuRVU7j4e-ahn1T-FERZU1p_hVVF60qQDD4bEiXbBilST8HUEblnJsGsnL1pVwpPJAtIjV0392Z1MlL3m7l0=s2048)

##### Figure XX. Total number of images/measurements in the TMobs file.

![](https://docs.google.com/docs-images-rt/AIpPl2CPBQ9SPDqRnwN15yaBwLungfkwNGQgdQcxNP55VSwjkfiPOwjXUd5lm9pIK9H4_TfSq6IJOojUJi6MsJ7bihwk4h-sg3moiSZ-6sqTVtgbsgjA2Gr4rZYwls6FPEeMmj-IWBJJB3UUxVTDfYhokIjkBcjUMQYGwxeO6Q=s2048)

##### Figure 7: Adding dots in TransectMeasure.

![](https://docs.google.com/docs-images-rt/AIpPl2CrDOZ1GDw-l6AJop62S7bO7aGnRXRE_hbJ0SqmzCV37smHUAR1FaMLJoHY9kKXpB32oN4sEWv0keLaqR33AR3Wa-Ms8fgHxUyWwENq5-svjr0jkUPUHcZUPv1tP6DVH1pe1Mo0pN9PDWddD6aqtc0Br6Nb7CI5ElxW9qc=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2DlzPJw1bl9hmNzboCRSfYC-E0xP77tmwp5aIwNupnG4BwEpa_XM3dAL_MQLQaGbvBkmvk5iSh5IPBJzRHMMC0MoJNu4bBFP9ifpEDwFYbZt6R4-5WJFCav89WCAoZ4evEQSqPTvlltZ1DyoRQFi0Mcf4o5JlLa2QP_=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2AhapitoTvUPzbbYOE52MM_TU9WT44o6GrfB9qL1bFLlBmHoi_T7aze3FQjjD6nw7Z2Q_vEgFBk4ErkZ-TIZaQXOk6OugxmoviH_TbmkqFlmcCgSu5P9s0oQpXzto-0syNrPyxLTrJWYwK0ikbGPKQHfhPsqWaBe4NpB6w=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2DpG7EUrrOWK60b-yHN8gPmiTbGFoGIjz9M-oP3yvmol2ltsH1EDWcb66xO6KU7s92KpfWJ0_evT58DvfU-3axmLT3OZ9qFhL1Y2eC26cgmz7iPEU2RfGeys2oc3bjoDqHjgeH1X9NhyMSXjStwN4gyXEcx6Hudqnuy=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2DmMa9TvfRfjhGL8eL6yFRhdpII49SAawiaN1m2Mnd8c_6kRXN_7eEup221F-zKpYcEVqKV_Vuq9xjg98G9RyT8wYKhwpeAdR416a78onXzjP56ec3bL6r5Yq3rStzPMZCyBRO4MDE2a01FcOx1WFUnL04JQ6T7GgnatEw=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2ApwoI12sQU2ZQd7GHHoORSpp6L7UEHoZHEGH7IXK-ygMN5t0VtXsBuDy9phZTtoDDSnsmbvDZhKY8IbXnNnZeKrAPxMZ6zCWKMm0cJshT4hI65UTa_cenpU2D4gVRlBBuLLuCgqOWxHFEB7x4QCYjOUEXMIeMa5kokhh8=s2048)

##### Fig xx. An example polygon selection made around multiple annotation points. This selection allows multiple points to be assigned the same attribute.

![](https://docs.google.com/docs-images-rt/AIpPl2CXwiSBJQMNedtMB0iFJAx9JwEkoSquAQFHImjg4MajYEdf78R6tFG6qHcuLZsGxQalOqN5jWxzRlrdOGXimNuWIaoP3DFLhmEC2tFVSOmGFP9c2G93OdjzAOSpLilG24unhRCXZ4_H83_O8uHWNtunCXaMiUmPUS_IwyA=s2048)

##### Fig xx. Editing a polygon selection to assign multiple annotation points the same attribute selection from the schema.

- How to change level of schema

##### 

### 4. Classifying the relief of an image

A separate schema for relief is available for download via
[CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797564588048479&usg=AOvVaw0MOcmNL8FWMBwL51YQyqrf) -
‘Schema downloads’. 

[Here](https://www.google.com/url?q=https://docs.google.com/presentation/d/17UJJwhTpNy2hRC4jBb_Hz24ppvlwIHj1dMp-URR7bc8/edit?usp%3Dsharing&sa=D&source=editors&ust=1797564588048734&usg=AOvVaw0EFLOTIFjQmWMty0mWEj-X) are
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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797564588049423&usg=AOvVaw09Mbem3dfKC3627w2hf1ST) -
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

![](https://docs.google.com/docs-images-rt/AIpPl2BfqBc6nRIGhA1h0a_-1MJCXPPrfrvJI6EbGD-2ogcy4RMFFIEZ0HOCha8OLIORpW-e_M7Clc0q_Rextj7adDlhgfaEWDHMSDnjZAOGSL3DyVKEMMrBgYcph8n59Bq03bj0e62KwBoxD3pppd8KCjSP5vd_M9vrmCi2tw=s2048)

##### Figure 11: Setting the dot configuration in TransectMeasure.

- To overlay the grid: Right click on an image and select “Overlay dots”
  (Fig. 12). The name of the image will then appear in the table to the
  left of the image.

![](https://docs.google.com/docs-images-rt/AIpPl2CPBQ9SPDqRnwN15yaBwLungfkwNGQgdQcxNP55VSwjkfiPOwjXUd5lm9pIK9H4_TfSq6IJOojUJi6MsJ7bihwk4h-sg3moiSZ-6sqTVtgbsgjA2Gr4rZYwls6FPEeMmj-IWBJJB3UUxVTDfYhokIjkBcjUMQYGwxeO6Q=s2048)

##### Figure 12: Adding dots to an image in TransectMeasure.

#### Composite imagery e.g. BOSS

- Annotation of relief will need to be annotated in a separate
  TransectMeasure file (.TMObs), which can be set up by following the
  same steps defined in ‘[1. Load images and attribute
  file](#h.qynxz9u1xouc)’.

&nbsp;

- A separate attribute file is required for annotation of benthic
  relief, which is available for download via
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797564588050749&usg=AOvVaw2QxGWDNpuj3i47Gnd6CNj6) -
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

![](https://docs.google.com/docs-images-rt/AIpPl2D67C677K7GyWcOkbipRs3VwAcv7wuOgiwTCAhM2Z1p-O6jDogDkP066mz0Sid5lsJ4OviNaQwo8plwTAGlfwZOigZ_4eNJ-D9dRpQjtsQn_6-Xo33H_cTcAtzZ-mw0RFTfHmUm5p01--hGnR5uae2tgtm1ZHUFgbaJFNw=s2048)

Figure 14: Example of a stereo-BRUV image annotated for relief.

------------------------------------------------------------------------

#### 

##### ![](https://docs.google.com/docs-images-rt/AIpPl2C98_sYJYaIcfg-SHARU1g_YW7exXrCSi4j20wI3BzbeEXznTZezxzJZx_kWO2hkBB5nziRyuYvM3kRcSd6LCxKKqv2QUip7MzjazIfwfHGmm6DyhSjatKgDaD2NMcprPHgFeI5iydZWaqqdf0gbNgwcWwZACH8lnNJE28=s2048)Figure 15: Example of a panoramic drop camera composite image annotated for relief.

### 5. Exporting from TransectMeasure

##### 

- To include frame information fields in the data output: “Program” \>
  “Current settings” \> “Include frame information fields in text
  reports” = “True” . You will only need to do this once per computer.

![](https://docs.google.com/docs-images-rt/AIpPl2CUojbno7CProOyKZZW5dvQ7wYx37IZEpyKQXknfNaOaZDA7nKacIcOeXLRpYJ8DbERfMxsfG7MY4dmMrkrCybwtxEs-O71HdLuu3snUrbNwUusqysJtZRB0l0zhr3NSBW5GG1EfwmpCGjPNLyVkpq6DzRzZqM7yWtYNhk=s2048)

##### Figure 17: Changing current settings to include frame information fields in text reports.

- To export text file summaries of annotation data: “Program” \> “Batch
  text file output ...” (Fig. 18)

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2AxkcfjIvx6SHfC4XquGnrtK5vMaCyl_-VzqBx5CyewAfhm1sLQYUn9T9VYhmEFJl0a_-HfffvonVr-dn_Wlq0OIizDwhLVFLTF5RXlub0f6QDbkbFBl9Qe3Ut-IURpvFzolkZWKM3XjVWNw_oh8uL6sa2HW-WudO3jLw=s2048 "image_tooltip")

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

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2C2GqY9qkqmGaZnoCMPYutOfSVJ3WI6-MJm0lrvtY_Fq46lOm7CIRfXQcHCwG63C18BjXPE79kmgqkUAEPpbq6981u2Fw5wxzvxvqCrBoKWgZQmtyTy1ugpeaiwnX4q5vn1Z56vN-b3zeAA5WZgoCK_VuGokDnwsEU=s2048 "image_tooltip")

##### Figure 19: Input and output file directory options for batch text file outputs in TransectMeasure.

## Annotation summary and quality control

All corrections should be made within the original annotation files to
ensure data consistency over time. We recommend the following approaches
to ensure quality control:

- Check that all annotation points have been assigned values (see R
  scripts included in the GitHub repository -
  ‘[forward-facing-benthic-composition-annotation](https://www.google.com/url?q=https://github.com/UWA-Marine-Ecology-Group-projects/forward-facing-benthic-composition-annotation&sa=D&source=editors&ust=1797564588055986&usg=AOvVaw0gXpEFAVmKmdK2zBzuPxr0)’).
- Check that the image names match the metadata sample names.
- Check all successful deployments have benthic composition data.
- Visually assess data for trends, outliers and potential errors (Figs
  19-20).
- Spatially visualise the data for patterns in the distribution of key
  benthic classes (Fig. 21).

![](https://docs.google.com/docs-images-rt/AIpPl2DzyQTTM8f-6H6f4XYUkA_RK-P0g8zdOPOQvrhcZoMYwYMSnn0Bckt8V9dSXiCZ9zplg-a6-GCc5RtkGvnFY-CjXlDQ1Wu_nybi30_uYjJmuUTODx9OSXwJYwTnyF60bf-eKNxu_YRclR886XY3_aLRUdku17qrgSHpmnY=s2048)

##### Figure 19: Quality control visualisation of the benthic annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2Ce7_CEw1wdPIA_yNjJg-4ocTQ04I7Umg89HJhQHZfgaCJfhPTwWbZQRvoyMATOJJ6zsw4eJiysVwmJpwmASGftGauX0KEr7TekFIIORG7sJGgQU9SHapyJF66sdIgFiy1NjqMpxUsoX7jNY6jJAN8ngB2S5J0tFaXn0r0=s2048)

##### Figure 20: Quality control visualisation of the relief annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2DkeBHBI5JWNlABexK--k5g2FD4MZl7AMy3P47MozM13fF5lF8pm55Prf9fTq-bHEi0Wk-6ty8GA_APEvpJ22LgG1TOoIgbSj6j9Ix5KZN4IfGtB6v4bjVCTW7MgZgaTJgLOGil7tL9AFbS4NZMVjoub2di0aYMg8fj9JE=s2048)

##### Figure 21: Quality control spatial visualisation of broad benthic classes annotated. 

## Examples of publications that have used this or earlier versions of this SOP

1.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797564588057237&usg=AOvVaw1nlCHbBe2WCZTfda-HnAG_)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797564588057326&usg=AOvVaw26bawA1DFal7MAdRX2u4Ve)[ Distribution,
abundance, diversity and habitat associations of fishes across a
bioregion experiencing rapid coastal
development.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797564588057399&usg=AOvVaw1iFbDVIngKo3HSGasLYYtv)
[Estuarine, Coastal and Shelf
Science](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797564588057461&usg=AOvVaw3SlyrU7A2D1r-GmtbORS8X)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797564588057519&usg=AOvVaw10p6TSz4cRYpB-Lbgihg-N)[178](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797564588057578&usg=AOvVaw1anjMgZjGs80AyQl_DyJhn)[,
36–47
(2016).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797564588057639&usg=AOvVaw2bVMHzPn0ne4s8PXRZZ6T5)

2.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797564588057873&usg=AOvVaw32YGHZF-JZJ0j4slFmoZc2)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797564588057940&usg=AOvVaw113oCDmzNxCpxa2_jaPxJL)[ Using
industry ROV videos to assess fish associations with subsea
pipelines.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797564588058023&usg=AOvVaw3dfDZ7Iv_VNpwJwHGWuzLd)
[Cont. Shelf
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797564588058087&usg=AOvVaw17mo5xyunWXtQckfzkATW8)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797564588058146&usg=AOvVaw34dkyaDwzSComXBBGy0Oe3)[141](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797564588058212&usg=AOvVaw2KRHRNrjJpXD7oreT57piD)[,
76–97
(2017).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797564588058283&usg=AOvVaw2YXqpLYaEnRWOjceNv_C4N)

3.        [Bond, T., Partridge, J. C., Taylor, M. D., Cooper, T. F. &
McLean, D. L. The influence of depth and a subsea pipeline on fish
assemblages and commercially fished
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797564588058439&usg=AOvVaw3ViGk8y2OMM3VY21VPtsyS)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797564588058503&usg=AOvVaw10HZfKccMKUrGMlj3FkTNA)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797564588058565&usg=AOvVaw2fKZirCTmpVpKMpkgYBhcY)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797564588058623&usg=AOvVaw2WJQUtLJgse_eh7iJiXN5T)[,
e0207703
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797564588058684&usg=AOvVaw3lAHIW_uP-TGW3hrDQh4dK)

4.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797564588058818&usg=AOvVaw3F4AekjA6JrItFZEV6bmZp)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797564588058879&usg=AOvVaw1duyNIwWPBlQDuMNFVxt4D)[ Fish
associated with a subsea pipeline and adjacent seafloor of the North
West Shelf of Western
Australia.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797564588058948&usg=AOvVaw3u_x4x7PVVxDtuQ_h3OLIn)
[Mar. Environ.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797564588059010&usg=AOvVaw2kDVzoDwMjj7f9HUHTaYbv)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797564588059071&usg=AOvVaw3-Opg6T6f8TEKE53gvdc_Z)[10.1016/j.marenvres.2018.08.003](https://www.google.com/url?q=http://dx.doi.org/10.1016/j.marenvres.2018.08.003&sa=D&source=editors&ust=1797564588059143&usg=AOvVaw2uU8azHi7Go-B0Ursbe36x)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797564588059217&usg=AOvVaw3Yj4XmKu5ph4vfb1k5wmx7)

5.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797564588059395&usg=AOvVaw31jzOebcbDeBtpu7W9CBAe)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797564588059463&usg=AOvVaw0OCByq3U8EhNlHI07SYXyV)[ Diel
shifts and habitat associations of fish assemblages on a subsea
pipeline.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797564588059531&usg=AOvVaw0vDMbkcjU-7012YQeQYX0s)
[Fish.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797564588059592&usg=AOvVaw3fp2I36fdvVPH5zzBWFFbv)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797564588059660&usg=AOvVaw0YKMa2VxK12d5246TSSoHQ)[206](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797564588059720&usg=AOvVaw2MJPBJbrqTSNu2bIJ1MFyT)[,
220–234
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797564588059790&usg=AOvVaw2W2ds5SA4LEJZ6ymBjEW1C)

6.        [Lester,
E.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797564588059934&usg=AOvVaw2iZTa-RZ3kR3JO3dh49j9k)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797564588060004&usg=AOvVaw05K4M-OW-jIqdoA2HktBmN)[ Drivers
of variation in occurrence, abundance, and behaviour of sharks on coral
reefs.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797564588060076&usg=AOvVaw3maoXvUa8kqyrR35rCvZp4)
[Sci.
Rep.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797564588060136&usg=AOvVaw18psLekpPXuuXm19IpEv_y)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797564588060205&usg=AOvVaw01anVtOwAOtb4VzuK64VWp)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797564588060264&usg=AOvVaw0PTkWJO0I8-jXrLYh6yGfx)[,
728
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797564588060325&usg=AOvVaw2vgKQvoTS5JZz-sBI1Hkhe)

7.        [Lester, E.
K.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797564588060463&usg=AOvVaw2KFaYNTzAP9OCa0RtX5Iqm)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797564588060526&usg=AOvVaw0lGHUaPWjhZkJrf9YyVhyy)[ Relative
influence of predators, competitors and seascape heterogeneity on
behaviour and abundance of coral reef
mesopredators.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797564588060596&usg=AOvVaw0gEV2U243Url7X0k-2pMBb)
[Oikos](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797564588060656&usg=AOvVaw1OugN5DWLVusfH0HQ_Z_VO)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797564588060716&usg=AOvVaw1S2V5Bo0tEaWtV_LWe-5vK)[130](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797564588060773&usg=AOvVaw0w_wxMpCOHaRVINVbCwh0O)[,
2239–2249
(2021).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797564588060837&usg=AOvVaw0BYitr2kwH0Wejm93ckF1g)

8.        [Rolim, F.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797564588060972&usg=AOvVaw39nnxcplb8TelMBBL0U7ma)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797564588061033&usg=AOvVaw23tAiE4Zr7WIYrupgUZ7I-)[ Network
of small no-take marine reserves reveals greater abundance and body size
of fisheries target
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797564588061105&usg=AOvVaw0GWX4vgM6-UDn84M8uAZD3)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797564588061174&usg=AOvVaw0SB1vCY6vjuVKt8uQxyZjD)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797564588061234&usg=AOvVaw0fyFIrK30qwAzBB0GgGNvw)[14](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797564588061294&usg=AOvVaw2Sa0B64jBnZTXfvu1KJo6x)[,
e0204970
(2019).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797564588061354&usg=AOvVaw0JGdDlyzS-1okMedOguvlU)

9.        [Rolim, F. A., Rodrigues, P. F. C. & Gadig, O. B. F. Baited
videos to assess semi-aquatic mammals: occurrence of the neotropical
otter Lontra longicaudis (Carnivora: Mustelidae) in a marine coastal
island in São Paulo, Southeast
Brazil.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797564588061522&usg=AOvVaw1SIjjRQTXBIvowRB3dbDvk)
[Mar.
Biodivers.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797564588061588&usg=AOvVaw2nwpSkKHSYiUeRe6W2IXsj)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797564588061649&usg=AOvVaw13txh7kPrMW7G1f7DfGWUE)[10.1007/s12526-018-0868-7](https://www.google.com/url?q=http://dx.doi.org/10.1007/s12526-018-0868-7&sa=D&source=editors&ust=1797564588061715&usg=AOvVaw34ZEuqpZ3N1hK3OrwNLs6o)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797564588061775&usg=AOvVaw1WFVYqrdptxiGgLtTIw1D8)

10.        [Haberstroh, A. J., McLean, D., Holmes, T. H. & Langlois, T.
Baited video, but not diver video, detects a greater contrast in the
abundance of two legal-size target species between no-take and fished
zones.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797564588061927&usg=AOvVaw1zY4N1q-T32mNbZHbZMO6w)
[Mar.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797564588062011&usg=AOvVaw34tOYeqi2K6pURixpw16eX)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797564588062074&usg=AOvVaw3M9PDUgSfoKc0UBoWkzB-h)[169](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797564588062133&usg=AOvVaw1izPRjw-3S0v1ApP8BNBM7)[,
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797564588062201&usg=AOvVaw0SyfzGroLHudLPZqmNevre)

11.        [Piggott, C. V. H., Depczynski, M., Gagliano, M. & Langlois,
T. J. Remote video methods for studying juvenile fish populations in
challenging
environments.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797564588062361&usg=AOvVaw1g7zQFbMTuBmGZL_CouVBv)
[J. Exp. Mar. Bio.
Ecol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797564588062423&usg=AOvVaw269yY9sHnqgWtjj9OZaHdB)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797564588062482&usg=AOvVaw0mPoe4VDRrx9iNf0QGtgII)[532](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797564588062555&usg=AOvVaw3kPO39UO3NRizsKMXL_hyI)[,
151454
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797564588062617&usg=AOvVaw3nfMcpBfzvsIS__AL60cyB)

12.        [MacNeil, M.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797564588062751&usg=AOvVaw30brRoiB5YqAVN39pm20nK)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797564588062819&usg=AOvVaw1rXTb2sk5phja_W3hlI2GH)[ Global
status and conservation potential of reef
sharks.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797564588062889&usg=AOvVaw0mhVEdSCHKu6pCAzOerQKe)
[Nature](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797564588062949&usg=AOvVaw3_-cvLPsrBagr5-Ekvvp7R)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797564588063011&usg=AOvVaw0liVVD4nXxM3TR7oQJwccC)[583](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797564588063070&usg=AOvVaw38Z1JdjCECVZZfJSZVEkCe)[,
801–806
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797564588063132&usg=AOvVaw3o0YdD1qwiFranGS84MqCu)

13.        [Goetze, J.
S.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797564588063287&usg=AOvVaw0ejSvKMO_wlZ-m3Ibqe3w2)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797564588063356&usg=AOvVaw0jKcNo00gv_lAZOGcUa-mS)[ Drivers
of reef shark abundance and biomass in the Solomon
Islands.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797564588063423&usg=AOvVaw1YfXjB49XDujdMkJpXqjb6)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797564588063482&usg=AOvVaw3tkGGyOnayGwaYb-Upgs8B)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797564588063543&usg=AOvVaw0mHa7hOZstYwHjzpyFzf2Y)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797564588063605&usg=AOvVaw1fNxPECjz8Eg9ieXURegSv)[,
e0200960
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797564588063666&usg=AOvVaw0IeUGNAhsSBDWaD4K3O4Hl)

14.        [Wilson, S. K., Graham, N. A. J., Pratchett, M. S., Jones, G.
P. & Polunin, N. V. C. Multiple disturbances and the global degradation
of coral reefs: are reef fishes at risk or
resilient?](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797564588063824&usg=AOvVaw0KREs6k6sxdN6oTpBgKMif)
[Glob. Chang.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797564588063889&usg=AOvVaw1JNtJIwmqULHKk7qDif7Dj)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797564588063949&usg=AOvVaw0-e7lej-iXGaJdCs1xFK1Q)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797564588064008&usg=AOvVaw2BbYJsxFjy5MWwrLwYvH7y)[,
2220–2234
(2006).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797564588064072&usg=AOvVaw082f2n1oy4lv1Q6-leduO_)
