# TransectMeasure Annotation Guide

[ Download PDF
Version](https://docs.google.com/document/d/1c0lo-wQbJqHk0GPm824wP3o2zVROBeT_G25M46eV6js/export?format=pdf)

![](https://docs.google.com/docs-images-rt/AIpPl2A6wCa2m7yk98L41R6jGT3_m2SKZLmtBvjgBMTY26PnIajInuHWikC6WfRrQYkY9-QGb7fTHeuCfmpsfrEZV-aDPlJlFDDPfqM8h4mD8XQ3YSL-ZUnAknfZKae-A_B9Bl_qCrXR01A-nWi93rQKR5_yc4f-JPKhwpPO7MQ=s2048) 
     
![](https://docs.google.com/docs-images-rt/AIpPl2Ced9SaCgtdj9eHsfcAUVVQ2Svuw6KgWD_l2l_fQU0e0o_eBWwXCO52X_N8cr6DZzuYRQUd98rtn8Yymcds4PcbaaIuDHvROvfdrMk-u37vcMYV7APKnqXwly7l3_CkiYemtuDes7x5DtO2qWFuZz3foa4lxGGq6FIe4UM=s2048) 
 
 ![](https://docs.google.com/docs-images-rt/AIpPl2AC4rfJSYVN613kP4DbVn8aSWc9CvkBOgYTxZgNIlSZ9rGxLuLpDLlefJnpwdoPZxeF7W3-CSJ0ECm8Z4YcFhjZFRvMDuNH-FYBc3XrO5iuPX7sal_d9iiqjg33WxBSDftiDWKLcH0LWMV6TeUzJspBze7EAiJRkLtmdng=s2048)

Annotation guide: benthic composition and relief for horizontally facing
imagery

Updated: July 2024

![](https://docs.google.com/docs-images-rt/AIpPl2B1TLlaCXlX8b3JB7Z_d7w-SPzsVnsqXNTO8PN8zSR0zdrnCUkMgiyhSZLpMu53o82sOifHzgBLzcob2R1W6Yb9KQpbPvpsDAH2qKG9WZg8MM_JY8ppuPX1XzNKO-ZjQ7rjgzaefF5gFJw7Gl7zqger-ihntVbLWDf2ps8=s2048)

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797568667554530&usg=AOvVaw0WuQMcULQEBFXPPnCKngbk))
and benthic complexity (Polunin and Roberts 1993).

The annotation approach is rapid and produces point annotation-level
benthic composition and mean and standard deviation estimates of
complexity, which enable flexible modelling of benthic class occurrence
and fish-habitat relationships. A set of scripts to ensure quality
assurance and quality control are also provided.

### Brief explanation of the methodology

1.  Classifying the benthos composition

Our recommended approach to characterise benthic composition utilises
[TransectMeasure](https://www.google.com/url?q=https://www.seagis.com.au/transect.html&sa=D&source=editors&ust=1797568667554860&usg=AOvVaw27Gt6FTe-w-OWi7w5cKVu2),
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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797568667554998&usg=AOvVaw0HuVHeu_yhN3pv39IQDj3J)).
 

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797568667555271&usg=AOvVaw2Jhkf0s8DGj61eiNEXm-D1),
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

![](https://docs.google.com/docs-images-rt/AIpPl2AsRAiBtZAxejGFMlJFb1YshVK3i5KiprHQYM38Zs98JqfFbvm65Gppobr7rigeF_l4CpAuuJ80lXdPcQPikxWo8NT56a2_IuNjR9RvIwVOxW0pXZE9QIFpVdEN59wQ5U7Y2xoTLFLWhQ1s9QoM4UdejMWXmHIM2OA=s2048)

##### Figure 1: TransectMeasure initial opening screen. 

- To start an analysis for a new set of images: Go to “Measurement” \>
  “New measurement file” ([Fig. 2](#h.xxy7mnve9pur)).

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2D__gmSl6k5sF4aUPC4uvgtbKPsuDD5L3jido2FbEjOkioaG_7zN6RH8P7zDnGqUXlklax1ee6nHPrTMzV69Kh8g5c3P_Kjgf1IYasyGb6dnH_WzjGE_w_-ekNx25IaGsz09gpPoXKlp_avY9XVJJgYU6gOwE7Bf0vOlA=s2048 "image_tooltip")

##### Figure 2: Creating a new measurement file in TransectMeasure.

- Locate the folder where your images have been stored: Go to “Picture”
  \> “Set picture directory ...” ([Fig. 3](#h.5braz3xbt2)).

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2D-OcStoc9OT_wstSb8_SkZCl9dHjtYpdASGVnzsxYx-mel9GSrS0GTlKUjKUzkW6F1w-pMA2wdW0ydd07B49UidCJ9QfcE1dy8fUldFzpQSmH0RspjBP_Vwm3_zOeZq0DOBdzfYCXpZWDZMjCOYh0eVMD7hgI-Oik=s2048 "image_tooltip")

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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797568667556371&usg=AOvVaw3TnzmAy4WuSSOvbNydxou7) -
  ‘Schema downloads - benthic-habitat-annotation…’. See [Levels in
  annotation schema](#h.cf5m2n6emqar) for more information about
  choosing a schema.

![](https://docs.google.com/docs-images-rt/AIpPl2Dn2g_sy-l4mYFMiEKmh8z5ogee5MrYcujudUQVRLhmslW1E5iANLyzgsmf8x_2R8tbZ-Jm-mTQus4lISP_4XFyGRYIst7uqhEzMgvIgnkOK5wmSrVJn6VzlCFOdQAfcF9tdz1t4ZFIxbemDBAomPkO4vl6MzeBJKw=s2048)

##### Figure 4: Loading the attribute file in TransectMeasure.

- Set the information field names: “Measurements” \> “Information
  fields” \> “Edit field names” (This only needs to be done once per
  user per computer).

&nbsp;

- Field heading 11 = “campaignid”
- Field heading 12 = “relief_annotated”

![](https://docs.google.com/docs-images-rt/AIpPl2BiQJ8AXBXiYNekeSL8qnB55j_eBEkRu4AerU2QT1OeDgTHbwWsRf38Kj8B-hikGghw2tGLHjSSXRq1DCczHJ9fthRO707iMu5XVBvKcC0KOiomslcBDcLk7k2jN8ChJzkonbmPY0ZepBd-9pW8nqEaLHtGKWsxypZ5iws=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2D64kYRqna99PqqeZUBWa94aEQl2h9i26Z__Lr3zwHlxc2U4tL_dtOUm2vvqnUAPieg5bsjdU358D0UBrdm1A9uQwGktc0JHOEAuqJHtNgA_U2luGQzZ0jMKM9gotDyhCiFOej1y4BTMIi5mFryLfZ0fkOUbky92Qkea3g=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2BqYxGYAn2tAt5O_DUWDDLnw2snaxEinbOrCGecnp6nyBNSQnHE7pSIZorWrhySMwdTGZCeEXvhmCn7Tbcu7hTAZHbGBQNdMuccjbX33XKqWnrxRq_j9H2xasz5xT2eOuaOl1OWJ9SuFcQbNffggrdgCkdHo01Ldkc2Pw=s2048)

Figure 5: Adding a new area of interest in TransectMeasure.

![](https://docs.google.com/docs-images-rt/AIpPl2DMwXj_bJ2u5lvOan2kanq0lNFFQPLm-UWox7rZiJKJab2vd3BEQFk2WiUZ8zvI3cG9sRJfVZugIzTb1cji1YL4cgkpDWEAm_DGND2ZWK9Y7cQcenN4JppL4ptUoqdn7MaYL8scm_ZZ7NmKkxmalUM00vJFxQWt2A4uqZw=s2048)

- To set up the random points:

&nbsp;

- Go to “Measurements” \> “Dot configuration ...”. And change the
  settings to: Random dots, ‘Number of dots’ = 20 (Fig. 6). This will
  allow you to classify the benthic composition according to 20 randomly
  generated points over the lower 50% of the screen.

![](https://docs.google.com/docs-images-rt/AIpPl2CkEFc0y04yMjEV_oC-1Rbs36eDYsB2KKhsupRpHQJuf4CpGBHHaKpXipxvH69dc4mGKHtW4eoBrdhGy7pBnFWxA5kDsUzLhdw0H-ECfuzRRsLAfBrcppEIxYHTbPPvGRSsIldBoKSo25tuptH3h3KlKExR2jl04-LaeA=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2Dn_nq8yHeNk3LYDi3NpoxqQy96C4_7aF8CyFiwHPrlz0wBJqsO63yxxvqn4ZNx5pREU0H-rKlxhxXzaHp_FatN67ibAKlNiAX6DlKKoJRp108WpRAjhHm8c05JKtlqKReG_V5eV9pYmQmtLK9DIbKyKoxzUqRYTFz2nA=s2048)

##### Figure 7: Adding dots in TransectMeasure.

![](https://docs.google.com/docs-images-rt/AIpPl2A5-M1SNcRyhaQH5KeO1oO_Wg3jLoqrRAd2xInfb6KSoo-0nvSIb2_B06h3ucDttBKC9sS3KzIZP4A0GBindMPhqKPm4GPSJYk7kCVTEolUw5AoMrjMNkXVLdnMLzX3PlHosKnkJ8axQvnLEHWJOulmSdzVZi6HNUTXuLk=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2DVAgwfCQfmUPdhZC-iPeIal0SOlOqfyMLi7bJYmD2RFCorqBPQc7Q962cF2Nd153rbuRLbL6vW1Wp7QziG6B9lo9JzWSvV6JqKUmf1ccD11auZbu7q0zNttt5BcbMs82koPeEJCsQtmSYcTSZ--g6UkH2qk-aA1psw=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2CIdkGrw8AmxdBzghEXDxfI_81_nyxBeuOSJ4XSVd9I5P9rgbKXMxceUP0Dzu2eqvPqWo_wxPGYnoaued_RiIW3GZTth4zqDqeV3DVJWJkzQ8uAkD-RYdL-Zx_AHD13Q2h1jFZYCnl78zLg_n2rTXE_weNdOsgS73XsVTA=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2BGem0WS78qBqikh_eE2hZ0ZkRfsz0CwcngpVR1RLfVdPAGDen6TulHKk_EwX5FyyVLxvT2jIp-bKfFNOxJWNSG-DUR0wNgxq-DUm_slgo_OhuRssHpiz7_-WYhnOLN5UtA6dikIvSubj7vUfG4EvZx9uPzObiFFEDa=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2D2Lvl7Na9be2K39I1awwpM7ezR-mEMQZrFkO4Vq394yaRNA2BjpiIAw4JCveOdV0d-TxCXKtYGAd_leM1zOoSZVREm2Lmr9N_2M0gy1NIBqIS_NP71ArggquC3c4APFjrv3Da1e7F0RwlHkYOK0_L-7GoTC6G5eHEVVdE=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2CtonC3ELsElzHktNdBd0W9r0nDlAJhuXofYxePIP8xsGH4jaSJzQ4c8uas5U7mvU15jXWe3EJ0Ny5xwfPFBJQvbxd2oUy71gV6zf5jD6OpZJx2Wvwc4LuGucBPDwhcd3wFqgUkbknbz9axtxgHDB3OHJJoa74Bt6v-18A=s2048)

##### Fig xx. An example polygon selection made around multiple annotation points. This selection allows multiple points to be assigned the same attribute.

![](https://docs.google.com/docs-images-rt/AIpPl2BApk40caCQuxACPCtRlzFREqOwA1Rvl4Hd1dSYkZkYOHb43aW6kve2rjQtOjNzcR5lZmTFYkSFbkKOv9FGPFtSNQWt1QzFPSFg43rcHYY9V_NmoCuJts577WqKPCoXA9-iNMwNnvmJ_HCwNUK9pSpX6DLD-TnnNIWqmPM=s2048)

##### Fig xx. Editing a polygon selection to assign multiple annotation points the same attribute selection from the schema.

- How to change level of schema

##### 

### 4. Classifying the relief of an image

A separate schema for relief is available for download via
[CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797568667562941&usg=AOvVaw0s9_dMA398tBtxmkfthTWW) -
‘Schema downloads’. 

[Here](https://www.google.com/url?q=https://docs.google.com/presentation/d/17UJJwhTpNy2hRC4jBb_Hz24ppvlwIHj1dMp-URR7bc8/edit?usp%3Dsharing&sa=D&source=editors&ust=1797568667563101&usg=AOvVaw0vJ4G8gu0UxWUNInUNJsjG) are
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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797568667563732&usg=AOvVaw2ofC5OTrhX8J-fmmT1xLu3) -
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

![](https://docs.google.com/docs-images-rt/AIpPl2Dsrf7B90xXw63eFtpQG4hr0ZVgXkqX4kwMY_pFVkBI32cSZP-HgH7iib7xQ6hE6YrA6Xdf9Ki7O4elmBbARDoXJyogi-DWYSo1ZFi8ywobEcBGOZqlxrlX9dMqVTWb9xpjeQLgykM0fh1IfdIoHnGzBv_7zA4q8v5SBQ=s2048)

##### Figure 11: Setting the dot configuration in TransectMeasure.

- To overlay the grid: Right click on an image and select “Overlay dots”
  (Fig. 12). The name of the image will then appear in the table to the
  left of the image.

![](https://docs.google.com/docs-images-rt/AIpPl2Dn_nq8yHeNk3LYDi3NpoxqQy96C4_7aF8CyFiwHPrlz0wBJqsO63yxxvqn4ZNx5pREU0H-rKlxhxXzaHp_FatN67ibAKlNiAX6DlKKoJRp108WpRAjhHm8c05JKtlqKReG_V5eV9pYmQmtLK9DIbKyKoxzUqRYTFz2nA=s2048)

##### Figure 12: Adding dots to an image in TransectMeasure.

#### Composite imagery e.g. BOSS

- Annotation of relief will need to be annotated in a separate
  TransectMeasure file (.TMObs), which can be set up by following the
  same steps defined in ‘[1. Load images and attribute
  file](#h.qynxz9u1xouc)’.

&nbsp;

- A separate attribute file is required for annotation of benthic
  relief, which is available for download via
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797568667564402&usg=AOvVaw3LsMZxYki7xTontmW7MvT_) -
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

![](https://docs.google.com/docs-images-rt/AIpPl2BwW-4Rio7_OVqkNDe5IX6AgZScJvD31Sr-xWNZCmobMWwzeTny0VxbyZLeq51Q50lCjkck_kP6dU-pInhNzElF2-Kj3Y59TwznJKHliTFjVnz1I2MsFcR2SjJ03yvk15iztWLozb98upTs886qIO7kAONGjmaIUByRcbM=s2048)

Figure 14: Example of a stereo-BRUV image annotated for relief.

------------------------------------------------------------------------

#### 

##### ![](https://docs.google.com/docs-images-rt/AIpPl2DOZ4SCXY8gvlCDX20A97vk4ZddVx7ebZ-gBOyAcNcUtdv0tFctI72V97y2e-daGD78idBbbk8eiuv92Xrk1CX3PZRliSo6x-Ewi9ltTH8Lc1TmMudSBm2Uv9rXcGqvUm6IuIf5rL1M8r9XNYSW4KtJQ6saWVIWTSdhjcQ=s2048)Figure 15: Example of a panoramic drop camera composite image annotated for relief.

### 5. Exporting from TransectMeasure

##### 

- To include frame information fields in the data output: “Program” \>
  “Current settings” \> “Include frame information fields in text
  reports” = “True” . You will only need to do this once per computer.

![](https://docs.google.com/docs-images-rt/AIpPl2AcFnTFOpg5OjTmXnFAb9Sh5p-A-FYfY4Fx8gVMX90Ezd9qoNeqxAjR-w7kBRYxdxlUXsLKA8-NO5ss3MJ5GqCTse4QKnDJ1DzSBYNuDHILbUAzt-6ox8FVzRwN0UGoxM4aLsmXjhl7-jK9ETFCxjwFkM-eLp5XGfhbVFo=s2048)

##### Figure 17: Changing current settings to include frame information fields in text reports.

- To export text file summaries of annotation data: “Program” \> “Batch
  text file output ...” (Fig. 18)

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2AuAudRIslka6-xTtAZcBHTasCpWSY7I47hsEgF4v_I9fR52kHETNvy3Z593tVmLY_1LQIsOkVO5wYSTWBHOagAtCq59dm2by-Z6Vh0IyxgDnhYlwipYI9Np4yUuZz0V95N8oEqKJyQtUVdeKAK6VtWdqBB3Bz85o0uTQ=s2048 "image_tooltip")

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

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2BxbG1OP0YsB-9z-FpgtFoTLLYA5iTzEGpR0bMkGWpdiOjJEdcAzYImCLclxldnugR3i1y0Eov04F6flrIjbBCp7NWiJPN9m-tkj_8J8RXMbt42IWKUhVotEib048cGEi30ElWPOBRQCi2wMID3Yz6taRXwCXMYKkQ=s2048 "image_tooltip")

##### Figure 19: Input and output file directory options for batch text file outputs in TransectMeasure.

## Annotation summary and quality control

All corrections should be made within the original annotation files to
ensure data consistency over time. We recommend the following approaches
to ensure quality control:

- Check that all annotation points have been assigned values (see R
  scripts included in the GitHub repository -
  ‘[forward-facing-benthic-composition-annotation](https://www.google.com/url?q=https://github.com/UWA-Marine-Ecology-Group-projects/forward-facing-benthic-composition-annotation&sa=D&source=editors&ust=1797568667567656&usg=AOvVaw1ggtNuinZznDYXLWgHKrqQ)’).
- Check that the image names match the metadata sample names.
- Check all successful deployments have benthic composition data.
- Visually assess data for trends, outliers and potential errors (Figs
  19-20).
- Spatially visualise the data for patterns in the distribution of key
  benthic classes (Fig. 21).

![](https://docs.google.com/docs-images-rt/AIpPl2Bd_HxDcuMv2fVPrb30W7p1eeLC4dMKTzRTX5mq41c3kSnzPnqDicjrA1EB4sDwLDHUa0dxYQ951myo2X4Y8GDkkmVdjAhsMg5Ua2YblMJWlrCGtfbA--sn03HUp_8TtF9YQhxWZ3bhd2hCy1hyLlSZRqn_Vlkp874wltU=s2048)

##### Figure 19: Quality control visualisation of the benthic annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2Djr6Zu8FYQnllvmaBjFXm7GPiTZjxyUDaDFo0Bjq_cxkKgaiCQoDvGMKVAZrSgJujSUGKIEckkPNtwSYVMz69sPKaHOLgeEHcpkYqKtrTt_xbZbzr7X8Mr1zSO73_WX4peVOgSU8fmp1hF8EYD0ipGKMB_rwPgJcOw9N4=s2048)

##### Figure 20: Quality control visualisation of the relief annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2BKTKdfpV5aNaCn1UcU3-G_MQWKVD6nEMr593KGttmAD599Nk3RcalMCtZ-V3muylE9klEQ201k38a3_VUfZjVDJJmUWt7NT4QfOmGlfw9zUncJaBDmUqBLZbwOPzcJdxOzzggQXZ9ANPpSjtxFtLuZjbleEhrTVg9DJFg=s2048)

##### Figure 21: Quality control spatial visualisation of broad benthic classes annotated. 

## Examples of publications that have used this or earlier versions of this SOP

1.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797568667568362&usg=AOvVaw1zDHDl4oFsvJwdZrt1G3H5)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797568667568401&usg=AOvVaw0xbugUqRp4EaEsKyHPG5Cq)[ Distribution,
abundance, diversity and habitat associations of fishes across a
bioregion experiencing rapid coastal
development.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797568667568460&usg=AOvVaw0u-uLnmi3aTsmWDtrWh94C)
[Estuarine, Coastal and Shelf
Science](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797568667568503&usg=AOvVaw3dGtHkOknbpGEyPHqHur_9)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797568667568537&usg=AOvVaw0OqbBv6gwpsvR_Ez4aRH8q)[178](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797568667568570&usg=AOvVaw3NLlzEjJEWMV9TxrikydXU)[,
36–47
(2016).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797568667568657&usg=AOvVaw22GYHttfbkvtqXyVlvaexD)

2.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797568667568786&usg=AOvVaw3C2xJQjhkILk6EdDtOnZMR)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797568667568842&usg=AOvVaw1P4WrFHl8EdUJfVcC8bp8T)[ Using
industry ROV videos to assess fish associations with subsea
pipelines.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797568667568881&usg=AOvVaw3HapqUFCxtkrFBoCFjKH-3)
[Cont. Shelf
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797568667568920&usg=AOvVaw0uHRbEjCsRwVWI6I4VypQ4)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797568667568993&usg=AOvVaw2LyDCkgVmmVT2JUTqr1EoY)[141](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797568667569033&usg=AOvVaw0GyLBZHekwQ09DCb7ypyQI)[,
76–97
(2017).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797568667569069&usg=AOvVaw3Up5RJ5LrY2ad0z5lDKzXQ)

3.        [Bond, T., Partridge, J. C., Taylor, M. D., Cooper, T. F. &
McLean, D. L. The influence of depth and a subsea pipeline on fish
assemblages and commercially fished
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797568667569253&usg=AOvVaw0kT493F2iZMNHjp5A0Djqu)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797568667569295&usg=AOvVaw1L0p5wHxMo4Szgs1gKKiPj)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797568667569586&usg=AOvVaw2m4XHiiMdxA_Mq7OyqvblW)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797568667570021&usg=AOvVaw2SQj1lqsdqxEMWJTMedmUZ)[,
e0207703
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797568667570913&usg=AOvVaw0GRJRSl7BhVX15pp_8Hh7t)

4.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797568667571678&usg=AOvVaw35ZYLU5oSeb2NpmDgegFrz)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797568667571735&usg=AOvVaw1x2mWXDPhl2AOfxkGVNFPz)[ Fish
associated with a subsea pipeline and adjacent seafloor of the North
West Shelf of Western
Australia.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797568667571825&usg=AOvVaw1Gv0BchavGLWY98jyR3Wmv)
[Mar. Environ.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797568667571867&usg=AOvVaw2AdAufgzT_BJNRHcxZbDUD)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797568667571901&usg=AOvVaw2tXVO6Ur5WQywzYwt1jJjh)[10.1016/j.marenvres.2018.08.003](https://www.google.com/url?q=http://dx.doi.org/10.1016/j.marenvres.2018.08.003&sa=D&source=editors&ust=1797568667571942&usg=AOvVaw3QVpaj_ljvAhUgGmUwb11n)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797568667571982&usg=AOvVaw0FiZkXy3hxNVXEdkhIl1Fd)

5.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797568667572169&usg=AOvVaw2AsVR4D48GJyT3z1qiuGd3)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797568667572210&usg=AOvVaw0UT4p2bHIJx-oatcB0GzN8)[ Diel
shifts and habitat associations of fish assemblages on a subsea
pipeline.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797568667572254&usg=AOvVaw2fIwDLJCksvnk-pFcR_8IX)
[Fish.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797568667572290&usg=AOvVaw30I41kfhZW8nhX-u0u_bsz)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797568667572322&usg=AOvVaw2_I6U91jQZ-1ArynKFXrMJ)[206](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797568667572353&usg=AOvVaw1-nUHabTN_baraTi1TihWP)[,
220–234
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797568667572422&usg=AOvVaw28-TiHd8-dNYMcqvR9oGFf)

6.        [Lester,
E.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797568667572496&usg=AOvVaw36Z018wnslMi1sCjrDScit)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797568667572528&usg=AOvVaw0RsuLjSVv6iUVq5IIVVDcE)[ Drivers
of variation in occurrence, abundance, and behaviour of sharks on coral
reefs.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797568667572565&usg=AOvVaw1a-zSjGMwPSy0TUuEUnGqP)
[Sci.
Rep.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797568667572596&usg=AOvVaw3YPihjWSXTIEhcs9wYy3Md)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797568667572626&usg=AOvVaw3rnRLAAucSDcwcWx95QqKu)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797568667572657&usg=AOvVaw3e2HD7qglW5wHMn6IHVHio)[,
728
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797568667572687&usg=AOvVaw3DsFiyfVeRN1TtdqCVyPwC)

7.        [Lester, E.
K.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797568667572756&usg=AOvVaw3EP4g6d_NryKGGbwQQqeHQ)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797568667572803&usg=AOvVaw2tnQnSJHsZHZJgckB34--m)[ Relative
influence of predators, competitors and seascape heterogeneity on
behaviour and abundance of coral reef
mesopredators.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797568667572847&usg=AOvVaw3Z3coeZ_HbOtiRp7lWI2R0)
[Oikos](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797568667573342&usg=AOvVaw3RZ_qd14RPIHoBP0cPNysN)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797568667573389&usg=AOvVaw0W1xpfHAmEFVBwteY0GQVs)[130](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797568667573431&usg=AOvVaw1nMEpQCkdIOopDqxwLgdAI)[,
2239–2249
(2021).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797568667573487&usg=AOvVaw3nggxSS4ACXux411vGK2by)

8.        [Rolim, F.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797568667573749&usg=AOvVaw1yuOffsWJ9_YetPtqHPuf1)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797568667573788&usg=AOvVaw0iafzhAbLj-lDU6x1oViDG)[ Network
of small no-take marine reserves reveals greater abundance and body size
of fisheries target
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797568667573833&usg=AOvVaw2Molo2aDDdwgvIFnnwGR9F)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797568667573866&usg=AOvVaw2Sstyj0q-dCqzvgZLW4UD_)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797568667573898&usg=AOvVaw10UHXKhsYsGyFT8Ziu7T0Z)[14](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797568667573929&usg=AOvVaw39KsCIwM3rKavU4P5O1TOI)[,
e0204970
(2019).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797568667573960&usg=AOvVaw2kAgfL9G7W5p56WGPzyE0z)

9.        [Rolim, F. A., Rodrigues, P. F. C. & Gadig, O. B. F. Baited
videos to assess semi-aquatic mammals: occurrence of the neotropical
otter Lontra longicaudis (Carnivora: Mustelidae) in a marine coastal
island in São Paulo, Southeast
Brazil.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797568667574053&usg=AOvVaw1SlfH2mJNE9VivmK7xXgfl)
[Mar.
Biodivers.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797568667574097&usg=AOvVaw0_o9UkFRXStQ_Hr7DHLSMb)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797568667574136&usg=AOvVaw0GwBW_cLWqRdaZKkuSvHZz)[10.1007/s12526-018-0868-7](https://www.google.com/url?q=http://dx.doi.org/10.1007/s12526-018-0868-7&sa=D&source=editors&ust=1797568667574180&usg=AOvVaw13VWOfdRomTSv8xzG-nbvt)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797568667574220&usg=AOvVaw2vgR4VNSLy5ih8ovT5F_h3)

10.        [Haberstroh, A. J., McLean, D., Holmes, T. H. & Langlois, T.
Baited video, but not diver video, detects a greater contrast in the
abundance of two legal-size target species between no-take and fished
zones.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797568667574302&usg=AOvVaw0cxL9Mf4rR0FTAhgGs0s37)
[Mar.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797568667574333&usg=AOvVaw00dU-sKPh36o3ZoYf3rGwR)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797568667574364&usg=AOvVaw2WogQE_VVV7ShfqiOvt1Sp)[169](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797568667574394&usg=AOvVaw2L7UG3xRz66-IkMS_SpHnM)[,
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797568667574744&usg=AOvVaw1CQCLE3XWIyUTiZpNXZyvL)

11.        [Piggott, C. V. H., Depczynski, M., Gagliano, M. & Langlois,
T. J. Remote video methods for studying juvenile fish populations in
challenging
environments.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797568667575089&usg=AOvVaw37t68Y21Q8HUr2GB_FsTN1)
[J. Exp. Mar. Bio.
Ecol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797568667575158&usg=AOvVaw3XLPY9yzOdFmNIsGWp7LMq)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797568667575193&usg=AOvVaw2j1W4-lXpQlQ6KQQtip1np)[532](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797568667575225&usg=AOvVaw1a5z4uSrBfEfQd3LxQHGBk)[,
151454
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797568667575265&usg=AOvVaw3_VVidK-3sRXd0Cz32LHeu)

12.        [MacNeil, M.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797568667575348&usg=AOvVaw2JjeDBdqJMKzMljfkhGDf0)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797568667575382&usg=AOvVaw1r36c5lQ9AvcMj1BouR0j2)[ Global
status and conservation potential of reef
sharks.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797568667575450&usg=AOvVaw0zeZfzxfHrTe-pK7Tz746F)
[Nature](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797568667575488&usg=AOvVaw0Z2ddiItHBcGw0Y2SRp_-o)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797568667575520&usg=AOvVaw2bAzZutbixtaOYku1-v04t)[583](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797568667575550&usg=AOvVaw0Wt1srMEK67RNg7I4-JWxI)[,
801–806
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797568667575583&usg=AOvVaw0mtAao7mhpG6tKRYYlfDl_)

13.        [Goetze, J.
S.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797568667575649&usg=AOvVaw2tyj5OUd2_b02dWi-JEjxe)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797568667575679&usg=AOvVaw1LF1OZXUXZZTdphIPkv1P1)[ Drivers
of reef shark abundance and biomass in the Solomon
Islands.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797568667575714&usg=AOvVaw2jq6bPoLPA0peekKUElciu)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797568667575744&usg=AOvVaw1-WIXtKih5M_nQ1ESetZJ6)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797568667575774&usg=AOvVaw1KGla26O0QX0gKAE8H_TXR)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797568667575804&usg=AOvVaw2ansfKF6m2NtUTrVWaCKrN)[,
e0200960
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797568667575834&usg=AOvVaw2Iz0Ph1w6Vy_7M5WCYeiEs)

14.        [Wilson, S. K., Graham, N. A. J., Pratchett, M. S., Jones, G.
P. & Polunin, N. V. C. Multiple disturbances and the global degradation
of coral reefs: are reef fishes at risk or
resilient?](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797568667575949&usg=AOvVaw0zZ4E_BbNi79eMMgZfoEft)
[Glob. Chang.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797568667575987&usg=AOvVaw1YCfD4mm0U0U60CvpgK23w)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797568667576019&usg=AOvVaw36wQcC_RpLnFw4n6AqxRKF)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797568667576049&usg=AOvVaw3Ld1b2wj8YjesrzJpjk19z)[,
2220–2234
(2006).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797568667576080&usg=AOvVaw08r3JbOIn5xSdbDWfqHZZW)
