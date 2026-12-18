# TransectMeasure Annotation Guide

[ Download PDF
Version](https://docs.google.com/document/d/1c0lo-wQbJqHk0GPm824wP3o2zVROBeT_G25M46eV6js/export?format=pdf)

![](https://docs.google.com/docs-images-rt/AIpPl2A_mb7SB2vekIjSTIgfzLIlhT8QStL4YuFGRnTzKHaSxJ1YNNW-wdGvQAtcJOgg5xFAj62kv9HDrJiYrUIs3x2f_nVGGiI8SogSpiM_FzRqVnMa6arCum6IArNmfADedfZUPdMaf3z1-TZQqr916aCFOb9hmyXsAntaXZc=s2048) 
     
![](https://docs.google.com/docs-images-rt/AIpPl2BfSS2aud1TdxPuPcTLVRtbHIuu9BqctKrbeWuUHyP7KxNLsQ8ORsWnQsQkZrfgfrSMeKFRRX2XOVj9p-9mtsBFA9ouWjz5TgolYjf-py4sQuErf_HukHRapI76hF4F8Z6TWNjmQZxg8bfpjC-6ixnV_oIS352mkQbznY4=s2048) 
 
 ![](https://docs.google.com/docs-images-rt/AIpPl2D8D71JedRcLUJ5oP7kvwy8-C68KaxtBffKMLLfX5ftU0PSLafOUV0EboYoWz7YpKX-xnOOyEkmHnqvYZ-BjiAtrLuruks_QnLFP3G4qik40ksmpr9O3KYbesAUGfa-IiS7Gheacalow9_lVXubcjokXUxcT5O8bXrLu-4=s2048)

Annotation guide: benthic composition and relief for horizontally facing
imagery

Updated: July 2024

![](https://docs.google.com/docs-images-rt/AIpPl2DRCMzwTyrWFt86ok2FxurnoA787wIrj7sntQCAdFMOZ5CzHf2hXnp4ckAH107XgBd7uus4bDkE80ZqF600NzoAZxZzqwRcOcCO3CVMyff_Q19eT4ovhUOirGlvvqiDQwSNRIOOBcHF6EV-0SsAurLbeNfgQYJ67gxWXKI=s2048)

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797578723786511&usg=AOvVaw0818KGvYVnWwObBCgV4EJs))
and benthic complexity (Polunin and Roberts 1993).

The annotation approach is rapid and produces point annotation-level
benthic composition and mean and standard deviation estimates of
complexity, which enable flexible modelling of benthic class occurrence
and fish-habitat relationships. A set of scripts to ensure quality
assurance and quality control are also provided.

### Brief explanation of the methodology

1.  Classifying the benthos composition

Our recommended approach to characterise benthic composition utilises
[TransectMeasure](https://www.google.com/url?q=https://www.seagis.com.au/transect.html&sa=D&source=editors&ust=1797578723787453&usg=AOvVaw3gpnPv2ZWvmBldf5eJjjYM),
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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797578723787908&usg=AOvVaw28LKNl8MkHC3gMimaoTJss)).
 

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797578723788845&usg=AOvVaw0LMdRzpE6PVb0CRtABP8Lt),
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

![](https://docs.google.com/docs-images-rt/AIpPl2DWgqOy-209MUOc0Cu2YdtEwFZbcGbHFIYx2d498wTbgQKx39kQpr9GnKUK2KdDtAnjJa8-0dJomnKzNQBi-k8jcta6Jp9jQBzkMmlvRyK3OS6VIe8rmH89qFSMYr78bQuwtsy-8tlzdm_NBnzPr5QXGyUp6dRaIAw=s2048)

##### Figure 1: TransectMeasure initial opening screen. 

- To start an analysis for a new set of images: Go to “Measurement” \>
  “New measurement file” ([Fig. 2](#h.xxy7mnve9pur)).

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2B1Oepk8q7CXo9GXwdyjro9fSlpKr5_jbuYfJdM30QV22glCXPIl0rsgvuWQXVGoJnvhiqQy-ICH21mOArZioQQjkv3GXUir3xXvb97kQoffGemNyOoyV2pno-2RnqQYm9JJOc_v9n6N5oEQyL1_avCBmNCPgyYaEjJtw=s2048 "image_tooltip")

##### Figure 2: Creating a new measurement file in TransectMeasure.

- Locate the folder where your images have been stored: Go to “Picture”
  \> “Set picture directory ...” ([Fig. 3](#h.5braz3xbt2)).

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2DDSnnGjuTp0nGdpuH1Qq8FTzFCJPck4pjodSiRZPj-NCiR4KpzAPZ8q8AE8brT4GUj26EZ9_0r_AoDx2XXYKRsL_ZHIkkaUBMSeBRGiXPTJeGfsqQIVsT67_ZgHkReRYMQxIgyG5LhOf1BxS9cPAg8zk1g2PGqRw0=s2048 "image_tooltip")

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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797578723791421&usg=AOvVaw0yBbglQyPhM9nXlKD7P3d8) -
  ‘Schema downloads - benthic-habitat-annotation…’. See [Levels in
  annotation schema](#h.cf5m2n6emqar) for more information about
  choosing a schema.

![](https://docs.google.com/docs-images-rt/AIpPl2CcONJGHtEQOSmSz9bewXVZi_-sG_3xSOIVgQQjTkMh5jb2XdfF4l1EM_kVkp6VyA5xkisL8lYTWgU2f1qbEy2s87eAHx9_KJg-MpV-jKeU9sgecHwXiatYrFcvy6HI6my6jcNoVB4tJR2aM6n9NjRK8Lv0pDobgWQ=s2048)

##### Figure 4: Loading the attribute file in TransectMeasure.

- Set the information field names: “Measurements” \> “Information
  fields” \> “Edit field names” (This only needs to be done once per
  user per computer).

&nbsp;

- Field heading 11 = “campaignid”
- Field heading 12 = “relief_annotated”

![](https://docs.google.com/docs-images-rt/AIpPl2AbeT58jz6pWBvBT0_UkRkWeCu0nAdlXjL1idRSrq09fSXPVGd2avy1cOPfzZR7z4XKtAKPDdiwda-OnN8jXixG3UD_4CJa1qSyYo07qUOKWRDZ-w-yl4nwXj5-lobSbi0Y9pd3HF5e_qnNdVsDCYVbBCUuOS_iQX4tGj4=s2048)

##### Figure x: Setting the information field names.

- Save the observation file: “Measurements” \> “Write to file” (Fig x).
  Our recommended file-naming convention is:
  ‘campaignid_forwards/backwards’ for BRUV imagery, and campaignid for
  BOSS imagery. We recommend saving your measurement files in a
  dedicated ‘TransectMeasure’ folder for each campaign, and periodically
  saving your work throughout the annotation process. 

##### ![](https://docs.google.com/docs-images-rt/AIpPl2AUvXERhKL8lmM39S83zEM0Vog2PlaX8ibdnRCx0__e-i3SRAVEs5i6dYI94ifr9rehdnevNFR-6QM-eDzpjWW9lhX_9BVWFsQvK6Ka_7pi3YM_Leiiw4QdlOwpK8aTHm-93yUCsBmGE_HdrHqykQAlC8oDDetv3jqu=s2048)Figure x: Saving the measurement file. 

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

![](https://docs.google.com/docs-images-rt/AIpPl2CDOJBPo-fihEmGPivoPImvfy22aj8_WnIYsGhlEHLywPNGitu9FprOq-rG6OibqWcEadl8BG823rthvcf1ivC3ntHlHjRLG2f6elzRFBIdwMTCoCj-p52lrr0TqjRqf1hDxzVSp4ushvqcswDWvAnar7vw9l7ZZZyShu4=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2CUh-i3KLgScTi4eSsFivg_WTBUYOAP3PigqvITnWyy5eC5jWcO5rFJkQY7snnPvoH_y9C6m5LSUG148Et5KUALS6uEPVd4bHE5lhHMycnwcR4B3ooFzeignx4FzVk4scwncWv0da2yDU0wyKvXBYuMFP8MwpUkGSTYPA=s2048)

Figure 5: Adding a new area of interest in TransectMeasure.

![](https://docs.google.com/docs-images-rt/AIpPl2Ang4Ma-K66Pym51YfpAfal2D0ye_QZ32MVXageABWclQob0RXOd_G4cJ1G1HiLtjIIyH4ujjWBmhKfs5KixtjA0voCEaE-n7URXsU_snO1pr233jlCE-l3KxU6WI4XN4g6lhdhpHu-UMM5d7OmAxGPHa_E2hYYeHDKFMs=s2048)

- To set up the random points:

&nbsp;

- Go to “Measurements” \> “Dot configuration ...”. And change the
  settings to: Random dots, ‘Number of dots’ = 20 (Fig. 6). This will
  allow you to classify the benthic composition according to 20 randomly
  generated points over the lower 50% of the screen.

![](https://docs.google.com/docs-images-rt/AIpPl2D2SPvdM2JzAii5CxGCD2CHzn1SHBJi95kDsB799eVoHrXQIKa6iI2VXWaGEePiSLtWJ78FHFuCKDeolL2iYy6robOsjL3uNFjqPd9q-f9lmgWDO1NRgflDwlbpLm3aOQ8dCdmmQWmpPwtzL0n4iExVMMdxfcbcxIAKlQ=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2BTN9tiNf3IKbR9shCXiS5ByhGV-IxaG4LLPJPLwc7kFl-VTrsCJREt5gA-r8jCIoRbiRoCneaZTq9OHpt5t9WTNnQN7bOy2LRf9tDJNCmUi6g3-EA4f4ys40t-tqy-bbvUKSvOPCUHocY3aufezV6iPDiuea2ZXe0QMJc=s2048)

##### Figure XX. Total number of images/measurements in the TMobs file.

![](https://docs.google.com/docs-images-rt/AIpPl2Dl-L8qRwBN2KNVTHQnSLSbDER9x-wzv-PVi04J0pUQH9VlIabfZ2iVsqshse732ISRqJnVFSMLd7-kwa1nN7mWPAuCSzHqhgldLMquRddROLxhpwHj8c09dw_1AcBIXZ11sGGbWk3jwbT-Dm1KX0KxiKjQzM4ZGpnXIg=s2048)

##### Figure 7: Adding dots in TransectMeasure.

![](https://docs.google.com/docs-images-rt/AIpPl2CZ_-hcJKj8XjFVaR0cP3GkA5pruMS2om0sR05Rs3RBOGnI1DitUccKjtrtqlR4_dHKJ9Zzbq-7QlZ5AmteWUJ6o-knxRYRyi1_vLhWKKMJY2zllY0C7kjQizPlqthkOZRvjkYLTQtAGyw5h43Bz10oyX0DlMETIVwGbBk=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2B8UPl26rHtkTYRbaAg779GKmhgHyejZHQ4yv7zLVBCmyYcQ5siF4AkRNaxXO5qZBdvtDWVBNT9bmd4lWV-kvJFbJq3Kvl-QJx14oWeeRKU5hHQ5VM_xIw2k-vZv6ap3vl0b0SCvdpFx59pCuBHW2D09-ZnHdFuBfHV=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2AjQYsmmiVGcLqsvCpImnSzbYXnjxsA-SAiEntYQRcf9PEkz_ZQCOI9om9jeMBQBjOaZhAhn1qLlIJuGDlyMoYwKdL2WrhM94cfzRn6O3cXP-cSWvvvK3ZvlWw5Sr8U8KN-yq0A6rBPe2ckAM5qsNbcZakdsSyI8i_eGmA=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2BI_i_pNqgjqh5iEcFJgcXvXtz8zAQfq2DM9qLayDNm2xHhB14X5g7H4PoROBLYbQWQIUfX3oabenrGy3gRne-t2lPDcBS3v6Wrubj-QwAPIcc_S0ht-LVWC9LOBjVtfKGSvjJw_NO2_buaHaqRaUdMBdntn9UChH16=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2A44LHDF-_LyA4aM8mk8qeB38ig2l3S-YlqfMGKMOUSljMIemEdIuxDE4JFbq3oW2FK5nrLlfEOkgpvBhBGv110-Les1TTPEl1h5xr7nhnTtikrFzRnq1w_k69iy1V9sMBvbvxWHcW5AnRX553uscoRjXrxEdUQaWPYEe8=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2DJBBCGbqRUX5m6O-6_9gFbAPi2Aeh_zclUIU4WASK8B79rUzJLRDNHeHOrPssgtbkrdJr73bc1Qv3dynweZSWJQ6AHzcuP8IXRZGGlrfgAjHgHSTYSnVBXTs8NneMTF-Yv_aGhe3v44ik1gshTtY96rVSxim3xukDBq1g=s2048)

##### Fig xx. An example polygon selection made around multiple annotation points. This selection allows multiple points to be assigned the same attribute.

![](https://docs.google.com/docs-images-rt/AIpPl2AtxUGGFICWy-srel8D_hYuQg9tSfY8c6E58l97UZuVZCh8iDn6UwizrE4bmG6lYuTlPPkOpJ96mBApZHoPofWShKeb8ohJAl38qF040gN-7eExTfoKJIffoAVLjbmSixtlU_TfoPbQSUsmBMLG1OaJLN8CDlfnHxM2dQw=s2048)

##### Fig xx. Editing a polygon selection to assign multiple annotation points the same attribute selection from the schema.

- How to change level of schema

##### 

### 4. Classifying the relief of an image

A separate schema for relief is available for download via
[CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797578723800790&usg=AOvVaw0TAh283a53vFyOlVynB6rj) -
‘Schema downloads’. 

[Here](https://www.google.com/url?q=https://docs.google.com/presentation/d/17UJJwhTpNy2hRC4jBb_Hz24ppvlwIHj1dMp-URR7bc8/edit?usp%3Dsharing&sa=D&source=editors&ust=1797578723801088&usg=AOvVaw1BHKqBS5AKG57moJdAFt0R) are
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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797578723801833&usg=AOvVaw2nxfNpsKZw8QP-Ocohukig) -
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

![](https://docs.google.com/docs-images-rt/AIpPl2Cr74UylaeFhXjPEJAs9EIuWbo61hfGM0Hx5V0GdK4IvCiHWgJkJR1_3EiGYz45B8ei2WB_1rbytFQE_uPjdBUFXTiVQrgnCKlOrAO9T3AJ-B8_dDqDI3B3SbBzzuMz5UK8M0z1GcEi0hnLf2aS9UAZzc_v9BvsasGxKQ=s2048)

##### Figure 11: Setting the dot configuration in TransectMeasure.

- To overlay the grid: Right click on an image and select “Overlay dots”
  (Fig. 12). The name of the image will then appear in the table to the
  left of the image.

![](https://docs.google.com/docs-images-rt/AIpPl2Dl-L8qRwBN2KNVTHQnSLSbDER9x-wzv-PVi04J0pUQH9VlIabfZ2iVsqshse732ISRqJnVFSMLd7-kwa1nN7mWPAuCSzHqhgldLMquRddROLxhpwHj8c09dw_1AcBIXZ11sGGbWk3jwbT-Dm1KX0KxiKjQzM4ZGpnXIg=s2048)

##### Figure 12: Adding dots to an image in TransectMeasure.

#### Composite imagery e.g. BOSS

- Annotation of relief will need to be annotated in a separate
  TransectMeasure file (.TMObs), which can be set up by following the
  same steps defined in ‘[1. Load images and attribute
  file](#h.qynxz9u1xouc)’.

&nbsp;

- A separate attribute file is required for annotation of benthic
  relief, which is available for download via
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797578723803083&usg=AOvVaw1ceUsa2Tf1pkqjvV6fyNN6) -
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

![](https://docs.google.com/docs-images-rt/AIpPl2BiMKtsoG7666yXCV9Kc0KIcFUoJIGBkNyB-ryPmjpeiJ8z20XAyhy6pKmwu0zu1ISjkxnyUpsOxkYJZh2pFFnHLR61hbtAfCpNKPjm3K9RRkUrScGTIiZfu3erWKjlMWsIFf5TF9uxURlRl4mnHrb-xnAlCP6OYO9V4Tg=s2048)

Figure 14: Example of a stereo-BRUV image annotated for relief.

------------------------------------------------------------------------

#### 

##### ![](https://docs.google.com/docs-images-rt/AIpPl2AQBY2mw7eZQlwHkI5RlU2LEpaKiJgA03DmrVttQgL8AsnmgJUZpmFwAtDtk0VUPPeXL3STJkKBhkP-T6iF30AoNsTy5sZ68jt4u5Jcp-HvtM1zQS007-ijKJErQVd7mu9BkxaiLElRn-dgL56x8tVSenAJ3dPzICcfP9M=s2048)Figure 15: Example of a panoramic drop camera composite image annotated for relief.

### 5. Exporting from TransectMeasure

##### 

- To include frame information fields in the data output: “Program” \>
  “Current settings” \> “Include frame information fields in text
  reports” = “True” . You will only need to do this once per computer.

![](https://docs.google.com/docs-images-rt/AIpPl2BHZjho5f7CyijFyYMzHOlOLuFnRi64AjYBMpqUGgH3emKMmfkrhN-pLAHSigTaDnS_A4z38n6vM8z8UD5KUFCYzNoGw1XTl4iBHG2B-LV0cw7YiKWrgnif7kTSive-L9HQIHWUW3WN7vsPFPy3ZT7CvRjiZs_tMMmiBK4=s2048)

##### Figure 17: Changing current settings to include frame information fields in text reports.

- To export text file summaries of annotation data: “Program” \> “Batch
  text file output ...” (Fig. 18)

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2CDhEReFw-7Fe8sKtF7wSE8C9ssuZVFpYzzixLXudfsEtr9YJXq0WUIZQBL7Wvbx5T80sDnJXtgPtEhiW30ZkKIHYc7iAyyUktbO_KerXdVVsyzFN_vDwzSJ5waV_YOxOBmePC8NvpCtA1jmc1XJK3tSqXA5MNBKmwKaQ=s2048 "image_tooltip")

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

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2DSKDbf3nByt2cR-fWnafv8ir-mGd-VsON3V3BRcoAP1bC6tX3DIRxGgGKzU7wnQlDdmWON4CARsEknFPNSdlwqQ14BTxt06lAqSdS2U35AqNrOHjwxUAkzQU5B-nVnivjz4Q8NIuVDaqFV8Gumf_dZX3xGGZV0BP0=s2048 "image_tooltip")

##### Figure 19: Input and output file directory options for batch text file outputs in TransectMeasure.

## Annotation summary and quality control

All corrections should be made within the original annotation files to
ensure data consistency over time. We recommend the following approaches
to ensure quality control:

- Check that all annotation points have been assigned values (see R
  scripts included in the GitHub repository -
  ‘[forward-facing-benthic-composition-annotation](https://www.google.com/url?q=https://github.com/UWA-Marine-Ecology-Group-projects/forward-facing-benthic-composition-annotation&sa=D&source=editors&ust=1797578723807857&usg=AOvVaw1503TaF0xS30Rd4ykdyO27)’).
- Check that the image names match the metadata sample names.
- Check all successful deployments have benthic composition data.
- Visually assess data for trends, outliers and potential errors (Figs
  19-20).
- Spatially visualise the data for patterns in the distribution of key
  benthic classes (Fig. 21).

![](https://docs.google.com/docs-images-rt/AIpPl2AslA4Td7laHoYlNEM-J_SVHZ9SV4ZwYJwJKkLoLLhu9joUmaLwlA3B5yFocjKRFX-TKaRo_3pITn_KbfknTXPAE9QYEgI994NVInt2cQObjwUgx-lTy2YZ52tC5ZGeBC6Kyern7mZa0HWpJZrS23syjIE9RReAyB-pfbQ=s2048)

##### Figure 19: Quality control visualisation of the benthic annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2CFqUn9qocDTdN9D-Kk08VwvriYdeP9NeYLqU1uM6NMYhjQOiJFx6JI9mGVFWgYgGKNBkLyp86Vnuob1lexjk3Jv-respjFaGn2LQyyD00GwnkCQB_Hdge8Y_9v9QmZTo-hrj2RwTYG6lZpX8-NaK3JMh2BUdmKveE07_4=s2048)

##### Figure 20: Quality control visualisation of the relief annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2BTvxGGR3ifwcxL520uMsNC8j0rOYEHC8ZjUjOPsvG42eV2RPP6nW440BYgJ0HJDukyWQ3jBJs0j7_ZIqv4x3UXfFdrVapw7eYclUNbgN8-emPqq_-8eTyvsC53RINPu5jsQthxIUpuABUre8xYp198dwfzBTzk_bk0XnQ=s2048)

##### Figure 21: Quality control spatial visualisation of broad benthic classes annotated. 

## Examples of publications that have used this or earlier versions of this SOP

1.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797578723809147&usg=AOvVaw3Zgbw8McHsmmfyd_pvVE0c)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797578723809258&usg=AOvVaw3z1dDxe4UrX5IhIhJgaZ0h)[ Distribution,
abundance, diversity and habitat associations of fishes across a
bioregion experiencing rapid coastal
development.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797578723809341&usg=AOvVaw0FyBYlqInX1yaRorO7RWET)
[Estuarine, Coastal and Shelf
Science](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797578723809412&usg=AOvVaw3gPaWs0tUorsJ5NFJpCGz8)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797578723809477&usg=AOvVaw1-ngNZF_w7wFjjJLln_Sfa)[178](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797578723809541&usg=AOvVaw1Wg1023xk9okBRgZJh5Gfr)[,
36–47
(2016).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797578723809611&usg=AOvVaw0PUzqHg4AtLXoClKNc3clS)

2.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797578723809756&usg=AOvVaw06yt3u1GJrTucyTpKpqQgc)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797578723809839&usg=AOvVaw2ZgRwS3GfTiK31f8xCLggN)[ Using
industry ROV videos to assess fish associations with subsea
pipelines.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797578723809916&usg=AOvVaw2a_TO5iHhF3ImmCqEpMoZJ)
[Cont. Shelf
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797578723810000&usg=AOvVaw3mNW99UK6nuDaAJ1lqhrGo)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797578723810064&usg=AOvVaw153CqQ3YexH3UaOhgT9yVx)[141](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797578723810127&usg=AOvVaw3wauSXNhDzGGEo92YDWFcz)[,
76–97
(2017).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797578723810193&usg=AOvVaw2lfMEOm6nIoCtv4hWgroiX)

3.        [Bond, T., Partridge, J. C., Taylor, M. D., Cooper, T. F. &
McLean, D. L. The influence of depth and a subsea pipeline on fish
assemblages and commercially fished
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797578723810344&usg=AOvVaw2SsIucd1l4cOXdR9IhQe8s)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797578723810410&usg=AOvVaw3qDQORGC-_oGY4ptvECjlr)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797578723810473&usg=AOvVaw1uMALoW6pDeWEWZdXp6Fyw)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797578723810537&usg=AOvVaw2yioK26PAOFppFRnDKZV7x)[,
e0207703
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797578723810602&usg=AOvVaw15wKpYPRnpB1-0LiAOii62)

4.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797578723810743&usg=AOvVaw0EACPSVVrbLszZ6O1kGFye)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797578723810816&usg=AOvVaw3MKpB0u27-KtvrklrzSxsu)[ Fish
associated with a subsea pipeline and adjacent seafloor of the North
West Shelf of Western
Australia.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797578723810892&usg=AOvVaw0ZOOoi_gJigchRD2C-zNpt)
[Mar. Environ.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797578723810958&usg=AOvVaw0kJDqwoDgOEh84ud6Hhluy)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797578723811023&usg=AOvVaw26RmvGQQ0sRQKg26-gcckR)[10.1016/j.marenvres.2018.08.003](https://www.google.com/url?q=http://dx.doi.org/10.1016/j.marenvres.2018.08.003&sa=D&source=editors&ust=1797578723811102&usg=AOvVaw29IxYIkYEURSvcQcd6iJq4)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797578723811171&usg=AOvVaw2M9gqMAJaIRfukNpwQzv74)

5.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797578723811311&usg=AOvVaw0KaPk_8GWFRatBZpt5fnXY)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797578723811378&usg=AOvVaw3T1ieb587lpsyeuw2XZjSa)[ Diel
shifts and habitat associations of fish assemblages on a subsea
pipeline.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797578723811452&usg=AOvVaw1Q0o_WuRhLojOgkGRKyDXl)
[Fish.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797578723811518&usg=AOvVaw1ao-6p3mrymYnxPYTswNsU)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797578723811582&usg=AOvVaw0L48cKBQ9g9x1cwMPz8BPK)[206](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797578723811647&usg=AOvVaw0DUR3Ts20EBRwGISOBDADP)[,
220–234
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797578723811715&usg=AOvVaw11QuakjpYSN9EMSMh8T14T)

6.        [Lester,
E.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797578723811857&usg=AOvVaw3BCTjfsPBGaC24QvKVIsV1)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797578723811924&usg=AOvVaw2ZAmL7ZkGo0aiz4cAzmuQi)[ Drivers
of variation in occurrence, abundance, and behaviour of sharks on coral
reefs.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797578723812015&usg=AOvVaw1w0gdN3L_1yS4VJqg2fKyt)
[Sci.
Rep.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797578723812080&usg=AOvVaw1tPPdFA8M56nOgy711w18z)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797578723812143&usg=AOvVaw2fH98VwkwRMsSBntBUE--o)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797578723812206&usg=AOvVaw3zGbrH0_qmJN7yJY5xJIom)[,
728
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797578723812277&usg=AOvVaw3o-OnHP5DZCxHl3sm3RRm1)

7.        [Lester, E.
K.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797578723812410&usg=AOvVaw1rN-PdDfBOKYgjzX8ksGpS)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797578723812475&usg=AOvVaw0Swp2MSkw2MKdbnCGB3pAT)[ Relative
influence of predators, competitors and seascape heterogeneity on
behaviour and abundance of coral reef
mesopredators.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797578723812552&usg=AOvVaw2ncRbxamT5RM1TJ_VVbHuS)
[Oikos](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797578723812616&usg=AOvVaw3levtMJGGWoJ_vGVtTO9g2)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797578723812679&usg=AOvVaw3Qmmw4R3zbXTbOgehhcyZX)[130](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797578723812741&usg=AOvVaw29IPDYwLnTyu09DT8f2RnD)[,
2239–2249
(2021).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797578723812807&usg=AOvVaw3Cfpwb7Lg8peiTHyA41IDW)

8.        [Rolim, F.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797578723812943&usg=AOvVaw1BOG9cpE7chhZPvcSL1zui)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797578723813007&usg=AOvVaw2OmUaKOlwC1V1M_9jFuouy)[ Network
of small no-take marine reserves reveals greater abundance and body size
of fisheries target
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797578723813095&usg=AOvVaw28WEnDv_MldehIbxrvaW5P)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797578723813174&usg=AOvVaw2RMQakauvgMV20KkhyUztW)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797578723813239&usg=AOvVaw0JiD4BTrSLLdtbaJjueTzN)[14](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797578723813304&usg=AOvVaw29D_J9MoPihWEmoadlDdbT)[,
e0204970
(2019).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797578723813373&usg=AOvVaw0WFvLY1Pa3aBOvQNGsvt4w)

9.        [Rolim, F. A., Rodrigues, P. F. C. & Gadig, O. B. F. Baited
videos to assess semi-aquatic mammals: occurrence of the neotropical
otter Lontra longicaudis (Carnivora: Mustelidae) in a marine coastal
island in São Paulo, Southeast
Brazil.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797578723813537&usg=AOvVaw3MHp_GNg5u92edbJBAuKPk)
[Mar.
Biodivers.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797578723813603&usg=AOvVaw1wCsw1_0K4w33R2f2VjGoe)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797578723813669&usg=AOvVaw3joma-kr18QzBBgPIKOeez)[10.1007/s12526-018-0868-7](https://www.google.com/url?q=http://dx.doi.org/10.1007/s12526-018-0868-7&sa=D&source=editors&ust=1797578723813741&usg=AOvVaw0uv1Wk6K3mqdoMqZlsQ59Z)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797578723813808&usg=AOvVaw3ER6NjnHz8uI_ph5promqc)

10.        [Haberstroh, A. J., McLean, D., Holmes, T. H. & Langlois, T.
Baited video, but not diver video, detects a greater contrast in the
abundance of two legal-size target species between no-take and fished
zones.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797578723813967&usg=AOvVaw08XxLrCod5-lhc5c39co7i)
[Mar.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797578723814035&usg=AOvVaw1KP6TUGzOG1S9C0EqtjP1s)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797578723814100&usg=AOvVaw20shOX7axAR6BgXAnvSr0y)[169](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797578723814164&usg=AOvVaw252piBsC9VAnpvWgUvRgAE)[,
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797578723814229&usg=AOvVaw1aVdWL-BlCfEeuWhMqBI5I)

11.        [Piggott, C. V. H., Depczynski, M., Gagliano, M. & Langlois,
T. J. Remote video methods for studying juvenile fish populations in
challenging
environments.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797578723814389&usg=AOvVaw3NRL8X17CYDC2vZ0yv-FNk)
[J. Exp. Mar. Bio.
Ecol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797578723814460&usg=AOvVaw2Wt-zf2SYbgSKPnmGH1KuA)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797578723814525&usg=AOvVaw3BDxivUN_PiLUFzsTwnzmj)[532](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797578723814589&usg=AOvVaw0P0biNk_BXU4xRWiuFpmPJ)[,
151454
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797578723814654&usg=AOvVaw1ygNY6zz1w-47zXrXLZl3p)

12.        [MacNeil, M.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797578723814787&usg=AOvVaw1lA85LSp_47yn_YFmY2xvv)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797578723814873&usg=AOvVaw14_xCGUeLXsIKaJTPErbj4)[ Global
status and conservation potential of reef
sharks.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797578723814944&usg=AOvVaw18nfCkA41NazmoZLCYnYpb)
[Nature](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797578723815008&usg=AOvVaw3BG6i10od4N8EJiUu-_e58)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797578723815072&usg=AOvVaw0EDiWaug-YiaN4PdMcZTH3)[583](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797578723815144&usg=AOvVaw2Xjsj7-zQDsn_UMfuSK5jY)[,
801–806
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797578723815237&usg=AOvVaw3ZRuY0fEAHseu3o4TFEbrv)

13.        [Goetze, J.
S.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797578723815408&usg=AOvVaw2-XDF92m7jDa0oVvBn-pfL)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797578723815480&usg=AOvVaw26AW1hqr6PZ8gyFwaQncnf)[ Drivers
of reef shark abundance and biomass in the Solomon
Islands.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797578723815554&usg=AOvVaw2hsyq7mh9FJy0RGj_q-Duy)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797578723815619&usg=AOvVaw2U7dkjMuLeFflo2h4U5D6U)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797578723815683&usg=AOvVaw2jK19ml1hAIX7yT27Qxi8c)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797578723815747&usg=AOvVaw2L4i4yontP3VCnNbz601cL)[,
e0200960
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797578723815817&usg=AOvVaw2oi-caRTyCCOilnJfpNy1M)

14.        [Wilson, S. K., Graham, N. A. J., Pratchett, M. S., Jones, G.
P. & Polunin, N. V. C. Multiple disturbances and the global degradation
of coral reefs: are reef fishes at risk or
resilient?](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797578723816014&usg=AOvVaw1XXdcL5QQNAiZfXa5Az_YF)
[Glob. Chang.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797578723816086&usg=AOvVaw0TVARFBuN3p06l7aPgYPS0)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797578723816151&usg=AOvVaw08rnX97U-mu3XcVLeZJir6)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797578723816215&usg=AOvVaw0dywVxfdkXnd7lUZWybqIb)[,
2220–2234
(2006).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797578723816283&usg=AOvVaw23-1xD8Fm1WoN5ame1UHwz)
