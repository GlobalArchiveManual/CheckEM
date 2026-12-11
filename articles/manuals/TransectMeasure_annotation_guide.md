# TransectMeasure Annotation Guide

[ Download PDF
Version](https://docs.google.com/document/d/1c0lo-wQbJqHk0GPm824wP3o2zVROBeT_G25M46eV6js/export?format=pdf)

![](https://docs.google.com/docs-images-rt/AIpPl2A1ZLAwCmkQHFyXKl9i4FNKkMTFGxD7WVJgTYtjruAOM85qOnku3Xh3Gjm66ImXQUIZAu_l0HKLqJNgzQb7V8KNcxaHKbtVVpXWsRwQk8C7MfwjwCTOlBZkmiwSZj_yEq1iqnGpqZDS_Fe8jCHspuj3GQzbq5Pj7HIHBAo=s2048) 
     
![](https://docs.google.com/docs-images-rt/AIpPl2BJ7Z5bcUmlEJUEdToCCfelEB4kY6JjW2Sjyd42FPbmiP3ou3yxrgkypoIGgfyivcLoOimHGkN_knnZyUvHPe9zb71qfSx2Xg_n2hbT_TgoRY07VV0FOBkppQW_s4vmxl1TqfTyQV-oq89r3evBFap6NWU7vgLwOOdg3ng=s2048) 
 
 ![](https://docs.google.com/docs-images-rt/AIpPl2A43Tv13W60YlfJOA23gN1BmyWV02LHkRas5yiZFYlnSyKaq8ILp8XMjShtZKAbLGDch6QV7uMxlpsjB8LzEZKYNI3agOIVUugTkvh5GkpsaqYhGJuHsvVNCOObFmadTl-yai21NWhlVrg3TbkxK-wsF78DneQ7yue2BJM=s2048)

Annotation guide: benthic composition and relief for horizontally facing
imagery

Updated: July 2024

![](https://docs.google.com/docs-images-rt/AIpPl2DGvcZq99gQp55Pwdi22txZ88NU3W5ZaTDPnuJp4kdVyE0DibNgm3P_5v-9z9G6c1MAZVw3SU54j2lPnm7v20GRnOjH63_C9WxvVhdutL4HEvmUirTEkTHxkhw-GMxQhUAaNd_b6qQ_D9CwoP4NTyvFeVa7WrIR0d-NWMg=s2048)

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1796973283954572&usg=AOvVaw1ig7aKn21sayHyjrAtuz3o))
and benthic complexity (Polunin and Roberts 1993).

The annotation approach is rapid and produces point annotation-level
benthic composition and mean and standard deviation estimates of
complexity, which enable flexible modelling of benthic class occurrence
and fish-habitat relationships. A set of scripts to ensure quality
assurance and quality control are also provided.

### Brief explanation of the methodology

1.  Classifying the benthos composition

Our recommended approach to characterise benthic composition utilises
[TransectMeasure](https://www.google.com/url?q=https://www.seagis.com.au/transect.html&sa=D&source=editors&ust=1796973283955253&usg=AOvVaw3DgxOgwIZD2YcQsn5YbJhf),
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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1796973283955570&usg=AOvVaw3E7frec6lkd4KNhp-TmeWg)).
 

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1796973283956232&usg=AOvVaw2W6Dl1wyih56DO6IdbFdZH),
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

![](https://docs.google.com/docs-images-rt/AIpPl2DPe_lTDawp1swN6QbO7L4KuhSdy2gfHwMuCEf0J6G6-XkbYSTm8UVT30fVN0V0zkStLRq4qFDZ-7qle0hGsx8bp1xnGXhtWQXmnxEC2cvheXjbujlsk40OluDGZkaR5fQ80mXIa58xBCn_0-xvj7eGpV9sBkeZoIA=s2048)

##### Figure 1: TransectMeasure initial opening screen. 

- To start an analysis for a new set of images: Go to “Measurement” \>
  “New measurement file” ([Fig. 2](#h.xxy7mnve9pur)).

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2DsDsDx-gs5q0nRwI1q9GVuZyXBFNrchtvaMa7CJbRcg6b3VgaRMCSV9fC6ScYRzc865iiFfMBmp-cuy0bYax6g1XBxLbBdrKBD6GuLE_Ixjw6ObJDU8j3WHv2swR1CwmlCdHoYfpk-rflLcV40d7E5680XYRC_CZTsKw=s2048 "image_tooltip")

##### Figure 2: Creating a new measurement file in TransectMeasure.

- Locate the folder where your images have been stored: Go to “Picture”
  \> “Set picture directory ...” ([Fig. 3](#h.5braz3xbt2)).

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2DIPQIn3MLQQVeGqocigLI_R24nmWV8V1vK4rsKy0IdMvVYLxEeOuFXGtKPEWSFEeJgWOjYJiRMcwcnxTXNFuZS9lWabDkyO8WZUWvhDj9ZHMXIKeOzqk9BxZz_5nnIwabYmXCke8IwmdqyNlcprCja5pPKqkV0Ko8=s2048 "image_tooltip")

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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1796973283959066&usg=AOvVaw2sdOVYEXmThZa6FZDu0G7I) -
  ‘Schema downloads - benthic-habitat-annotation…’. See [Levels in
  annotation schema](#h.cf5m2n6emqar) for more information about
  choosing a schema.

![](https://docs.google.com/docs-images-rt/AIpPl2DUWjpZ5TAcPtibnlsncU04uGvG5nKt9BDj7mV-snA0e780m6kE4W0qjaMrNOrGPQBpS4CnkWR3Ijkuo10MIEe-fYLXXg2YApVFoITsVHkH1bzOywbP1XNSFd85oOE25-L6jdStdNeBWLfCe3fDL4xekiPEF-Uj78k=s2048)

##### Figure 4: Loading the attribute file in TransectMeasure.

- Set the information field names: “Measurements” \> “Information
  fields” \> “Edit field names” (This only needs to be done once per
  user per computer).

&nbsp;

- Field heading 11 = “campaignid”
- Field heading 12 = “relief_annotated”

![](https://docs.google.com/docs-images-rt/AIpPl2AjZNz8foucHOXilsdguoxooE9lBfSYJQpylIbsCnxavfKWjhd_wLqfk6FBMNsGsFt0HwSvBjkQhdhcNgRsN5wxcJTu99t6gCzw1lqEdHa0G4c-QST_0kkMbzK1rnnKAI7zGJrWFrZ3NxCoLDgKg4VKhLYdHs0_FiGgSOk=s2048)

##### Figure x: Setting the information field names.

- Save the observation file: “Measurements” \> “Write to file” (Fig x).
  Our recommended file-naming convention is:
  ‘campaignid_forwards/backwards’ for BRUV imagery, and campaignid for
  BOSS imagery. We recommend saving your measurement files in a
  dedicated ‘TransectMeasure’ folder for each campaign, and periodically
  saving your work throughout the annotation process. 

##### ![](https://docs.google.com/docs-images-rt/AIpPl2CuSP5a5YOhmJRrA1OQoPjyeDInmuY83hweQKldBhBZxe0Mb-or9iJrhDQVryklt32Iy_S2NJKUWxen0_lqjaKlJcy3HvJF_ruTYxejCt-bcPhu-3swQm6A2AsujMQegkzclJ9O8N5xAuD0OBkStM6FpFuhCagCrGud=s2048)Figure x: Saving the measurement file. 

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

![](https://docs.google.com/docs-images-rt/AIpPl2BYF7V0M7OgSPls-Ffz67xViR0tf4LdU6tjexyc0rN30aD4PDXyNIPyU5fn-mHCsLF_EEQOvi9r8WNme4JDfzRdKSZPFZIMLT3RJ7616r15BThLGskiw4TCt-2rPwQpUbnSotWfpvU9g6d5Pvtn-mZ-ItgWqz93JHGdL4k=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2DAGcVSXt_cBgr9dPjVaTEpOWS4pbwHRqTBQi8FD-AVl2iolYdlf-dcERasMSWvGLxAoaYuGq-lOhsgSmUxc4576ZTCGgcjboT_12WOAueWVWlS2KPqnQhN61pQjIE9zbS3LhBK8qK-FLXjj7UMqxrJKASla1un_jtqew=s2048)

Figure 5: Adding a new area of interest in TransectMeasure.

![](https://docs.google.com/docs-images-rt/AIpPl2BmADzCcwZizhfytVVuok1kk7WsKEHoQtKvUAf6XpEYykGXyfmPj7KTfgQ5PpuT4J5rZJKYOA8GynlvrRUg-1IwvbxaXvVKtaZfIb5Zw0O3ILlEODpwUYZ95XpysiZS4oLhFg6qmw472f1MgNCGTP2-W1RuAGuyJiXTJ9g=s2048)

- To set up the random points:

&nbsp;

- Go to “Measurements” \> “Dot configuration ...”. And change the
  settings to: Random dots, ‘Number of dots’ = 20 (Fig. 6). This will
  allow you to classify the benthic composition according to 20 randomly
  generated points over the lower 50% of the screen.

![](https://docs.google.com/docs-images-rt/AIpPl2C2kbOzrsfxIDBxseCR1mVs1Nr0msNRUqhseDpxt4DZKakpm3tJYbzeFhyqN2fM69syJi3XZjhk-aO8JJc4mBmVQn8yPHcHAff9TEdsYYkWL7q6qYB4n94TCK_Bxyzh5fMzc8GUtHi5MvNiAYFwKl6nGVC-ZMbfSkBYeA=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2BWcyx_wv0QRj3c-3rM47lVLqYZp5IyPeCTDIBm5WAmmj46Vd2nQNVClqGe4J8hWD5PnQzBIZVSUjfJ-otl1Bf9WZlBZ_Ti7J-LYRlW6KfkYHeTy822ZBihAI7GAkHRGQLhDPzJMzzmGx0hRecD1-OdsmwkavfMGoGCQis=s2048)

##### Figure XX. Total number of images/measurements in the TMobs file.

![](https://docs.google.com/docs-images-rt/AIpPl2DgTQPlILolHN-Wfgqq7b75M6AsHAHOEw8H44MmY0t1GO43weoxJS2us7ftHM7H7B4aCxnu9ELyyzsHN405EB7VSUfvtmdE-w7QXVx35REGBPREmjIruDcKCTxUWA8wh8KwJrxnXY8HYOLHUBt9fwwxqHtGG7InfGPg8A=s2048)

##### Figure 7: Adding dots in TransectMeasure.

![](https://docs.google.com/docs-images-rt/AIpPl2Anr2LYqNPrPyo5KSi5-dsQ3uHJ3ruSR8-OxjLtiwKttrQcfNpuSj0m0KGzs-XT4SzZdD-_W8bbUjr7OfHbyyJzzlPZG08UyvCmupED1BNF7ZZdNcfHigFImPN6En9x7b2A84SLyhqraSqxGewGK08bZ24HkZyCCz3gfUM=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2BZJjtH_3fhHDzUoMDBJ1ISpENjVtmmg3LW369hK0DyqQ2mbvYwNLwJJpJbnji7u6p6UJJe2JZI7EzrfRxDyL0VjTbsXXSNaDW6JQsrIivHJR566_LVgvsFrFG21xVRo2KOI8qxhQeGrlWauLvD28VC0rjNmzjAblEn=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2CMjeUQn33MYJOXTOS2FIpaTZ4FiOQJ8bHKZYAWHRdR4qzTbs4xKEzSCdJa3ckQXqrsiPl99hMfrBOL1zQtJC5v8hXOUG-kNwE7vtqENr5zEmdOlYnexYG057zbZuX_CoEoilYWpIwckNUbAykBuRDu99bSNMWFTwQ7mm8=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2BQsjRzXqFhxzexJIIDyCG1vsAzQBS09nLRtmgdHM_K5MA4lfaQaGuaQ_MsK4BBHkxBITfXgoijAdNknRf6kJYS0HNrAJ8sk28dGiaLjCIEKaepn_RNiKbGQrSQPG70_OZkYwTGproKfT59egyyJbCBPG4C7wXXqZKp=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2BFBTiZ1Nwqg6-BNIiEqijXce-Yl3q5TDb33DGIEcYnTK1krRYmAf8erBisknDhDLY-5lQYVfbGfs-rpfuJdvMhkIo1FOH84hWfWTHZ0lHpRMQk-N7cYNGrfwjLOah1mOE85GZD_HQcqiU069nIjAoZFnzGSvKwRnTeUNw=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2B59QwdLvUq3XfNo_MqYGKTYQUSwIDetGTwaR2rdO5RXWAjjKXThEP82hbq_mZ8o40dA_87lH31mIsOpY8jagZ8fTCmcdv9tp9rc8HB9kxKVNXW_iDfmwBsDsX8bqHkZIJI3yHHTXFlHMZBHxhAxlsKN1ysKQhCobybtbA=s2048)

##### Fig xx. An example polygon selection made around multiple annotation points. This selection allows multiple points to be assigned the same attribute.

![](https://docs.google.com/docs-images-rt/AIpPl2AxpT4f6B9CLQWDX2N9s9qv-E-Rav-wYEdemr9BRIt4r5-r6fgH4cNHl5Z-34ZeOrE4PoPq9VnZ60cVGlHr9Yb_7KUG42dRN6abgxHqW7R0aPbRS3bGaebGcugJRo2rzI3yGA7PX6a22XUnHMcPRn9q76A6RosQi9DWm7E=s2048)

##### Fig xx. Editing a polygon selection to assign multiple annotation points the same attribute selection from the schema.

- How to change level of schema

##### 

### 4. Classifying the relief of an image

A separate schema for relief is available for download via
[CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1796973283970060&usg=AOvVaw0VsjoxWHZWr_DWm-LQYWun) -
‘Schema downloads’. 

[Here](https://www.google.com/url?q=https://docs.google.com/presentation/d/17UJJwhTpNy2hRC4jBb_Hz24ppvlwIHj1dMp-URR7bc8/edit?usp%3Dsharing&sa=D&source=editors&ust=1796973283970339&usg=AOvVaw0uN3WcET99jFuHRShHor-v) are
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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1796973283971146&usg=AOvVaw0PFivxE7E9a6VBlrLKKXx-) -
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

![](https://docs.google.com/docs-images-rt/AIpPl2AiNhmwfkuJekDamz_rCnbXjgGYQrau2C44fms104X9jMKTJt-ivfGm_OycBi6nJYaAetGzyEAMdKM6wPpc5akOZiNfvPrWGBE6N4i6550FQDeySonzb1VT5itk-uQG7h1gHwzqZkUQD7MLmBKU2EYqBPvRQ7MHSblIog=s2048)

##### Figure 11: Setting the dot configuration in TransectMeasure.

- To overlay the grid: Right click on an image and select “Overlay dots”
  (Fig. 12). The name of the image will then appear in the table to the
  left of the image.

![](https://docs.google.com/docs-images-rt/AIpPl2DgTQPlILolHN-Wfgqq7b75M6AsHAHOEw8H44MmY0t1GO43weoxJS2us7ftHM7H7B4aCxnu9ELyyzsHN405EB7VSUfvtmdE-w7QXVx35REGBPREmjIruDcKCTxUWA8wh8KwJrxnXY8HYOLHUBt9fwwxqHtGG7InfGPg8A=s2048)

##### Figure 12: Adding dots to an image in TransectMeasure.

#### Composite imagery e.g. BOSS

- Annotation of relief will need to be annotated in a separate
  TransectMeasure file (.TMObs), which can be set up by following the
  same steps defined in ‘[1. Load images and attribute
  file](#h.qynxz9u1xouc)’.

&nbsp;

- A separate attribute file is required for annotation of benthic
  relief, which is available for download via
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1796973283973507&usg=AOvVaw3reiIpFhODAsCC-Kqcd82h) -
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

![](https://docs.google.com/docs-images-rt/AIpPl2BvkNFVXjRSuzcwuNWRgLAHDygLXTAwOGVQMg5XZn4cIIxm_XcqOn8a7NJ6eRPRqORAfOGUyt8tdyLWMFrkJfg9WWn8o7fycnspD3DMla5uSei4krs6l5tr4tpRYlmMhr63Hp26IoH7WBrfHnL3-rag3pQKo45KAmjB6K4=s2048)

Figure 14: Example of a stereo-BRUV image annotated for relief.

------------------------------------------------------------------------

#### 

##### ![](https://docs.google.com/docs-images-rt/AIpPl2B8of1uaA90KK8PWdhrPVy3ZIlDUx0Ok3_7hnngxIndC4cpF_TZPbR2mUz_RNT4_JRk-7f9VBk4eXitYKYAUnEkY4D4GQi5kRc4mT8SmVDkRx548SChyG0LtDtB3e6y8WBehUIHAaaOGsJpDcfpqlgN3B5DB0lOtEqq4to=s2048)Figure 15: Example of a panoramic drop camera composite image annotated for relief.

### 5. Exporting from TransectMeasure

##### 

- To include frame information fields in the data output: “Program” \>
  “Current settings” \> “Include frame information fields in text
  reports” = “True” . You will only need to do this once per computer.

![](https://docs.google.com/docs-images-rt/AIpPl2DVFuYA3wI-RoXNWBjwg9Rk5ZVm1UUHg725AiBzjPwO43-MKqnjbJSCSZ5XEsu97pXjGB1LDjS-VeUVrwkbQZfy1_yaM4kUxf2TlkcQ5fMGcJpcDQIdVpX5PBS1wgTWmf23tcZw3iCeFyOOdtQni6cGJtba2CfyvcTWCl8=s2048)

##### Figure 17: Changing current settings to include frame information fields in text reports.

- To export text file summaries of annotation data: “Program” \> “Batch
  text file output ...” (Fig. 18)

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2CoFLMNwf3dz1f7YHXdGJvrwzxMWt1tnrfrrgMhycxJiua4AvVWNw75JjB8t1bKeu2NkI7rV6JJ_vmzq0CRftH1MXHGI3HSX95aQoZd0ytXaWnshK31OfxtWdmWle89f-OGL7Ii7PvH_ZV1Ep9KsPK4F3Omk27WGk1G1g=s2048 "image_tooltip")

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

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2D3rWJ532NInR8wdBJwteczuox_avdvJ0kOG-FOcPwUgPKn0L4mwU5tMs0sDgAD0SwlpQylq8vgNNXiR1xgrSmCW3f5HxAqObaCTZG1YOdO6zNKDkKg2A1Yy1sbefJ3Wzdh4YrScMBFqYEh_OeGFPKuowU6RUXtME4=s2048 "image_tooltip")

##### Figure 19: Input and output file directory options for batch text file outputs in TransectMeasure.

## Annotation summary and quality control

All corrections should be made within the original annotation files to
ensure data consistency over time. We recommend the following approaches
to ensure quality control:

- Check that all annotation points have been assigned values (see R
  scripts included in the GitHub repository -
  ‘[forward-facing-benthic-composition-annotation](https://www.google.com/url?q=https://github.com/UWA-Marine-Ecology-Group-projects/forward-facing-benthic-composition-annotation&sa=D&source=editors&ust=1796973283983121&usg=AOvVaw2iUHl_CYYcuv-kEFVaMar8)’).
- Check that the image names match the metadata sample names.
- Check all successful deployments have benthic composition data.
- Visually assess data for trends, outliers and potential errors (Figs
  19-20).
- Spatially visualise the data for patterns in the distribution of key
  benthic classes (Fig. 21).

![](https://docs.google.com/docs-images-rt/AIpPl2CIW0nzgNgoF85ekQxTwGCUDNiwZDt_E_sbma9HNPUrhhistpE-zdqSAFTaOR5TGpRyTR6NTfhEuro3br8ox9ey_P7K6Qk4u-qsPuMHhKNRZ6KOBL5YuWJ_4HAW7ZVfmGu6xz-WkoxtAiKNRtctOiuFHMe6JO5FVY7l-Mw=s2048)

##### Figure 19: Quality control visualisation of the benthic annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2Drp7pvNp6Sg4RRAH0M9Cb2u4drUzawPYfLu_eV0N_C_AOryWyzD0xPISUhqqiFnxGicVUduwAI4vFRQl-3elDVlhgdUL83XyczX0066ec-ZSKAMfE5Pne4PBzELDUm-mkK-aqgch29XV-KA8f8-FgTXe8H8rN-l-_Xcz0=s2048)

##### Figure 20: Quality control visualisation of the relief annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2DrjERegthkHg5O5p5MXYr0oD63VAuIQe-tU5nGow3bUkkyJNsaBBejc4piGgOR-WF0PnRpgbdpxk2Z1KSkeuX7F1896EP8-Yp0lsmsqyKQqj5TOa9YmQEzazY4EDgNisyHv1CYCog7Zisgh7CMbSw8dm3XycTXu_F_DAk=s2048)

##### Figure 21: Quality control spatial visualisation of broad benthic classes annotated. 

## Examples of publications that have used this or earlier versions of this SOP

1.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1796973283985603&usg=AOvVaw32tnxjfqEwxAuwi9qFCxJs)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1796973283985734&usg=AOvVaw1yG_uo2i9uW_ZsT4bJtwdM)[ Distribution,
abundance, diversity and habitat associations of fishes across a
bioregion experiencing rapid coastal
development.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1796973283985868&usg=AOvVaw2wY5LV0EEgri8FsGtV0MYr)
[Estuarine, Coastal and Shelf
Science](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1796973283986033&usg=AOvVaw2kdYd-tPqdJCGLvMM1s0cM)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1796973283986166&usg=AOvVaw2dO2zhsqtHYSHZjQufUrZB)[178](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1796973283986335&usg=AOvVaw1NTmr2pfbu2JDo0gKIgNrl)[,
36–47
(2016).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1796973283986477&usg=AOvVaw27No06FYJPt3mbKm8lepTg)

2.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1796973283986832&usg=AOvVaw35-wuU63LI7HuuHxL65uFQ)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1796973283986978&usg=AOvVaw35emi6fHAwNZfjk4-dqW0y)[ Using
industry ROV videos to assess fish associations with subsea
pipelines.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1796973283987103&usg=AOvVaw14hO0ic7zR-JVzAd_XrQQd)
[Cont. Shelf
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1796973283987213&usg=AOvVaw1vg6FU9VUlzAdjXuNWzFeT)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1796973283987309&usg=AOvVaw2850DZyYZW4_KVH90JmMFy)[141](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1796973283987416&usg=AOvVaw1cherq0CEPmgMAb5c3PYwZ)[,
76–97
(2017).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1796973283987511&usg=AOvVaw0OS0MwUnQHmS452deOCI94)

3.        [Bond, T., Partridge, J. C., Taylor, M. D., Cooper, T. F. &
McLean, D. L. The influence of depth and a subsea pipeline on fish
assemblages and commercially fished
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1796973283987831&usg=AOvVaw2tSJozOTvywA3TNtbRmO2o)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1796973283987963&usg=AOvVaw11pKajEzvUo6q7O4K1hO92)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1796973283988056&usg=AOvVaw1aVWxeMZfxXR518YrxczbD)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1796973283988155&usg=AOvVaw0JYV-bE1eYDQ2SULCsWY3t)[,
e0207703
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1796973283988285&usg=AOvVaw1bBXBDg0xlUSFPrDsh9D0V)

4.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1796973283988614&usg=AOvVaw3FgK516kDKzPDmWvmJaP4D)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1796973283988781&usg=AOvVaw1VEe7RwARlApQX17caZiUU)[ Fish
associated with a subsea pipeline and adjacent seafloor of the North
West Shelf of Western
Australia.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1796973283988944&usg=AOvVaw1L743KG6Ufxb1aPKgqHPFL)
[Mar. Environ.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1796973283989092&usg=AOvVaw0OAsyYsfftxQeLs8mWtrEa)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1796973283989232&usg=AOvVaw0jWtSe2uXQE2M_ITHZ-FVs)[10.1016/j.marenvres.2018.08.003](https://www.google.com/url?q=http://dx.doi.org/10.1016/j.marenvres.2018.08.003&sa=D&source=editors&ust=1796973283989400&usg=AOvVaw1-RverWpgUgbBPYmqjRcjQ)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1796973283989537&usg=AOvVaw0oGqukevgN0xh2no0tZbuk)

5.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1796973283989826&usg=AOvVaw2myliMT28Xn_5SkWIPsvCp)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1796973283989965&usg=AOvVaw0V6o-LNZ6irWkvhG3AoSvF)[ Diel
shifts and habitat associations of fish assemblages on a subsea
pipeline.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1796973283990121&usg=AOvVaw2oAxqWY5NHUSRaXL5kX3Ar)
[Fish.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1796973283990279&usg=AOvVaw3toWB83KYRmSAg1UgSowwi)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1796973283990412&usg=AOvVaw3rR8TC-9FmdwlKTB5fDGFJ)[206](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1796973283990552&usg=AOvVaw3wulf4usqvF9si5BgGnj7N)[,
220–234
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1796973283990700&usg=AOvVaw1x4AOl150MKhO64IoxvUgQ)

6.        [Lester,
E.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1796973283991016&usg=AOvVaw2osXdlpTiwL3o2u8nnshfT)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1796973283991217&usg=AOvVaw2g5fAByiyCxo4zLnR9uH6v)[ Drivers
of variation in occurrence, abundance, and behaviour of sharks on coral
reefs.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1796973283991368&usg=AOvVaw0VqG4pKZv-jyP-r-e7CrLi)
[Sci.
Rep.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1796973283991477&usg=AOvVaw1nRlkfvdrOWUUc-mOH72gK)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1796973283991569&usg=AOvVaw3vcpuBE_N4Jb4s0ulxzlFK)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1796973283991657&usg=AOvVaw1zgnanXt1h1ln7vX__lbDS)[,
728
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1796973283991761&usg=AOvVaw3u64uDNKUxqdPacdf0Klpt)

7.        [Lester, E.
K.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1796973283992029&usg=AOvVaw0sPhtghlzG5d5Aq0mnllZS)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1796973283992165&usg=AOvVaw0J9p7vocpBaqW0X0X1J54e)[ Relative
influence of predators, competitors and seascape heterogeneity on
behaviour and abundance of coral reef
mesopredators.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1796973283992345&usg=AOvVaw0ce9AtBfoyZQUYNuQL9OGt)
[Oikos](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1796973283992478&usg=AOvVaw1a_tE_XxCVk_pCQUHNEYr7)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1796973283992612&usg=AOvVaw1TL6Y9B2OkOEsiNFFLvFoX)[130](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1796973283992747&usg=AOvVaw0WpHIKt09P-J2G6cd1o7O7)[,
2239–2249
(2021).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1796973283992883&usg=AOvVaw1WGIoC2fPwt5nUT3rILBWz)

8.        [Rolim, F.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1796973283993217&usg=AOvVaw3dnBi6XtbseH_7XSfxpb2y)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1796973283993364&usg=AOvVaw2ww3Ic5hd1_h0V2wMkhusx)[ Network
of small no-take marine reserves reveals greater abundance and body size
of fisheries target
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1796973283993522&usg=AOvVaw2XRAZJRlDXb3MqGKs6pdMZ)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1796973283993657&usg=AOvVaw32afx7XNxSWhFd99-jn7Sl)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1796973283993786&usg=AOvVaw1ee0yc8c6buAPrcDKvobOP)[14](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1796973283993917&usg=AOvVaw31A492DtylWp0blrZ6kvJu)[,
e0204970
(2019).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1796973283994045&usg=AOvVaw3H60Az4y8Z_F-o-McIBTNr)

9.        [Rolim, F. A., Rodrigues, P. F. C. & Gadig, O. B. F. Baited
videos to assess semi-aquatic mammals: occurrence of the neotropical
otter Lontra longicaudis (Carnivora: Mustelidae) in a marine coastal
island in São Paulo, Southeast
Brazil.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1796973283994462&usg=AOvVaw2D6Pz_SRlAg5ynzvyO4OsG)
[Mar.
Biodivers.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1796973283994602&usg=AOvVaw0qu5KJcN31pskICAupJ6QI)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1796973283994738&usg=AOvVaw1ONXBXfeg1R9P2DwfaqQo9)[10.1007/s12526-018-0868-7](https://www.google.com/url?q=http://dx.doi.org/10.1007/s12526-018-0868-7&sa=D&source=editors&ust=1796973283994886&usg=AOvVaw1Q_rdY_xbbxd2edravXbtn)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1796973283995012&usg=AOvVaw2uedTFJuKGObGawhB8PG6Q)

10.        [Haberstroh, A. J., McLean, D., Holmes, T. H. & Langlois, T.
Baited video, but not diver video, detects a greater contrast in the
abundance of two legal-size target species between no-take and fished
zones.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1796973283995350&usg=AOvVaw3TkBo3F58qo3GeeKHW-6Sb)
[Mar.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1796973283995488&usg=AOvVaw0bu9qIH3GBu7_5EGp7-unz)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1796973283995619&usg=AOvVaw3rZ6W-2FKSa8OnQqQ8qpfI)[169](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1796973283995771&usg=AOvVaw3ZzBjg3LuJRefV_8ryGbAy)[,
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1796973283995902&usg=AOvVaw1yQTRMtKuAtnip8saOsezC)

11.        [Piggott, C. V. H., Depczynski, M., Gagliano, M. & Langlois,
T. J. Remote video methods for studying juvenile fish populations in
challenging
environments.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1796973283996234&usg=AOvVaw3s4D26EzJhQh5L4_pVqELh)
[J. Exp. Mar. Bio.
Ecol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1796973283996383&usg=AOvVaw1tvmoqw_wDKkOl_v7PKqyT)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1796973283996512&usg=AOvVaw0720QCXPND2pSRmXmIHWsS)[532](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1796973283996630&usg=AOvVaw1Wul7QfuhSkGxahXm8SM6q)[,
151454
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1796973283996713&usg=AOvVaw11LiTJV_c6ezHnYAkyHVSq)

12.        [MacNeil, M.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1796973283996877&usg=AOvVaw11H1tlCLAQI9zaI6i_dcbj)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1796973283996943&usg=AOvVaw3BqrCV-7uRExEK8Bz7fCNh)[ Global
status and conservation potential of reef
sharks.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1796973283997020&usg=AOvVaw0LX2IChPDvdlIQKH8llKjR)
[Nature](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1796973283997104&usg=AOvVaw0E_onR1RtzofLDYjM6G3wQ)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1796973283997184&usg=AOvVaw0Kgv0JwEdRnqZSvzpIxdnl)[583](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1796973283997248&usg=AOvVaw3lourJJNB4rdOLISk49cM3)[,
801–806
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1796973283997323&usg=AOvVaw3E82ZjtuxeC8k1yhmeK3eb)

13.        [Goetze, J.
S.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1796973283997471&usg=AOvVaw0PJKszKnJ9MWx6qqBq2rvS)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1796973283997535&usg=AOvVaw1iDJkIFs5Bhe7INtFoRWjt)[ Drivers
of reef shark abundance and biomass in the Solomon
Islands.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1796973283997606&usg=AOvVaw2oDOvxxBaK6N9zs0pw2-4e)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1796973283997704&usg=AOvVaw227yXpG7SVXNifW9qBq6WK)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1796973283997823&usg=AOvVaw1_8_y9E56ek5PZn6cnSYh-)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1796973283997941&usg=AOvVaw1xf54t2Z7gjGjPn9Wluwxj)[,
e0200960
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1796973283998061&usg=AOvVaw3nsZU-ERVdE9MFiKTXXSRu)

14.        [Wilson, S. K., Graham, N. A. J., Pratchett, M. S., Jones, G.
P. & Polunin, N. V. C. Multiple disturbances and the global degradation
of coral reefs: are reef fishes at risk or
resilient?](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1796973283998400&usg=AOvVaw1S1Pa_rPPjYaJvqMSSnB0C)
[Glob. Chang.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1796973283998536&usg=AOvVaw3nQjYKNkz6IDE_fECdYn6m)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1796973283998662&usg=AOvVaw2Gy8QuVqp2smMavPr26Dda)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1796973283998845&usg=AOvVaw0LT0Pqsu6OSHkYQFQlY5RW)[,
2220–2234
(2006).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1796973283998988&usg=AOvVaw2Ap1WckWOqDUA2Pocaja8H)
