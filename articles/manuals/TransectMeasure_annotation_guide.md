# TransectMeasure Annotation Guide

[ Download PDF
Version](https://docs.google.com/document/d/1c0lo-wQbJqHk0GPm824wP3o2zVROBeT_G25M46eV6js/export?format=pdf)

![](https://docs.google.com/docs-images-rt/AIpPl2BV4eN4wRI5bSyJqknmaYN-eDGykPmIdVuw5Vq70ha7nQ6N9Zjy2srdKACYB8Ezir97dcBVlLrcBqO4F2FBpt-zh8jVi1PRhXyPo2i-7go9RBoxluXRxyQUIWEagY41vi2sNnMCttxUnv_nHT4vKq3heQAJFdWA7spd_qA=s2048) 
     
![](https://docs.google.com/docs-images-rt/AIpPl2AmJZ5Sg3imj-IVLXtq8dBpSELwWmpZOGJAtHl-UlpbBhoghEjRiETmAf4EQEUIgyABrjwNF6uS-bNKAdNg_rKdU33QYe5GhxJW2CVK7JFKS2rvEMJh7om6_tSvmz9UjRwbXN1cEW6fKAK0GMPNoVo5lEbM6OPQpo27V7I=s2048) 
 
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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797566524209619&usg=AOvVaw2pVAQwkl3fhICno4GxzQcK))
and benthic complexity (Polunin and Roberts 1993).

The annotation approach is rapid and produces point annotation-level
benthic composition and mean and standard deviation estimates of
complexity, which enable flexible modelling of benthic class occurrence
and fish-habitat relationships. A set of scripts to ensure quality
assurance and quality control are also provided.

### Brief explanation of the methodology

1.  Classifying the benthos composition

Our recommended approach to characterise benthic composition utilises
[TransectMeasure](https://www.google.com/url?q=https://www.seagis.com.au/transect.html&sa=D&source=editors&ust=1797566524209965&usg=AOvVaw2bFT5MVmWiPakgUjBMr54A),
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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797566524210103&usg=AOvVaw3m2cWacECAuOGigyt0C9_4)).
 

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797566524210394&usg=AOvVaw2J__RrIJhB8z0li8TnfFVN),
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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797566524211559&usg=AOvVaw3PWEgsiV5fFxc4MKPD6dCF) -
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

##### ![](https://docs.google.com/docs-images-rt/AIpPl2DKKKfeTzB8Q1fOH9_1r_AA0SopmLEinzxAMJhrGK2PQJfM_zK8MVFeRhdaS1DtLet2AE-IGbQRhN31U0PL113ofrlapFLsPaEcjrGrM8SazgGm077gAeTHjBB9vPhKwgaE-UJfpu1p8CyOQJRq519HRDPOkT1LMqKA=s2048)Figure x: Saving the measurement file. 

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

![](https://docs.google.com/docs-images-rt/AIpPl2BqYxGYAn2tAt5O_DUWDDLnw2snaxEinbOrCGecnp6nyBNSQnHE7pSIZorWrhySMwdTGZCeEXvhmCn7Tbcu7hTAZHbGBQNdMuccjbX33XKqWnrxRq_j9H2xasz5xT2eOuaOl1OWJ9SuFcQbNffggrdgCkdHo01Ldkc2Pw=s2048)

Figure 5: Adding a new area of interest in TransectMeasure.

![](https://docs.google.com/docs-images-rt/AIpPl2DMwXj_bJ2u5lvOan2kanq0lNFFQPLm-UWox7rZiJKJab2vd3BEQFk2WiUZ8zvI3cG9sRJfVZugIzTb1cji1YL4cgkpDWEAm_DGND2ZWK9Y7cQcenN4JppL4ptUoqdn7MaYL8scm_ZZ7NmKkxmalUM00vJFxQWt2A4uqZw=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2B1kjD7scIXEdtINvZzwqftkszBKHV6dtafgfzbo5avJMyhoIaNDRHAIcQRYUPudwOxuX2DXQ2Fux5546OaED0qWOYQDn7rabwgC9cAdHbJcqXvpcoKGcTSIE1K7AiTX_XWTZHgm9mBJGZSIm_aLItmabUdzwuelPyqCc4=s2048)

##### Figure XX. Total number of images/measurements in the TMobs file.

![](https://docs.google.com/docs-images-rt/AIpPl2Dn_nq8yHeNk3LYDi3NpoxqQy96C4_7aF8CyFiwHPrlz0wBJqsO63yxxvqn4ZNx5pREU0H-rKlxhxXzaHp_FatN67ibAKlNiAX6DlKKoJRp108WpRAjhHm8c05JKtlqKReG_V5eV9pYmQmtLK9DIbKyKoxzUqRYTFz2nA=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2CXwiSBJQMNedtMB0iFJAx9JwEkoSquAQFHImjg4MajYEdf78R6tFG6qHcuLZsGxQalOqN5jWxzRlrdOGXimNuWIaoP3DFLhmEC2tFVSOmGFP9c2G93OdjzAOSpLilG24unhRCXZ4_H83_O8uHWNtunCXaMiUmPUS_IwyA=s2048)

##### Fig xx. Editing a polygon selection to assign multiple annotation points the same attribute selection from the schema.

- How to change level of schema

##### 

### 4. Classifying the relief of an image

A separate schema for relief is available for download via
[CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797566524216235&usg=AOvVaw2jT0YTJQIR2tEFbkrRRg5o) -
‘Schema downloads’. 

[Here](https://www.google.com/url?q=https://docs.google.com/presentation/d/17UJJwhTpNy2hRC4jBb_Hz24ppvlwIHj1dMp-URR7bc8/edit?usp%3Dsharing&sa=D&source=editors&ust=1797566524216371&usg=AOvVaw08f7F6cLVlylvLa2VUYpgG) are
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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797566524216705&usg=AOvVaw2q9UBrfn4pnxbn-UU0owjc) -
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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797566524217285&usg=AOvVaw18vECpnUHoHz5qqxB_bg6_) -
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

##### ![](https://docs.google.com/docs-images-rt/AIpPl2DOZ4SCXY8gvlCDX20A97vk4ZddVx7ebZ-gBOyAcNcUtdv0tFctI72V97y2e-daGD78idBbbk8eiuv92Xrk1CX3PZRliSo6x-Ewi9ltTH8Lc1TmMudSBm2Uv9rXcGqvUm6IuIf5rL1M8r9XNYSW4KtJQ6saWVIWTSdhjcQ=s2048)Figure 15: Example of a panoramic drop camera composite image annotated for relief.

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

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2BxbG1OP0YsB-9z-FpgtFoTLLYA5iTzEGpR0bMkGWpdiOjJEdcAzYImCLclxldnugR3i1y0Eov04F6flrIjbBCp7NWiJPN9m-tkj_8J8RXMbt42IWKUhVotEib048cGEi30ElWPOBRQCi2wMID3Yz6taRXwCXMYKkQ=s2048 "image_tooltip")

##### Figure 19: Input and output file directory options for batch text file outputs in TransectMeasure.

## Annotation summary and quality control

All corrections should be made within the original annotation files to
ensure data consistency over time. We recommend the following approaches
to ensure quality control:

- Check that all annotation points have been assigned values (see R
  scripts included in the GitHub repository -
  ‘[forward-facing-benthic-composition-annotation](https://www.google.com/url?q=https://github.com/UWA-Marine-Ecology-Group-projects/forward-facing-benthic-composition-annotation&sa=D&source=editors&ust=1797566524219542&usg=AOvVaw2F9j9JdDMpSNNV7Hs2VFev)’).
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
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797566524220128&usg=AOvVaw2UFthMZKVfzURoLAvkNPHZ)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797566524220175&usg=AOvVaw1IGpGkghL_xTs_3MpGaivF)[ Distribution,
abundance, diversity and habitat associations of fishes across a
bioregion experiencing rapid coastal
development.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797566524220223&usg=AOvVaw1MEiSJIH9K6Z0GsaKN_lu3)
[Estuarine, Coastal and Shelf
Science](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797566524220285&usg=AOvVaw1siE5dAWO_X7hn5JvkHXrh)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797566524220319&usg=AOvVaw2mCGaP3fbFLMPvfuQmELNQ)[178](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797566524220354&usg=AOvVaw3I_ooqs7rjf_TOpa1IWDD7)[,
36–47
(2016).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797566524220408&usg=AOvVaw3tFJHfrVPn1d0SRVrnBtMH)

2.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797566524220487&usg=AOvVaw1zpWA2gUiTvJIa44BMUoQW)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797566524220525&usg=AOvVaw0qUnMAI6k3kq05tSuaAkdI)[ Using
industry ROV videos to assess fish associations with subsea
pipelines.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797566524220566&usg=AOvVaw1VRu6O9R7-ir8rvbUqlIsF)
[Cont. Shelf
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797566524220603&usg=AOvVaw2Qu4z95ctvDDvxpzUTG-fZ)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797566524220635&usg=AOvVaw3HowU9YkeOx6HTpRpdOSSG)[141](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797566524220670&usg=AOvVaw1adyEm9_KSu4qoFQSzfq0O)[,
76–97
(2017).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797566524220706&usg=AOvVaw1_V1rcYpFA2N57of_aUlvk)

3.        [Bond, T., Partridge, J. C., Taylor, M. D., Cooper, T. F. &
McLean, D. L. The influence of depth and a subsea pipeline on fish
assemblages and commercially fished
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797566524220789&usg=AOvVaw13TWo1qSPwwBOkmFKyUoFd)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797566524220825&usg=AOvVaw23WaoNagHBVlkZzTE7EfDN)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797566524220856&usg=AOvVaw2VbVMRsXP16zECtZ264M4c)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797566524220888&usg=AOvVaw2z-1hwduQGvwQqkifY6loc)[,
e0207703
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797566524220925&usg=AOvVaw0vv1gaGWxI6J9cvq84lbPX)

4.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797566524220993&usg=AOvVaw2aKlipsu8MgYvqoGszoQ__)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797566524221025&usg=AOvVaw0wXD84OGowJy1AcsbrUJco)[ Fish
associated with a subsea pipeline and adjacent seafloor of the North
West Shelf of Western
Australia.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797566524221065&usg=AOvVaw3DQ9U6GL625cbAuvQVxBp-)
[Mar. Environ.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797566524221103&usg=AOvVaw3RhEXjANWe38O6HduZSOYW)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797566524221135&usg=AOvVaw39m6gFrp6YQQ-J90ivcKtk)[10.1016/j.marenvres.2018.08.003](https://www.google.com/url?q=http://dx.doi.org/10.1016/j.marenvres.2018.08.003&sa=D&source=editors&ust=1797566524221175&usg=AOvVaw3xndvai0cwaneQPwX-yNtG)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797566524221211&usg=AOvVaw1ZX225WWcKkaeRntoRdPCl)

5.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797566524221280&usg=AOvVaw3__fXRHKXRZh7Wx0U5kkNj)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797566524221316&usg=AOvVaw36aE9G_PqXpKol622IX6cZ)[ Diel
shifts and habitat associations of fish assemblages on a subsea
pipeline.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797566524221357&usg=AOvVaw1cu19SOIZo9-1eCpjkVE_I)
[Fish.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797566524221422&usg=AOvVaw22ZTbZG10B5kK4oBM5NTsU)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797566524221461&usg=AOvVaw1mrY3eU5-jY-oT7gjXV4p8)[206](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797566524221496&usg=AOvVaw0Wo1DQpHoQvmSpig3aH7E0)[,
220–234
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797566524221538&usg=AOvVaw3u7tSdsmkWzu0zNZkbLpFy)

6.        [Lester,
E.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797566524221615&usg=AOvVaw3JTg6U1k4X7tQ28sIwan84)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797566524221649&usg=AOvVaw1NSH0RYHNUB_PacxyVwlvF)[ Drivers
of variation in occurrence, abundance, and behaviour of sharks on coral
reefs.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797566524221689&usg=AOvVaw2Rb1NPJk13zbQGk2aaZeGN)
[Sci.
Rep.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797566524221725&usg=AOvVaw3r330O-7yy-wuOzzmnRba1)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797566524221758&usg=AOvVaw3Wca5SiNPwij4kTI2OnGpd)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797566524221793&usg=AOvVaw2sJ1Po51Qxm2zoCnldZSMn)[,
728
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797566524221829&usg=AOvVaw0wMmZoS5H89A0ebDHDW9iI)

7.        [Lester, E.
K.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797566524221899&usg=AOvVaw27JhAI4G2YW3-qVaiOv9Kh)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797566524221938&usg=AOvVaw3dBQkH5kGfzXi_PmMBm2qr)[ Relative
influence of predators, competitors and seascape heterogeneity on
behaviour and abundance of coral reef
mesopredators.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797566524221982&usg=AOvVaw1li2gieDZQDOR_tEaiYNJU)
[Oikos](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797566524222019&usg=AOvVaw3AIeg5adY-6Z2MkfDMb_Vc)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797566524222056&usg=AOvVaw2GRmaqebqJdfRroBiXdQZx)[130](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797566524222092&usg=AOvVaw2FKlVjViujQ3NJ6dNmQI2w)[,
2239–2249
(2021).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797566524222130&usg=AOvVaw1vw3Y5U0iDrbQdJdlR7tDX)

8.        [Rolim, F.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797566524222199&usg=AOvVaw0ARb_fwYusssy-RiZWMmqi)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797566524222231&usg=AOvVaw22hZnz9XDvPqHN4O82nuHV)[ Network
of small no-take marine reserves reveals greater abundance and body size
of fisheries target
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797566524222272&usg=AOvVaw1ksrCSMYE8Zp8KTA9InxVK)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797566524222303&usg=AOvVaw1qEvVT1rpSn53rWYlc5H72)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797566524222334&usg=AOvVaw2CJ_-y5sVZCl_2TPxQpzce)[14](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797566524222369&usg=AOvVaw1G_Px3v3VxdJ6yx_W2QVYl)[,
e0204970
(2019).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797566524222413&usg=AOvVaw3mKQ0FqjeI4VqZGvzI_sPE)

9.        [Rolim, F. A., Rodrigues, P. F. C. & Gadig, O. B. F. Baited
videos to assess semi-aquatic mammals: occurrence of the neotropical
otter Lontra longicaudis (Carnivora: Mustelidae) in a marine coastal
island in São Paulo, Southeast
Brazil.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797566524222503&usg=AOvVaw12y3R7tUqjGk1ThVmELZfn)
[Mar.
Biodivers.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797566524222541&usg=AOvVaw1Inhg3V4Y7NNd3I77Nxe-v)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797566524222575&usg=AOvVaw04VZCoQe9e1iCOv60GYuOg)[10.1007/s12526-018-0868-7](https://www.google.com/url?q=http://dx.doi.org/10.1007/s12526-018-0868-7&sa=D&source=editors&ust=1797566524222618&usg=AOvVaw2XgHKnzgtF3fz0FeeEvLab)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797566524222655&usg=AOvVaw0diZWMtEsrVXuhhiqkytu6)

10.        [Haberstroh, A. J., McLean, D., Holmes, T. H. & Langlois, T.
Baited video, but not diver video, detects a greater contrast in the
abundance of two legal-size target species between no-take and fished
zones.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797566524222745&usg=AOvVaw3Kibk2xyDrUW70_RkdDUgd)
[Mar.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797566524222778&usg=AOvVaw1lR-_5wrW7M-SXZUq_YeKe)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797566524222812&usg=AOvVaw3Dpl5_H4GcBM45n5b8QqdZ)[169](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797566524222847&usg=AOvVaw0LsE2yGynyW0jz3cE47TdT)[,
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797566524222887&usg=AOvVaw1aIc-TGz4ueotelImjjIbq)

11.        [Piggott, C. V. H., Depczynski, M., Gagliano, M. & Langlois,
T. J. Remote video methods for studying juvenile fish populations in
challenging
environments.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797566524222975&usg=AOvVaw3laLY9Mgy3EYK7WHFYDO2K)
[J. Exp. Mar. Bio.
Ecol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797566524223012&usg=AOvVaw2MKX_oRfqlXxeVG1a-6HWa)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797566524223049&usg=AOvVaw3H1_FywsjzZ2ALypHV9Quk)[532](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797566524223083&usg=AOvVaw2ySodnPPhP6-4S5lf0A6rY)[,
151454
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797566524223120&usg=AOvVaw0uiOPNf1QN0NAldM7P2eTK)

12.        [MacNeil, M.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797566524223191&usg=AOvVaw0_fdBYOJt1MQIsftQRIoiI)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797566524223222&usg=AOvVaw1qLPIhtom35VByEyC3B8PY)[ Global
status and conservation potential of reef
sharks.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797566524223258&usg=AOvVaw20fBfxLpvm2oPGBfRl1520)
[Nature](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797566524223292&usg=AOvVaw1zsY3Ws5-20GITbzM5ula9)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797566524223325&usg=AOvVaw3zwZ1EAVNGUQlBWBxhL5Gt)[583](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797566524223359&usg=AOvVaw1Q0XzB0OLvTTTClSdN-9ys)[,
801–806
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797566524223398&usg=AOvVaw3ntEsBUuNdS764cLcTFD_G)

13.        [Goetze, J.
S.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797566524223469&usg=AOvVaw3MHfqjU8Nd7ga9Du9xHQdj)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797566524223507&usg=AOvVaw2_U9QwtcVJ0EUD_wiAku9F)[ Drivers
of reef shark abundance and biomass in the Solomon
Islands.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797566524223544&usg=AOvVaw1h_2soaZJfRrF10ej6DZO6)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797566524223576&usg=AOvVaw1mf_QrCKKJrDK-oad-3p_c)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797566524223607&usg=AOvVaw2sVjFLfSfA5SbO82a1zM-N)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797566524223642&usg=AOvVaw3FY0LXQ7DZYNtHK8rzbhKd)[,
e0200960
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797566524223679&usg=AOvVaw299eS565l4qsOeSzwKY8Gh)

14.        [Wilson, S. K., Graham, N. A. J., Pratchett, M. S., Jones, G.
P. & Polunin, N. V. C. Multiple disturbances and the global degradation
of coral reefs: are reef fishes at risk or
resilient?](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797566524223762&usg=AOvVaw1SI65BCCWht1mVT0baXiGA)
[Glob. Chang.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797566524223796&usg=AOvVaw2yWDETtcCUm4jVqoeO8i7g)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797566524223827&usg=AOvVaw0y_3L4UXHiTO_G3_EX6GdZ)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797566524223858&usg=AOvVaw2_H319Eg-EB6Ht0VFQHAk0)[,
2220–2234
(2006).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797566524223893&usg=AOvVaw06hudfkd2ZzMpr1u7MVOoj)
