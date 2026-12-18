# TransectMeasure Annotation Guide

[ Download PDF
Version](https://docs.google.com/document/d/1c0lo-wQbJqHk0GPm824wP3o2zVROBeT_G25M46eV6js/export?format=pdf)

![](https://docs.google.com/docs-images-rt/AIpPl2AaQND2nVERugHXZ6DO4B_K9eyfpdsp7lUe6uFEqhzeVh2En4AwuLQ2wxwGH6k0mWObjpC7078LvKX1M6SjAHdrA0f-vWCsS-mBtaSQQiqnFzOMupL70_bn7oBHzS8Hfh_k16Tm-uZv3NeJrTct80RPvYX5-zNUcWRcF8U=s2048) 
     
![](https://docs.google.com/docs-images-rt/AIpPl2ARePOWMuaQRIijPTr3qAV7pJfQG0mmEpjiJ6cCs_HyP9eAsZZTgP1HDaq1c0QWR6CPBdrETn9niSTcyXls7e5caRT94Wtn7c4gQ0IDy-vjDsocGSXGcsV14MHTZBo2GRgx2LkOK0TYCx5a2jnfNyjbI_wre882sjoJOmA=s2048) 
 
 ![](https://docs.google.com/docs-images-rt/AIpPl2BLkTvBkc8j8G4ZyhSCpQd657ZOicmlNErqc6Eq9uETsENPLNYT1zlX5xKJf3-gMbtNtrYtDy_RvMisyS8qPOsm2LDdKqY_XNI1ArIMw3n5v32_ARB-CD2Ry5W_6uTVDB4kGbG2Hzm27IpHhxYqqipeu9EDYuptMj7VErA=s2048)

Annotation guide: benthic composition and relief for horizontally facing
imagery

Updated: July 2024

![](https://docs.google.com/docs-images-rt/AIpPl2AWFOMWyD6r5LpPCNJVKjqWcExcBbBDR8TR5_i93RwnFHMwJiKV5lOyCVglOqmwjaoCuRXTfO8z1vxUO1wQh79-PFtgkY2MqOQhDMKyfcngeu64sy0o32JubHg_lwMcGhTW-kP-VJbEHX7qK1Ce5O-lb5u1WNeDQB58vPI=s2048)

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797584471189943&usg=AOvVaw1bPHwwBl_cHPlUrKKG0opw))
and benthic complexity (Polunin and Roberts 1993).

The annotation approach is rapid and produces point annotation-level
benthic composition and mean and standard deviation estimates of
complexity, which enable flexible modelling of benthic class occurrence
and fish-habitat relationships. A set of scripts to ensure quality
assurance and quality control are also provided.

### Brief explanation of the methodology

1.  Classifying the benthos composition

Our recommended approach to characterise benthic composition utilises
[TransectMeasure](https://www.google.com/url?q=https://www.seagis.com.au/transect.html&sa=D&source=editors&ust=1797584471190311&usg=AOvVaw3aBupvIDWWKV_V9NT4Bmia),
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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797584471190440&usg=AOvVaw04euwEdJ_flVEI9n8HHj1w)).
 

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1797584471190729&usg=AOvVaw2QFK0Uy8DOzOJJMnKhQ_5R),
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

![](https://docs.google.com/docs-images-rt/AIpPl2AREgPVUP_Se7ERkyMqvfJbAl85RvajAGhexuyqBbLc5Rqz3pRTyIuL7e4HoRZJv7xG2ND2IoCKcwRkwaV1ZWC0yLBNW68kVBm-XfUlZwjF2BJjHSU0fQHgZw9wrLXkJ4lwOgauNFSKluFrut_SG8AOBhfcI93-BBI=s2048)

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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797584471191882&usg=AOvVaw0SPPyr33a4_r1jBeI3zfP-) -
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

##### ![](https://docs.google.com/docs-images-rt/AIpPl2BlOFmlswiz4TKFZtR4MlKVhIuUjqy3KRuTcTSpn0fl73gUc4wMnnEGOy4Jhzd0q2qmtwOS9IH80MR9lXWtoYKP82dq1UVa451gsrHEBBW0Ojy9XLHTbrEdADmEyDCUNjBG10i_U4ioCAnuFQr6a6D6MmTX4c6UWZKZ=s2048)Figure x: Saving the measurement file. 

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

![](https://docs.google.com/docs-images-rt/AIpPl2BKAyhFF3maWzo22Smh-07No09-Cu3sSYRgGZgFtN3iAXaiTe9RqXlKkf0EwKZ2FRmcPVJe3FH4PlU63Q_YIIjTU9o8Jypn6F_c_OaB-T5oIseNE4vgbR1Nh4wfkJW2jzkhgx54Uz1o1sbaDmVNLDh9VQtq_3soSPBLKg=s2048)

Figure 5: Adding a new area of interest in TransectMeasure.

![](https://docs.google.com/docs-images-rt/AIpPl2BbABOE9iFRRFNKrpq1VrThJ2XrggeQa_fJD4x3ZYzJ3DbUOUJiNefaf4CqzuQ92XV2NuJIpRmJA-zKHDhqnxmc5r9PoAdKfBzeDnr3ti6q23xqpfmgoBiKayZrLpA471q0Meo3ZLrMgAEJ9YTM3-xromVIpA39zZpiflc=s2048)

- To set up the random points:

&nbsp;

- Go to “Measurements” \> “Dot configuration ...”. And change the
  settings to: Random dots, ‘Number of dots’ = 20 (Fig. 6). This will
  allow you to classify the benthic composition according to 20 randomly
  generated points over the lower 50% of the screen.

![](https://docs.google.com/docs-images-rt/AIpPl2DJdS8JT45Mc9pnvXwrzE2uQoQBq8DEEoQLrNnjpRQUOIIB63shmwc7nY7FiUI3cbeGNwce2qdTsvkO7wvEoBvkK2IzZQJiWwjWpFGs2nzI0QyHoVoKbc_Lza5PeLbsCF867QSwPjse4e4u-pG3xJDoGZfTA7nK8T3YzQ=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2CD1qrmbTCTyQ8mw-H03RPrIIYGLBpzq-Kv-7NVpU5abShLq8uCInk6Xnm-f8Y7sTOnqxIJr97brwjQeuPDkG_86wEJfY5j3OJ3GlkWJA0qc8F0VVHa5ao_bZDUt5F_Say_E5CX0awl_23mxFLdDOpOnm986uZ5M71OzYw=s2048)

##### Figure XX. Total number of images/measurements in the TMobs file.

![](https://docs.google.com/docs-images-rt/AIpPl2BlBjdJd1KCEK8fW2H5Jpl95IEe3DsNgwSqHi4HX9hKaWrJjZOQM_sk6fQzUitgRdRGiibj_qaW7a4crrzCDIwP24kQnHuer1XwN72dCxeeMFLlgZTgrRoygDtTDTfhMdsKQ5GDFyazfY5bku8bv2pe-gxEEi7mUJaiwA=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2A99Mzb2msVN_3i2QvtCV6vO63plbYZovFvcam14-4LNU91z0ECshCb9fMVMeLaBdDJg2d5YekDEQZto_ufSHAS8KvOE8dirUn0QixqjRJwQI0D36pf7p8hLVJacXl_76fYjFosvXetTTI1GhrGkh4gV5fRl873M8p4ZwY=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2AELxBqxD0zFhCglWV-2UAcHDbgyAYijKPTE2yEIbjy8Cjj7ENFPhZAZnvMfiFqL09R2o14Y5cH7-PFAjZGRdUpwazph9KUKqgfutNLxZfauJTYcaslbvnTROto-OrFoTzYllhIqvDAiZRQW84ewVmg704V5x1BJD-F=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2B9Mj2lfSzTPz3OiDJ9QTyrbolh-Nfk-yNZx9l9ZspKTYnZm05j018XaJWxlLcPxiJigwY-TvR8icgUf0Qgkqs-Woh5kcVahE732ebM_aqXhLjCYsI8JPidwmB1aaD5p_9xiJT4uBWnQFhuYhUoP3KBFmk4IKZ3EwRVQBM=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2ADCm5QbzWVnIQdeMQc-N_j7ksF73b_bkTv2-Evmc_scp5G6e3AYNeDhn601Z3lrCML9mLKzTD89b5WjrvdzKC2XzfnNyKR19cl-16XnQGa48u6CaAdAJLundO_-UOYpasVByib03oBlvrkJJG7DPFM9D3vSYN-tHPrTSg=s2048)

##### Fig xx. An example polygon selection made around multiple annotation points. This selection allows multiple points to be assigned the same attribute.

![](https://docs.google.com/docs-images-rt/AIpPl2AbZhR6qDjjGHFuO7Px242t3rjo7CAKSPES-eok6DW6gjw9Okpowazl99AO6XbynEedSr5u-F2QEwei-FWvRFEYNgSlEM-irGMwPksSTiJnAnbAz2f0UZy4dluS2zQAKy_doOZdj_n7G7E5_aC960jwqClMTIgL6OH7xvA=s2048)

##### Fig xx. Editing a polygon selection to assign multiple annotation points the same attribute selection from the schema.

- How to change level of schema

##### 

### 4. Classifying the relief of an image

A separate schema for relief is available for download via
[CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797584471196731&usg=AOvVaw272XuOnbxAnYzaBrMCcttU) -
‘Schema downloads’. 

[Here](https://www.google.com/url?q=https://docs.google.com/presentation/d/17UJJwhTpNy2hRC4jBb_Hz24ppvlwIHj1dMp-URR7bc8/edit?usp%3Dsharing&sa=D&source=editors&ust=1797584471196875&usg=AOvVaw0I_tEMIk8Q5dQ7Fc6vduIn) are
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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797584471197218&usg=AOvVaw1K3Vrf5egEvX7Ke4DWXvi-) -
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

![](https://docs.google.com/docs-images-rt/AIpPl2BlBjdJd1KCEK8fW2H5Jpl95IEe3DsNgwSqHi4HX9hKaWrJjZOQM_sk6fQzUitgRdRGiibj_qaW7a4crrzCDIwP24kQnHuer1XwN72dCxeeMFLlgZTgrRoygDtTDTfhMdsKQ5GDFyazfY5bku8bv2pe-gxEEi7mUJaiwA=s2048)

##### Figure 12: Adding dots to an image in TransectMeasure.

#### Composite imagery e.g. BOSS

- Annotation of relief will need to be annotated in a separate
  TransectMeasure file (.TMObs), which can be set up by following the
  same steps defined in ‘[1. Load images and attribute
  file](#h.qynxz9u1xouc)’.

&nbsp;

- A separate attribute file is required for annotation of benthic
  relief, which is available for download via
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1797584471197873&usg=AOvVaw0gxWnQsitwtgenQ_bdgp7A) -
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

![](https://docs.google.com/docs-images-rt/AIpPl2BgssUy5xtImR-0rWDc9DdyiYAfUFuXZQ123M48s_B7kdlauicrgoFVsU56eZV62Lbj0faI5taAt2fMbWkADDyGuAsNADpGcLVq8GT2WIw31j5L8paf-10g1TLMNDsJ_RiCFKNlZWTxVtqr-rauZMdvhBZpocWrQZS-wuk=s2048)

Figure 14: Example of a stereo-BRUV image annotated for relief.

------------------------------------------------------------------------

#### 

##### ![](https://docs.google.com/docs-images-rt/AIpPl2C1oIjlg1UPIbzxxVs_cWFlZ7l7ZhOY17A79Ug80-bUFRFkq8CL27AhM2riLfFXbeIWE3jaSZEgnnLRDzIwdGPBHrC92Qr_oS_GBAx9WnhxoT30DNhqZwAVopp4npQ770ga9SEu9PU9G-RP637zgDhiDAhbOqjlRFT8g18=s2048)Figure 15: Example of a panoramic drop camera composite image annotated for relief.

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

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2CCxIEo8to7ahAAGrghiMaoMbKPxjuSEhrGGP7VzRLpR5gQlVSRkRyGJCLLs68c6jxOf4tjqdbjM-4mBLkSgORiBy7L6k7tqpBwoCRGZ-DgrkDAema2V4-cMkg35LgXrahD9sDZJ-KOLxX5LYsYdMw-LtUgZrccHFg=s2048 "image_tooltip")

##### Figure 19: Input and output file directory options for batch text file outputs in TransectMeasure.

## Annotation summary and quality control

All corrections should be made within the original annotation files to
ensure data consistency over time. We recommend the following approaches
to ensure quality control:

- Check that all annotation points have been assigned values (see R
  scripts included in the GitHub repository -
  ‘[forward-facing-benthic-composition-annotation](https://www.google.com/url?q=https://github.com/UWA-Marine-Ecology-Group-projects/forward-facing-benthic-composition-annotation&sa=D&source=editors&ust=1797584471200489&usg=AOvVaw2aVPhxQVuFNRPcxjb8MtTs)’).
- Check that the image names match the metadata sample names.
- Check all successful deployments have benthic composition data.
- Visually assess data for trends, outliers and potential errors (Figs
  19-20).
- Spatially visualise the data for patterns in the distribution of key
  benthic classes (Fig. 21).

![](https://docs.google.com/docs-images-rt/AIpPl2CevoTtImhAkx3uBBx95Ckl7f4NKGCSCSzgzmWpygnxG2f_eDHHVIF3HxUA1qU9FPrH6iv0E2EVdFCZWkkx8rXu8FMN7xXuQ6XHvhk1_LliVQnpJTeauUFE323qsrMdtkGHc1dNv75YUTL5VpGWi8PwxrmnHjFNn-n9aD8=s2048)

##### Figure 19: Quality control visualisation of the benthic annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2BNRQvjxTxW98TrrE1Fsz8qunGCQaCkgBIC9ToEpMyD-NdTU4hkvKyulVLGBvSdiQFf5b-qhJJpfeliA6SE8P809D1nRy5IJEwMQaR5IyrnQHQ1j0TPCzAXv506tHcF_aHu5Z269T10ldbA9MUWjvwSTBp1yEduXRmgWRk=s2048)

##### Figure 20: Quality control visualisation of the relief annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2CrAOQHtMLTRBU8ClcWn0JhsvCZ-q3uZMR24GPaN20XtpYdfDvDLs_SuqLn_g24uD_x2rAqUooR3NU1ysR5XgfNNjfmXx-64F9MUaOrvdHsGDrRM6FlCrpun47tymQPNUPU6BZAGWJlspjHsM2X3kc9_OOYA-0uiuUTr-g=s2048)

##### Figure 21: Quality control spatial visualisation of broad benthic classes annotated. 

## Examples of publications that have used this or earlier versions of this SOP

1.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797584471201157&usg=AOvVaw0q2nYMY33uh5piILNqzOaU)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797584471201204&usg=AOvVaw1NAmtqInjNA47vkJPW7vw5)[ Distribution,
abundance, diversity and habitat associations of fishes across a
bioregion experiencing rapid coastal
development.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797584471201250&usg=AOvVaw2yWnavaUSWbn9K0NpSo3RH)
[Estuarine, Coastal and Shelf
Science](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797584471201289&usg=AOvVaw30KmMMrZLurCPjfWt3-kYj)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797584471201324&usg=AOvVaw0Zdokkn815Q6sZiAn4DWjG)[178](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797584471201358&usg=AOvVaw1g0g28-KEPKPbzyCCjThVU)[,
36–47
(2016).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1797584471201395&usg=AOvVaw37XyfTb3T703sQPE1vOEgA)

2.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797584471201471&usg=AOvVaw1LcR85mMLirFLRr6YcsVcZ)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797584471201506&usg=AOvVaw21JxqttovZ_kgYeLEVD1Tx)[ Using
industry ROV videos to assess fish associations with subsea
pipelines.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797584471201546&usg=AOvVaw1m-COX0RxB_KwReumdU-Of)
[Cont. Shelf
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797584471201582&usg=AOvVaw3KTBN_9jbXdwJI69i2b6ZR)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797584471201617&usg=AOvVaw0LMCUp4NsFJJXdSQDBhzUq)[141](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797584471201651&usg=AOvVaw2Y6oGIwx4hUG3ullVhxGEG)[,
76–97
(2017).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1797584471201688&usg=AOvVaw0Blsg5QfjgQg37LXBGGdjD)

3.        [Bond, T., Partridge, J. C., Taylor, M. D., Cooper, T. F. &
McLean, D. L. The influence of depth and a subsea pipeline on fish
assemblages and commercially fished
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797584471201768&usg=AOvVaw2w-BKyS6D1UWlPXhnMH5Lj)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797584471201803&usg=AOvVaw3PxKvewe1Bs-W-Mlh0yTHA)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797584471201839&usg=AOvVaw0IF_z5k-Yed-91xmp-uGKN)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797584471201873&usg=AOvVaw36VFHNSIZFiPj7L9C1NOv_)[,
e0207703
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1797584471201910&usg=AOvVaw38Z9EguOAvH2l-OBK0AN0o)

4.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797584471201980&usg=AOvVaw3OFzNZDmUaOUdhYHokYUOB)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797584471202016&usg=AOvVaw1DYM9seiv8lNio0cyB4CUw)[ Fish
associated with a subsea pipeline and adjacent seafloor of the North
West Shelf of Western
Australia.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797584471202064&usg=AOvVaw2A4S4XfRiTHjUX2XoqE0d9)
[Mar. Environ.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797584471202102&usg=AOvVaw3t4i9NTeTIeKSXTcM0_Vua)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797584471202137&usg=AOvVaw1aPgU-2f_qBm94Qlp5hsZl)[10.1016/j.marenvres.2018.08.003](https://www.google.com/url?q=http://dx.doi.org/10.1016/j.marenvres.2018.08.003&sa=D&source=editors&ust=1797584471202178&usg=AOvVaw0fAYZ5nUCfsIve8OetN54g)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1797584471202213&usg=AOvVaw31it4RTEDgx9Mvde65HWPW)

5.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797584471202284&usg=AOvVaw2tlU5i0IuYZU0oWjSnMpek)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797584471202319&usg=AOvVaw0wnFC-lnDnlT4cWQYdjdki)[ Diel
shifts and habitat associations of fish assemblages on a subsea
pipeline.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797584471202359&usg=AOvVaw0TLWQ3Bt0LHX0hpx8TLqYG)
[Fish.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797584471202394&usg=AOvVaw3ZwpFYyN2NiRH77FICtO9g)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797584471202428&usg=AOvVaw0XdmNTCV8LM-NFdZ7fTsLr)[206](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797584471202461&usg=AOvVaw3zZMZb5KMxzkm97t-aIa6P)[,
220–234
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1797584471202498&usg=AOvVaw0LPTZebDWJsdz72V3rCH8O)

6.        [Lester,
E.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797584471202569&usg=AOvVaw0WwvzcGOOeEyQzqZHqSYx0)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797584471202607&usg=AOvVaw0FwQXLkPNbid4gskLa7p08)[ Drivers
of variation in occurrence, abundance, and behaviour of sharks on coral
reefs.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797584471202648&usg=AOvVaw1K1sYKmXfeo4qhzowWbhst)
[Sci.
Rep.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797584471202698&usg=AOvVaw2aj5trUsDs_BobjJcetolE)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797584471202734&usg=AOvVaw2gnJLCI4OnvKDZfpRnnIbA)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797584471202775&usg=AOvVaw2EuI0cVFlTgyNZr3u6MXZM)[,
728
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1797584471202812&usg=AOvVaw0sUD7eBSKECe_j_QBv_NVg)

7.        [Lester, E.
K.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797584471202883&usg=AOvVaw1rsEVTZJ6Mt6V111d8HWCF)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797584471202935&usg=AOvVaw0ERwRORsBKOTnLL3I35W_a)[ Relative
influence of predators, competitors and seascape heterogeneity on
behaviour and abundance of coral reef
mesopredators.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797584471202981&usg=AOvVaw06RuS9UhL8we_Aze9efEdd)
[Oikos](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797584471203016&usg=AOvVaw0NDWWatyeKbqpc5H0ofLIM)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797584471203057&usg=AOvVaw1pTx3J6cncK5o2nFn7RH1B)[130](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797584471203092&usg=AOvVaw2TiNN7OhVa7ZNpDzD1yo3D)[,
2239–2249
(2021).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1797584471203129&usg=AOvVaw3-LGqF6IE6NBTicmhjRbd5)

8.        [Rolim, F.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797584471203202&usg=AOvVaw2p7VB_oqQjcZGInFZaEdWb)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797584471203238&usg=AOvVaw1j3emqptkwFpXS-qVURfNh)[ Network
of small no-take marine reserves reveals greater abundance and body size
of fisheries target
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797584471203278&usg=AOvVaw3rwIT760eE98P3-S3_ii_-)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797584471203314&usg=AOvVaw2xIOrB0jdL3LheKmcnRIGP)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797584471203349&usg=AOvVaw3tBQQX5eYabRlDZ4L_i9jo)[14](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797584471203383&usg=AOvVaw2UwbgiYNhT9f1mXlC2Ophk)[,
e0204970
(2019).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1797584471203419&usg=AOvVaw0hfc-hNh_wMTCSFwhoar4S)

9.        [Rolim, F. A., Rodrigues, P. F. C. & Gadig, O. B. F. Baited
videos to assess semi-aquatic mammals: occurrence of the neotropical
otter Lontra longicaudis (Carnivora: Mustelidae) in a marine coastal
island in São Paulo, Southeast
Brazil.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797584471203516&usg=AOvVaw160fO8-_14QGArlQ1vvz8E)
[Mar.
Biodivers.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797584471203553&usg=AOvVaw3a_Rzzp3K6Jb4TOdlCvcLg)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797584471203589&usg=AOvVaw2-FHUrRM0gFODXeBwf4BY0)[10.1007/s12526-018-0868-7](https://www.google.com/url?q=http://dx.doi.org/10.1007/s12526-018-0868-7&sa=D&source=editors&ust=1797584471203629&usg=AOvVaw1_8L4WzaPzbFuncXlv02xZ)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1797584471203665&usg=AOvVaw2Oa0PROe90m10FRxI6ynP3)

10.        [Haberstroh, A. J., McLean, D., Holmes, T. H. & Langlois, T.
Baited video, but not diver video, detects a greater contrast in the
abundance of two legal-size target species between no-take and fished
zones.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797584471203752&usg=AOvVaw0N-osSjli5Hf_c48RNHl_7)
[Mar.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797584471203789&usg=AOvVaw3aJxAWUQ2IG68klVMC48IO)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797584471203840&usg=AOvVaw205wBKaPVLTDTe5lrRmO9S)[169](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797584471203877&usg=AOvVaw1sSU10iKHY7VW7herWXG44)[,
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1797584471203912&usg=AOvVaw01DBdHVJhIJafC5s1jBOuE)

11.        [Piggott, C. V. H., Depczynski, M., Gagliano, M. & Langlois,
T. J. Remote video methods for studying juvenile fish populations in
challenging
environments.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797584471203994&usg=AOvVaw3qNXcErBwAD1T02eczCxNK)
[J. Exp. Mar. Bio.
Ecol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797584471204038&usg=AOvVaw1I9eRASTrRccVWLN_6L8Mp)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797584471204074&usg=AOvVaw3dgzHvymfPqr2x5hXsw5QD)[532](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797584471204109&usg=AOvVaw14XMImRv4T0Nkv-Iy3HLbo)[,
151454
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1797584471204145&usg=AOvVaw0UZH1iI4dyaKA0Ndt7BZ-K)

12.        [MacNeil, M.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797584471204266&usg=AOvVaw2Z2JDjBLMUtzbrJ1nsJkcB)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797584471204308&usg=AOvVaw3leTq2PGVB7nlPnGGbe-c1)[ Global
status and conservation potential of reef
sharks.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797584471204353&usg=AOvVaw2fSRYX4WSZKMeKBWmnwOEn)
[Nature](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797584471204390&usg=AOvVaw34aibbycKCvsr98YGDAtci)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797584471204428&usg=AOvVaw2hrRiEaaxpydmY4tufRCf2)[583](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797584471204463&usg=AOvVaw015Z0GR4cAFTCa_BZ3OCMz)[,
801–806
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1797584471204500&usg=AOvVaw1geguF0dDsqhr_AO1eeH6L)

13.        [Goetze, J.
S.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797584471204578&usg=AOvVaw2nz9rRPEioPBxwdFOrATpi)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797584471204616&usg=AOvVaw0nuwKFNd2tCbubWSnPUbaa)[ Drivers
of reef shark abundance and biomass in the Solomon
Islands.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797584471204657&usg=AOvVaw1W1h9bsJe2ju3UI_MtJCGD)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797584471204693&usg=AOvVaw18uyN-wBV9vOcLYycVyOGH)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797584471204728&usg=AOvVaw04SmH6Cpt-nzbJHXEz-yyc)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797584471204764&usg=AOvVaw1-5SjoeN2xU0mW4Wp_mD3C)[,
e0200960
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1797584471204802&usg=AOvVaw2t6DwKVJtgXjGmrNKTSH6g)

14.        [Wilson, S. K., Graham, N. A. J., Pratchett, M. S., Jones, G.
P. & Polunin, N. V. C. Multiple disturbances and the global degradation
of coral reefs: are reef fishes at risk or
resilient?](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797584471204887&usg=AOvVaw1WEmFVKioyie8svuZQCeO2)
[Glob. Chang.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797584471204924&usg=AOvVaw1459kDStg2k-3Q2D5FI2NI)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797584471204959&usg=AOvVaw258Nj2_mMLKdwiRRlRJXQP)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797584471204993&usg=AOvVaw2CJKJ3rG2ZNrroPTNH69SS)[,
2220–2234
(2006).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1797584471205054&usg=AOvVaw0amWYi7jCZrcTk4wi0iRd7)
