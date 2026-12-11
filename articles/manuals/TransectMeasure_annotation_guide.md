# TransectMeasure Annotation Guide

[ Download PDF
Version](https://docs.google.com/document/d/1c0lo-wQbJqHk0GPm824wP3o2zVROBeT_G25M46eV6js/export?format=pdf)

![](https://docs.google.com/docs-images-rt/AIpPl2BnvhipNtntf6O-_WZ-2hDUWvv394zONMC0-iwOdhWKDv6MjRbvd0NhUujsr5J5u_F5R9YhrhKLGJax_MZv3Y90DuYlWvZL5ld8UNTaDKOeAnP7aRRHnY-F9Qw_iJYPZrHmmtWPrKeLvCBjMqQxy17GoMNpSnd4P4bITho=s2048) 
     
![](https://docs.google.com/docs-images-rt/AIpPl2DGtzzsKcLl_lGXp1Wl8dzr-sYDLuNQN4X60hd8iZnRj8EObJTS2BvKfB8eG6p2y-ahuycDPc4a1r37bRtryciKT6G82nZK3w_UR4vu9kYizAgo0_RUoFj7719DiTVl9i8EKg15NEJwkUzjIJ9Y746sWR1QJBVNgmkkIE8=s2048) 
 
 ![](https://docs.google.com/docs-images-rt/AIpPl2Cy8L8zIwwfpOao8JVJxx704g_HM6AsKxm8wbaHv3aCrw05P5tLj7wL97W7cW6dF4N-dVfJ3GblAm1K8UPmgvt6U1XzY9sVkBAO_xYpDIc2JSK5dIJnlbDukNRSb2xDkSV9QGiNTyUKGXHZ3dQVSEuItnelVJC6PqTmo-U=s2048)

Annotation guide: benthic composition and relief for horizontally facing
imagery

Updated: July 2024

![](https://docs.google.com/docs-images-rt/AIpPl2AKTv3Fncky4NbGpyHfCCfTLbfDhSO7m8J1v6AxlcaSq00h29W6BxU5SOPoKgBmyOebsJ0G-chISqoc_QsyKi1zzx7Tw41moY5oG0A5mF35zWvpcVreboPTPZqpHR4LvkvGX599MjI-0xJeVkxTgRsciS39UX-J4-5s7gI=s2048)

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1796971585761759&usg=AOvVaw2f9OnKmTu9Q65iILxeWNWw))
and benthic complexity (Polunin and Roberts 1993).

The annotation approach is rapid and produces point annotation-level
benthic composition and mean and standard deviation estimates of
complexity, which enable flexible modelling of benthic class occurrence
and fish-habitat relationships. A set of scripts to ensure quality
assurance and quality control are also provided.

### Brief explanation of the methodology

1.  Classifying the benthos composition

Our recommended approach to characterise benthic composition utilises
[TransectMeasure](https://www.google.com/url?q=https://www.seagis.com.au/transect.html&sa=D&source=editors&ust=1796971585762419&usg=AOvVaw3HSxOgdShphlGrE8JGnlxc),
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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1796971585762665&usg=AOvVaw1lOs56d2U7Wo9N_bJTJ198)).
 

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
scheme](https://www.google.com/url?q=https://github.com/catami/catami.github.com/blob/master/catami-docs/CATAMI%2520class_PDFGuide_V4_20141218.pdf&sa=D&source=editors&ust=1796971585763320&usg=AOvVaw0zBPgu5y6YFb8cpXuiVnEJ),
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

![](https://docs.google.com/docs-images-rt/AIpPl2Cbv3Tc0hkXPot388N6WdLprRpmZ-C7yHTBXmxcmTvZOcjy8qZPFVAq4bbbqM8VPS1vQ0X3urqdOl-coPkDJdV9k0y-S-05Kg479GZNTou2GsRhyGFrZyAiw-WCKBUX0u4tG_JJl0rHsxoS413i0xOBXHooNB5lwYY=s2048)

##### Figure 1: TransectMeasure initial opening screen. 

- To start an analysis for a new set of images: Go to “Measurement” \>
  “New measurement file” ([Fig. 2](#h.xxy7mnve9pur)).

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2AzVLQSOnSdFkAGTjx4ggh7ZosQHd8zh-5Y-F89ofpjdhsEKx2uHZr54N88AQDnGG6PFb2y_uRPfgmG59aBXNONPh0ylLv0LVya6GbE6GFcGHGkIYCx1PP3JNVRKM0PwF7z9KgGNEjPogTRlh85bKALvyzLqYCLqyix_g=s2048 "image_tooltip")

##### Figure 2: Creating a new measurement file in TransectMeasure.

- Locate the folder where your images have been stored: Go to “Picture”
  \> “Set picture directory ...” ([Fig. 3](#h.5braz3xbt2)).

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2BuzJp4x3E0tnrK0Yk-pl_PBnsM31TFXXZkpx25ICtSe1_SlwjVrz0ZyX7bDNJQ64sLRme7iJddeItn1B-mcHe1LZ8vJtVmHgvdgRoI8lmuNW-4XY7P5RPx2481dPcY5UcOCGer124tesfecdSUEspjnk3iXC2WEOM=s2048 "image_tooltip")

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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1796971585765110&usg=AOvVaw0a7X_y1jwBFGFfKxkt60lW) -
  ‘Schema downloads - benthic-habitat-annotation…’. See [Levels in
  annotation schema](#h.cf5m2n6emqar) for more information about
  choosing a schema.

![](https://docs.google.com/docs-images-rt/AIpPl2AU0zJSbpSWd4LyZHWIQdltwg1ZMB6nCW6UceMS6yRUq71Igx5LF0HH7W4kWqZkfHP8HqsmCy9iM4Jh92sPqhdQK0giWEB-1tIBkYUsUbHjsPQftM8xgvuTVmw5yEsS0tt852zpa2g66BjqCGcrfqzFtGljuY-A9yQ=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2CtwTdk6htOGFRFp-8ctCvh-42PnAxZnbfZaiMXQqM6rw9Sb2xqqF6mCG-kl3gsTT_3RsQ7PeM6zEKBLt-pXPdyvryNzUmuWUlAXvgyRKmSGmX1JNo52BYRn9c4ASLygJfr1yYLOwBr4QAvexXdA08Zat-Hf-ph4AHERWk=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2CGPhjPCHOoLhNtH3m2U4ZNsF_aCp4gOc_f_MFDCaoXtCTaXiKRhFLm1iu2TwwL-3VgXBDHxmBDhrPVpDJYmOuQe_4aKO6JEeY2zNhnicpy4m8MvUrGLY-W-whJAcq5Ps1Oiz8A88d95FNgtIRHGpEdEgkJl2zx58TbW14=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2D3CeTvOWeNs9tvIWBCRV5qtFBPcXEPbkORrAaHEQXUt5CbgsfZSJCwCid36FwJMz_5ySn6TIs24XSCsI4w0owCw0eNBAAozQ39FGpcz4yJEQEEVDsaUrYs9ht2d3722vYnRLn_oSsv7-E1RVJq36asOH5owP6GrJfYSEE=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2Bd3WAnJK7Drx-t0__NmrrJ18sQC8dj6YPDfXYfCHckr1b3uz6ziq5u3ebyuFgEFTcUWbKZbRCJMJ4JE8eIzOUGaKMTuEso2WDqfReVunz9ZWHT18ykgmksKu9-z_IDfyo2ByFjv7y9wajsX1A7moN8L49dLJQd4tEK=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2Dz4311s473et7nysi9lE_UJq3I-2hkx5AjUIi3KfyjggJR-aqpiCU7RzxzsXGFYI96PwxpzwcBSeQFlf8cyKXALlff24D66Xm-3En_SWYh5NjKkwGMiYfWNBEC-JlzfE7SJw22APpjHuFm1wtLRvwuc6EKpcjjOq_SuYY=s2048)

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

![](https://docs.google.com/docs-images-rt/AIpPl2AjIvAn5saf-z0--nDlw1Nz3uWutNl7dDM98JZaf-OeWeD-RCSGNCo6uXYJAxBBynS4qy2yuK0JhjiHCaHnow_Vl2jMuG0gUAmSQQNSeWXnTdyBVL2GVVA9OLqHZNzeEPbh-n2wgB6rLkmgbjhtzM9MRsvnDRkhFTH2=s2048)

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
[CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1796971585772727&usg=AOvVaw1-27Xhckj1QwcYhos-7QDI) -
‘Schema downloads’. 

[Here](https://www.google.com/url?q=https://docs.google.com/presentation/d/17UJJwhTpNy2hRC4jBb_Hz24ppvlwIHj1dMp-URR7bc8/edit?usp%3Dsharing&sa=D&source=editors&ust=1796971585772974&usg=AOvVaw1XVpiEEiV7F_GYSBy0rheD) are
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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1796971585773558&usg=AOvVaw0VLXiXXqVzvM8yXd_ZZW_z) -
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
  [CheckEM](https://www.google.com/url?q=https://marine-ecology.shinyapps.io/CheckEM/&sa=D&source=editors&ust=1796971585774632&usg=AOvVaw3P80_Lj-SwwM-TBdSssOCm) -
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

##### ![](https://docs.google.com/docs-images-rt/AIpPl2BLYfenKr5lh15VIDf_zs7ickM033dV8sBr-7fEwXjWJzrJKG8iMX7VwQu78JXMKhj5h5l2nUZeCd_NvSdNm9jT-DcthMzgpve2PIIzjVGm7pKqwq63RRGTTu3A1LhVEEoS2_Duo0f1C1P6RbF-gs_zZYNFKJam-cwI8j4=s2048)Figure 15: Example of a panoramic drop camera composite image annotated for relief.

### 5. Exporting from TransectMeasure

##### 

- To include frame information fields in the data output: “Program” \>
  “Current settings” \> “Include frame information fields in text
  reports” = “True” . You will only need to do this once per computer.

![](https://docs.google.com/docs-images-rt/AIpPl2DVFuYA3wI-RoXNWBjwg9Rk5ZVm1UUHg725AiBzjPwO43-MKqnjbJSCSZ5XEsu97pXjGB1LDjS-VeUVrwkbQZfy1_yaM4kUxf2TlkcQ5fMGcJpcDQIdVpX5PBS1wgTWmf23tcZw3iCeFyOOdtQni6cGJtba2CfyvcTWCl8=s2048)

##### Figure 17: Changing current settings to include frame information fields in text reports.

- To export text file summaries of annotation data: “Program” \> “Batch
  text file output ...” (Fig. 18)

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2Czea3SYdzE-EsS6PSn0XELUr6rtUq7cBJQrq7_XEnFI1j4DyCtAHSdBv6ki4UpHIVxJcL9hBXJ4RLhjylYu0WqvWzX0yceMEtw-alClnmlUT_9MDfABGkx_cdhFABQjvQaRax1DgabEvcV7oJsG76LCMLwZQUXv0b-bA=s2048 "image_tooltip")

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

![alt_text](https://docs.google.com/docs-images-rt/AIpPl2AedKs0zYN_ZIhD2wl87KFdOxLBe01WmtCuqobdquTzknAZk2kLrbw1eaHwt2Qh0r-wNOddx2FaDOhaGDz_nq_e45lrL61yudhLfHsw-v5Y0VNHIRZr_fzH-b_vYa4c7MvK-c8dHFml9bpBxpTrBDtjjfmUbo6c_A0=s2048 "image_tooltip")

##### Figure 19: Input and output file directory options for batch text file outputs in TransectMeasure.

## Annotation summary and quality control

All corrections should be made within the original annotation files to
ensure data consistency over time. We recommend the following approaches
to ensure quality control:

- Check that all annotation points have been assigned values (see R
  scripts included in the GitHub repository -
  ‘[forward-facing-benthic-composition-annotation](https://www.google.com/url?q=https://github.com/UWA-Marine-Ecology-Group-projects/forward-facing-benthic-composition-annotation&sa=D&source=editors&ust=1796971585778924&usg=AOvVaw2CDLQAOuCaWs4S_N4oX0Xu)’).
- Check that the image names match the metadata sample names.
- Check all successful deployments have benthic composition data.
- Visually assess data for trends, outliers and potential errors (Figs
  19-20).
- Spatially visualise the data for patterns in the distribution of key
  benthic classes (Fig. 21).

![](https://docs.google.com/docs-images-rt/AIpPl2CYPBGw7rur38vMZmKdEzbOyp5HzYH0U1cvF9mv1Om3cbGGrdg4j0RYaTDt6h0rhPmewJyFm9TvxG_5A0gHK-03wbAt5-nglT6upHaZ0RFL9yCgDz-SO8mfpqy1sOb4Ndrr52Bj3d5UIqK7abWdzFy3nBYbA5dyiXx4PCk=s2048)

##### Figure 19: Quality control visualisation of the benthic annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2Bp5O_beaZHMBwFnIPYcSq0bbq0SN1bWJWqbOApCFOKRi6ZOon1lT1pcgJfN1msSLcl_MNIZq-A5FdGFxnAuMb-6_yXIZ_AqnmS0d1eqaOqtMoKRsmFXRHN4QotOoer3qBsTduJqk0LPwrN6kyBK5MXcaU-UiUTU5we0pw=s2048)

##### Figure 20: Quality control visualisation of the relief annotations. 

![](https://docs.google.com/docs-images-rt/AIpPl2CTJAyww5fTtOj_OqKrLx6Zd1rkMvc6Z31qzSKn1wbugXOU418rKnPYng-uW10IemaIMP7sFolLa5IIg0gJEoEa_gBAvjK9238ee6iprEqk0fczVT8GWplqygRFn72qMBc9J39WhEhB6wGFbaZHPOZQJz8FrZkUR419C2Q=s2048)

##### Figure 21: Quality control spatial visualisation of broad benthic classes annotated. 

## Examples of publications that have used this or earlier versions of this SOP

1.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1796971585780662&usg=AOvVaw0zLcSeylZtjL6D5Ztt9s7b)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1796971585780779&usg=AOvVaw15iS5l-ACveFxMG-HXgbSy)[ Distribution,
abundance, diversity and habitat associations of fishes across a
bioregion experiencing rapid coastal
development.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1796971585780894&usg=AOvVaw2uSVZ2hXmvZBrEIMxyexSV)
[Estuarine, Coastal and Shelf
Science](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1796971585780990&usg=AOvVaw2odDboWpfjZYlZJZobx5ua)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1796971585781077&usg=AOvVaw3_YMU1PBQAxhwWfDjugIdx)[178](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1796971585781164&usg=AOvVaw2Vrkm6W3n3CozRs4jDsbuC)[,
36–47
(2016).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/4g9p&sa=D&source=editors&ust=1796971585781262&usg=AOvVaw0tGDMi0bOxdqQ0Ths99_YY)

2.        [McLean, D.
L.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1796971585781476&usg=AOvVaw1jru3vSm7m_x8sC6PD3c1x)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1796971585781584&usg=AOvVaw0wZY_iTGyFt-CPfhAyIsgm)[ Using
industry ROV videos to assess fish associations with subsea
pipelines.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1796971585781722&usg=AOvVaw31NnMkY4wEerzWMlY-eOIc)
[Cont. Shelf
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1796971585781824&usg=AOvVaw2g9Hi_tyOrIzw2xqHqgeqR)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1796971585781935&usg=AOvVaw1F56EyAax6bihp7O6pa5VY)[141](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1796971585782025&usg=AOvVaw1VWiR8wwL6LntbJS7_IdZv)[,
76–97
(2017).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/UzhQ&sa=D&source=editors&ust=1796971585782116&usg=AOvVaw1FkEhXho-2OQ5GxJe1Rwlp)

3.        [Bond, T., Partridge, J. C., Taylor, M. D., Cooper, T. F. &
McLean, D. L. The influence of depth and a subsea pipeline on fish
assemblages and commercially fished
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1796971585782374&usg=AOvVaw2cMS0yP0gHFYmkInE0kwL3)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1796971585782482&usg=AOvVaw2gyf4YWGjuZfzvuOBviCJO)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1796971585782582&usg=AOvVaw3PgtLYl4C_XUn4l80vcReb)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1796971585782705&usg=AOvVaw1X4BR8rJw22jYDtKX629yo)[,
e0207703
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/whHg&sa=D&source=editors&ust=1796971585782797&usg=AOvVaw00HALpSKZ9v6_gA-jJx004)

4.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1796971585783024&usg=AOvVaw1KK-lvYcLNB8hCj4rWLXMC)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1796971585783117&usg=AOvVaw0__7oOmOGnRjM3KjftImEn)[ Fish
associated with a subsea pipeline and adjacent seafloor of the North
West Shelf of Western
Australia.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1796971585783239&usg=AOvVaw3wG7IdLuPJpsf3uttRYYqa)
[Mar. Environ.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1796971585783328&usg=AOvVaw0eRGihrQLGYepmVHaw4fcC)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1796971585783412&usg=AOvVaw1yP8p7eHZR_-wBF00fgdws)[10.1016/j.marenvres.2018.08.003](https://www.google.com/url?q=http://dx.doi.org/10.1016/j.marenvres.2018.08.003&sa=D&source=editors&ust=1796971585783520&usg=AOvVaw1sR8fNkzS9zhbOfdR8DJ4P)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/moP5&sa=D&source=editors&ust=1796971585783605&usg=AOvVaw2cd22h6hn1bA2Gn3POMDnF)

5.        [Bond,
T.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1796971585783799&usg=AOvVaw2DJz_IEKvZF__WDAs50j-Y)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1796971585783889&usg=AOvVaw1AhBJURB0x_tglABD2qj53)[ Diel
shifts and habitat associations of fish assemblages on a subsea
pipeline.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1796971585783984&usg=AOvVaw1T62Y-3_n9GR4W5zacmHo4)
[Fish.
Res.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1796971585784081&usg=AOvVaw2XwPK1TESsLWfQMBd3y46K)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1796971585784182&usg=AOvVaw1W_oY_CgFsgTpbhUN6t75U)[206](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1796971585784273&usg=AOvVaw1J4RIpzwlt9bpquEg_yKeW)[,
220–234
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/bRFC&sa=D&source=editors&ust=1796971585784360&usg=AOvVaw2esXt47F9DvkLs4veL61Xa)

6.        [Lester,
E.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1796971585784544&usg=AOvVaw1JFuVERlxuA53vXYVDTOkj)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1796971585784632&usg=AOvVaw3ZfxJGUr0CORLbWN71BGUD)[ Drivers
of variation in occurrence, abundance, and behaviour of sharks on coral
reefs.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1796971585784730&usg=AOvVaw0YBs9JYTJub2sCl4ZpI8ui)
[Sci.
Rep.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1796971585784814&usg=AOvVaw0efCuj3g0ayojgO6afUHou)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1796971585784896&usg=AOvVaw2PeHHbOut401Xfj1SlVYIW)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1796971585784978&usg=AOvVaw2LgYUeWP48yRREvUdV4w83)[,
728
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/70U7&sa=D&source=editors&ust=1796971585785065&usg=AOvVaw34KsgBnuzSLA0DInisFyXu)

7.        [Lester, E.
K.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1796971585785262&usg=AOvVaw0EQRDmBvWf0_DGUgPf14Qy)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1796971585785354&usg=AOvVaw0QzIDzN93onEf8y7iRLeQy)[ Relative
influence of predators, competitors and seascape heterogeneity on
behaviour and abundance of coral reef
mesopredators.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1796971585785454&usg=AOvVaw3KWltDPfqrHJBD27LN9QZ7)
[Oikos](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1796971585785540&usg=AOvVaw0utsMm3KowwNbPHuic2N5n)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1796971585785627&usg=AOvVaw3V8qeSRasV0Rm5NkyBIcOk)[130](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1796971585785732&usg=AOvVaw0_U3on_sbjbmoifHA8BD01)[,
2239–2249
(2021).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/ZVgq&sa=D&source=editors&ust=1796971585785825&usg=AOvVaw2w488APeCKR4IRgGFOZtPm)

8.        [Rolim, F.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1796971585786009&usg=AOvVaw1z5_17xVpjHINuftfSW8JU)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1796971585786096&usg=AOvVaw0fmezgxV7UnPJmGIMQX2Wg)[ Network
of small no-take marine reserves reveals greater abundance and body size
of fisheries target
species.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1796971585786231&usg=AOvVaw3ngy5uRcSzA_wnG-KctBPI)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1796971585786325&usg=AOvVaw1ZyAflSH5rwZ67dgLBwSiG)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1796971585786421&usg=AOvVaw2CP0AyY1X6XxwqS651YCnq)[14](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1796971585786507&usg=AOvVaw1aCbQpSBDqrxHm22XZGBAo)[,
e0204970
(2019).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/1H8t&sa=D&source=editors&ust=1796971585786652&usg=AOvVaw0vZQpmr5BUnZ3IXM7pJnOZ)

9.        [Rolim, F. A., Rodrigues, P. F. C. & Gadig, O. B. F. Baited
videos to assess semi-aquatic mammals: occurrence of the neotropical
otter Lontra longicaudis (Carnivora: Mustelidae) in a marine coastal
island in São Paulo, Southeast
Brazil.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1796971585786872&usg=AOvVaw34GCf4rby0HNTz8NqKu1uZ)
[Mar.
Biodivers.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1796971585786965&usg=AOvVaw3HiVc8gG96-PcO6B4VHQ-7)[ (2018)
doi:](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1796971585787052&usg=AOvVaw3xfi5wroz0-jSOsQDCFTN1)[10.1007/s12526-018-0868-7](https://www.google.com/url?q=http://dx.doi.org/10.1007/s12526-018-0868-7&sa=D&source=editors&ust=1796971585787150&usg=AOvVaw3GLvQdNjyYYtVx1_N0tzh-)[.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/pPIR&sa=D&source=editors&ust=1796971585787243&usg=AOvVaw368GvfAmAJuJrtQQPVDXIR)

10.        [Haberstroh, A. J., McLean, D., Holmes, T. H. & Langlois, T.
Baited video, but not diver video, detects a greater contrast in the
abundance of two legal-size target species between no-take and fished
zones.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1796971585787486&usg=AOvVaw21QC08VA4uKmcQd0hVR8Dq)
[Mar.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1796971585787583&usg=AOvVaw075VNqQiZSzE1lRVqiGm7n)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1796971585787674&usg=AOvVaw023znAlPpxVUZfd1OZVSfG)[169](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1796971585787766&usg=AOvVaw2bcdkqRswGP4EuGsNopu99)[,
(2022).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/cHif&sa=D&source=editors&ust=1796971585787864&usg=AOvVaw2-AOAVcto-7PQTVcxFVQgU)

11.        [Piggott, C. V. H., Depczynski, M., Gagliano, M. & Langlois,
T. J. Remote video methods for studying juvenile fish populations in
challenging
environments.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1796971585788075&usg=AOvVaw2mPnNbvyAkEkufqIYx9caE)
[J. Exp. Mar. Bio.
Ecol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1796971585788157&usg=AOvVaw1bcjdAKeo9Siz9iEdbJZEc)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1796971585788263&usg=AOvVaw1RfZYoYBymUiLXNzicYL-a)[532](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1796971585788359&usg=AOvVaw3kf3c5l2457SdUn5YjUlaH)[,
151454
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/LrAF&sa=D&source=editors&ust=1796971585788451&usg=AOvVaw2DRYTcWJ49FvoP6q5Cb5pC)

12.        [MacNeil, M.
A.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1796971585788648&usg=AOvVaw3Svhce5Bqzf_qH-sjHJsfd)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1796971585788775&usg=AOvVaw1QObF_gxFvrXUO5somgjGQ)[ Global
status and conservation potential of reef
sharks.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1796971585788880&usg=AOvVaw0PjqTCt8onn9mO8IsLoK0p)
[Nature](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1796971585788984&usg=AOvVaw0azDDPncKyFpIxjppkLzHd)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1796971585789069&usg=AOvVaw3VFNCUrBpRZLRxG-Xe-eAu)[583](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1796971585789145&usg=AOvVaw0mcWJY8bUoQ2N-SsEnyPcA)[,
801–806
(2020).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/uWWg&sa=D&source=editors&ust=1796971585789249&usg=AOvVaw0Glwq28rjApyjX7X7W6Svh)

13.        [Goetze, J.
S.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1796971585789476&usg=AOvVaw2uI731PQXsdQxUXCijfdGA)
[et
al.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1796971585789588&usg=AOvVaw2GDTdOnulI26QmcccjUIgf)[ Drivers
of reef shark abundance and biomass in the Solomon
Islands.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1796971585789691&usg=AOvVaw3zWMHzezEPb9QbdAMuOSLP)
[PLoS
One](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1796971585789783&usg=AOvVaw0LYy5rmxsWzjep7v6ocQZD)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1796971585789878&usg=AOvVaw3CL1yckeUDslFO8EsidVTn)[13](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1796971585789985&usg=AOvVaw2LAQ_MR947hem7mRUmIitQ)[,
e0200960
(2018).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/wTym&sa=D&source=editors&ust=1796971585790079&usg=AOvVaw0kg7IbUqnpJpA7vky4FGKR)

14.        [Wilson, S. K., Graham, N. A. J., Pratchett, M. S., Jones, G.
P. & Polunin, N. V. C. Multiple disturbances and the global degradation
of coral reefs: are reef fishes at risk or
resilient?](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1796971585790343&usg=AOvVaw0qSWpBy7Uw25bJ43STYtTF)
[Glob. Chang.
Biol.](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1796971585790455&usg=AOvVaw0sgsafJ0lLLhedcwlSuvp2)[ ](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1796971585790547&usg=AOvVaw0VX1Owkt-WZux6Rrbawac8)[12](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1796971585790637&usg=AOvVaw1POooVhQWpNFjr7dAtSyUf)[,
2220–2234
(2006).](https://www.google.com/url?q=http://paperpile.com/b/0wnItn/M1vE&sa=D&source=editors&ust=1796971585790734&usg=AOvVaw1qK0E5gqcZRdVP1h8zeNuG)
