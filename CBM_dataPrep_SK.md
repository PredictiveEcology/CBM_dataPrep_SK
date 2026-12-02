---
title: "CBM_dataPrep_SK"
subtitle: "v.1.0.0.9000"
date: "Last updated: 2026-12-01"
output:
  html_document:
    keep_md: yes
editor_options:
  chunk_output_type: console
  markdown: 
    wrap: sentence
---

# CBM_dataPrep_SK

:::{.rmdimportant}
This documentation is a work in progress. Potential discrepancies and omissions may exist for the time being. If you find any, please contact us [here](https://github.com/PredictiveEcology/CBM_dataPrep_SK/issues).
:::

### Authors

- Céline Boisvenue <celine.boisvenue@nrcan-rncan.gc.ca> [aut, cre]
- Alex M Chubaty <achubaty@for-cast.ca> [ctb]
- Camille Giuliano <camsgiu@gmail.com> [ctb]
- Susan Murray <murray.e.susan@gmail.com> [ctb]

## Overview

[CBM_dataPrep_SK](https://github.com/PredictiveEcology/CBM_dataPrep_SK.git) processes study area-specific spatially explicit inputs for use in [CBM_vol2biomass](https://github.com/PredictiveEcology/CBM_vol2biomass.git) and [CBM_core](https://github.com/PredictiveEcology/CBM_core.git). [SpaDES](https://SpaDES.PredictiveEcology.org) was designed for spatially explicit modelling and provides a wide variety of tools to support it. [CBM_dataPrep_SK](https://github.com/PredictiveEcology/CBM_dataPrep_SK.git) makes use of these tools. This module's inputs are study area and scenario specific making [CBM_dataPrep_SK](https://github.com/PredictiveEcology/CBM_dataPrep_SK.git) the most idiosyncratic module of the [spadesCBM](https://github.com/PredictiveEcology/spadesCBM.git) [deck](https://predictiveecology.github.io/spadesCBM/lexicon.html), meaning that this is the module that will require users to adapt their available information for their study area. We use an example that simulates a scenario where remotely-sensed disturbances are simulated in the managed forests of Saskatchewan from 1985 to 2011, as described in @boisvenue2016 (scenario = time horizon + disturbances). We suggest that users wanting to run [spadesCBM](https://github.com/PredictiveEcology/spadesCBM.git) for their study-area modify this module, adapting their inputs to produce the outputs of [CBM_dataPrep_SK](https://github.com/PredictiveEcology/CBM_dataPrep_SK.git). The module would then become **CBM_dataPrep_NewStudyArea**.

## Inputs

<table class="table" style="color: black; margin-left: auto; margin-right: auto;">
<caption>List of module input objects and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Name </th>
   <th style="text-align:left;"> Class </th>
   <th style="text-align:left;"> Description </th>
   <th style="text-align:left;"> Source </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> masterRaster </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Raster template defining the study area. Default is a test area in the managed forests of SK. </td>
   <td style="text-align:left;">
<a href="NA">  </a>
</td>
  </tr>
  <tr>
   <td style="text-align:left;"> adminLocator </td>
   <td style="text-align:left;"> sourceID, sf, SpatRaster, or character </td>
   <td style="text-align:left;"> Canada administrative boundary name(s). Defaults to 'Saskatchewan'. </td>
   <td style="text-align:left;">
<a href="NA">  </a>
</td>
  </tr>
  <tr>
   <td style="text-align:left;"> ageLocator </td>
   <td style="text-align:left;"> sf or SpatRaster </td>
   <td style="text-align:left;"> Spatial data source of cohort ages. Default is the 2012 CASFRI inventory backtracked to 1985. </td>
   <td style="text-align:left;">
<a href="https://drive.google.com/file/d/1ip4VGdKjPhQjElxJjHkM_1BoVM2C_sXs"> link </a>
</td>
  </tr>
  <tr>
   <td style="text-align:left;"> ageDataYear </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> Year that the ages in `ageLocator` represent. </td>
   <td style="text-align:left;">
<a href="NA">  </a>
</td>
  </tr>
  <tr>
   <td style="text-align:left;"> spsLocator </td>
   <td style="text-align:left;"> sf or SpatRaster </td>
   <td style="text-align:left;"> Spatial data source of cohort species locations. </td>
   <td style="text-align:left;">
<a href="https://drive.google.com/file/d/1wQwL595kkxseq9CtDKLvHQgJ8JxS8x-L"> link </a>
</td>
  </tr>
  <tr>
   <td style="text-align:left;"> prodLocator </td>
   <td style="text-align:left;"> sf or SpatRaster </td>
   <td style="text-align:left;"> Spatial data source of productivity class locations. </td>
   <td style="text-align:left;">
<a href="https://drive.google.com/file/d/14JfZm4sIxxKT5pxaEBE0Sf2HH10dOe_c"> link </a>
</td>
  </tr>
  <tr>
   <td style="text-align:left;"> userGcMeta </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Growth curve metadata. </td>
   <td style="text-align:left;">
<a href="https://drive.google.com/file/d/1rnBRxkvUj7whrVJ8vr9-IpjNTUTdQl-F"> link </a>
</td>
  </tr>
  <tr>
   <td style="text-align:left;"> userGcM3 </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Growth curve volumes. </td>
   <td style="text-align:left;">
<a href="https://drive.google.com/file/d/1rnBRxkvUj7whrVJ8vr9-IpjNTUTdQl-F"> link </a>
</td>
  </tr>
  <tr>
   <td style="text-align:left;"> disturbanceRastersURL </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> The sourceURL is the Wulder and White disturbance rasters for SK covering 1984-2011. If this URL is provided by the user, the disturbances will be processed into a list of `disturbanceRasters` for CBM_dataPrep </td>
   <td style="text-align:left;">
<a href="https://drive.google.com/file/d/12YnuQYytjcBej0_kdodLchPg7z9LygCt"> link </a>
</td>
  </tr>
  <tr>
   <td style="text-align:left;"> disturbanceMeta </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> If the Wulder and White disturbance rasters are used, the metadata table describing their events is provided. </td>
   <td style="text-align:left;">
<a href="https://drive.google.com/file/d/12z25mHl7McRm1ee7V7dgtSHdLP8-QEZp"> link </a>
</td>
  </tr>
</tbody>
</table>

### Parameters

<table class="table" style="color: black; margin-left: auto; margin-right: auto;">
<caption>List of module parameters and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Name </th>
   <th style="text-align:left;"> Class </th>
   <th style="text-align:left;"> Default </th>
   <th style="text-align:left;"> Range </th>
   <th style="text-align:left;"> Description </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> parallel.cores </td>
   <td style="text-align:left;"> integer </td>
   <td style="text-align:left;">  </td>
   <td style="text-align:left;">  </td>
   <td style="text-align:left;"> Number of cores to use in parallel processing </td>
  </tr>
  <tr>
   <td style="text-align:left;"> parallel.tileSize </td>
   <td style="text-align:left;"> integer </td>
   <td style="text-align:left;"> 2500 </td>
   <td style="text-align:left;">  </td>
   <td style="text-align:left;"> Raster tile size when using parallel processing </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .useCache </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> .inputOb.... </td>
   <td style="text-align:left;">  </td>
   <td style="text-align:left;"> Cache module events </td>
  </tr>
</tbody>
</table>

## Module functioning

[CBM_dataPrep_SK](https://github.com/PredictiveEcology/CBM_dataPrep_SK.git) has a single event used to read in user-provided information or provide study area specific defaults. By default, it sets the administrative boundary name, reads in and prepares default disturbance rasters for SK (Wulder and white), sets the study area by creating `masterRaster`, and reads in any study area specific rasters. 

## Outputs

<table class="table" style="color: black; margin-left: auto; margin-right: auto;">
<caption>List of module output objects and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Name </th>
   <th style="text-align:left;"> Class </th>
   <th style="text-align:left;"> Description </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> masterRaster </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Default `masterRaster` if not provided elsewhere by user. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> adminLocator </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> Default `adminLocator` if not provided elsewhere by user. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ageLocator </td>
   <td style="text-align:left;"> SpatRaster or character </td>
   <td style="text-align:left;"> Default `ageLocator` if not provided elsewhere by user. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ageDataYear </td>
   <td style="text-align:left;"> integer </td>
   <td style="text-align:left;"> Data year of default `ageLocator` if not provided elsewhere by user. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ageBacktrackSplit </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> Default `ageBacktrackSplit` if not provided elsewhere by user. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> cohortLocators </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> List of cohort locators including `spsLocator` and `prodLocator`. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> curveID </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Default `curveID` if not provided elsewhere by user. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> userGcMeta </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Default `userGcMeta` if not provided elsewhere by user. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> userGcM3 </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Default `userGcM3` if not provided elsewhere by user. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> disturbanceRasters </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> The Wulder and White disturbance rasters if they are used. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> disturbanceMeta </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> The Wulder and White disturbance raster metadata if they are used. </td>
  </tr>
</tbody>
</table>

## Links to other modules

- [CBM_defaults](https://github.com/PredictiveEcology/CBM_defaults)
- [CBM_dataPrep](https://github.com/PredictiveEcology/CBM_dataPrep)
- [CBM_vol2biomass](https://github.com/PredictiveEcology/CBM_vol2biomass)
- [CBM_core](https://github.com/PredictiveEcology/CBM_core)
