QGIS map kit (categorical display rasters)
==========================================

These layers are for mapping in QGIS. Full analysis rasters remain in ../
(evt_aoi.tif, bps_aoi.tif, etc.). VDep is not included here.

Layers
------
  evt_map.tif / .qml     Top 10 EVT by area; all other classes = light grey Other
  bps_map.tif / .qml     Top 10 BpS by area; Other = light grey
  scls_map.tif / .qml    Top 10 succession classes by area; Other = light grey
  evc_map.tif / .qml     Cover binned (water / developed / ag / herb / shrub / tree cover classes)
  evh_map.tif / .qml     Height binned (water / developed / ag / herb / shrub / tree height classes)
  fbfm13_map.tif / .qml  Top 10 FBFM13 fuel models by area; Other = light grey
  fbfm40_map.tif / .qml  Top 10 FBFM40 fuel models by area; Other = light grey

Each *_map_classes.csv lists legend value, label, color, acres, and percent.

How to use
----------
1. Add the .tif to QGIS (EPSG:5070).
2. Layer Properties → Symbology → Style → Load Style… → choose the matching .qml
   (or keep the .qml beside the .tif with the same basename; QGIS often auto-loads it).
3. Renderer should be Paletted/Unique values with named legend entries.

Why binned EVC/EVH?
-------------------
Raw cover/height codes are 1% or 1 m steps (dozens–hundreds of values).
Bins keep legends readable while staying categorical.
