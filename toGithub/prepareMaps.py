# Load libraries ----------------------------------------------------------
import os
import arcpy

# To open the project -----------------------------------------------------
root = r'D:\youtube\geografo\temporada 01\zoom_maps'
aprx = arcpy.mp.ArcGISProject('CURRENT')
lyot = aprx.listLayouts('Layout')[0]
main = lyot.listElements('MAPFRAME_ELEMENT', 'Map Frame')[0]
ttle = lyot.listElements('TEXT_ELEMENT', 'Text')[0]

maps = aprx.listMaps('Map')[0]
mpio = maps.listLayers('Municipios')[0]
dpto = maps.listLayers('Departamentos')[0]

dout = os.path.join(root, 'mapas')
os.makedirs(dout, exist_ok = True)

# Nombres para corregir y departamentos que llevan 'el' en el título ------
fixs = {'Bolivar': 'Bolívar', 'Quindio': 'Quindío', 'Bogotá, D.C.': 'Bogotá', 'Archipiélago de San Andrés': 'San Andrés'}
arts = ['08', '18', '19', '20', '27', '41', '47', '50', '63', '73', '76', '86', '91', '94', '95', '97', '99']

# Código, nombre y extensión de cada departamento -------------------------
dpts = {}
for cod, nme, shp in arcpy.da.SearchCursor(dpto, ['codigo', 'dpto', 'SHAPE@']):
    nme = nme.strip()
    dpts[cod] = [fixs.get(nme, nme), shp.extent]

# Function to zoom --------------------------------------------------------
def make_zoom(ext):

    ## Zona libre del marco, en mm (sin título, leyenda, macro, norte ni escala)
    x0, x1, y0, y1 = 5, 192, 37, 198

    ## Metros del terreno por cada mm de la hoja
    scl = max(ext.width / (x1 - x0), ext.height / (y1 - y0))

    ## El centro del departamento queda en el centro de la zona libre
    xmin = (ext.XMin + ext.XMax) / 2 - scl * (x0 + x1) / 2
    ymin = (ext.YMin + ext.YMax) / 2 - scl * (y0 + y1) / 2
    xmax = xmin + scl * main.elementWidth
    ymax = ymin + scl * main.elementHeight
    main.camera.setExtent(arcpy.Extent(xmin, ymin, xmax, ymax))

# Function to make the map ------------------------------------------------
def make_map(cod):

    nme, ext = dpts[cod]
    print('To make: ', nme)

    ## Filtro, título y zoom
    art = 'el ' if cod in arts else ''
    mpio.definitionQuery = f"codigo LIKE '{cod}%'"
    ttle.text = f'Población para {art}{nme}'
    make_zoom(ext)

    ## Exportar
    lyot.exportToPNG(os.path.join(dout, f'{cod}_{nme}.png'), resolution = 300)

print('Done!')
