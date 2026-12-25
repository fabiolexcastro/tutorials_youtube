
# Load libraries ----------------------------------------------------------
import os
import arcpy
import numpy as np

# To open the project -----------------------------------------------------
root = r'D:\youtube\geografo\temporada 01\automat_maps'
aprx = arcpy.mp.ArcGISProject(os.path.join(root, 'arcGISpro', 'ArcGIS_pro', 'ArcGIS_pro.aprx'))
lyot = aprx.listLayouts('Layout')[0]
mpio = aprx.listMaps('Map')[0].listLayers('Municipios')[0]

dout = os.path.join(root, 'png', 'maps')
os.makedirs(dout, exist_ok = True)

# Variables: campo y nombre para la leyenda (\n = salto de línea) ----------
vrbs = {
    'poblacion': 'Población',
    'ipm': 'Pobreza\nmultidimensional (%)',
    'nbi': 'Necesidades básicas\ninsatisfechas (%)',
    'deficit': 'Déficit habitacional\ncuantitativo (%)',
    'analfab': 'Analfabetismo (%)',
    'cob_media': 'Cobertura neta en\neducación media (%)',
    'desercion': 'Deserción escolar (%)',
    'gestion': 'Gestión municipal\n(puntaje)',
    'resultados': 'Resultados municipales\n(puntaje)',
    'mdm': 'Desempeño municipal\n(puntaje)'
}

# Function to make the map ------------------------------------------------
def make_map(vrb, nme):

    print('To make: ', vrb)

    ## Valores sin NA (el shapefile los puede leer como 0)
    vls = [r[0] for r in arcpy.da.SearchCursor(mpio, vrb) if r[0]]

    ## Límites de las 5 clases: quintiles (población conserva los del diseño)
    if vrb == 'poblacion':
        brk = [9000, 53000, 278000, 1400000, max(vls)]
        dec = 0
    else:
        brk = [np.ceil(q * 10) / 10 for q in np.quantile(vls, [0.2, 0.4, 0.6, 0.8, 1])]
        dec = 1

    ## Simbología
    cim = mpio.getDefinition('V3')
    rnd = cim.renderer
    rnd.field = vrb
    rnd.heading = nme
    rnd.minimumBreak = float(min(vls))
    low = min(vls)

    for cls, upp in zip(rnd.breaks, brk):
        cls.upperBound = float(upp)
        cls.label = f'{low:.{dec}f} - {upp:.{dec}f}'
        low = upp

    ## Sin dato en gris
    rnd.useDefaultSymbol = vrb in ['cob_media', 'desercion', 'gestion', 'resultados', 'mdm']
    rnd.defaultLabel = 'Sin dato'
    rnd.defaultSymbol.symbol.symbolLayers[1].color.values = [200, 200, 200, 100]
    mpio.setDefinition(cim)

    ## Exportar
    lyot.exportToPNG(os.path.join(dout, vrb + '.png'), resolution = 300)

# To apply the function ---------------------------------------------------
orgn = mpio.getDefinition('V3')

for vrb, nme in vrbs.items():
    make_map(vrb, nme)

## Dejar la capa como estaba
mpio.setDefinition(orgn)
print('Done!')
