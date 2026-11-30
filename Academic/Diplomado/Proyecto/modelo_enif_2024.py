#%time
# sistema
import os

# regular expresions
import re

# herrameintas
from functools import reduce

# manipulacion datos
import pandas as pd
import numpy as np
from dbfread import DBF

# graficación
import matplotlib.pyplot as plt
import plotly.express as px
import seaborn as sns

# estadística
from sklearn.model_selection import train_test_split
from sklearn.metrics import roc_auc_score,accuracy_score,confusion_matrix
from sklearn.linear_model import LogisticRegression
from scipy.stats import ks_2samp
from sklearn.feature_selection import VarianceThreshold
from varclushi import VarClusHi

#
from sklearn.preprocessing import KBinsDiscretizer
from sklearn.impute import SimpleImputer

# parquet
import fastparquet


# ruta con archivos
ruta_bases = "/home/brauliocb126/Documents/Diplomado/Proyecto/Bases" #cpu
#ruta_bases = "/home/brauliocb/Documents/Diplomado/Proyecto/Bases" #laptop

def camina_carpetas(ruta_busqueda):
    frames_ = {}

    # Recorrer de forma recursiva subcarpetas y archivos con os.walk
    for raiz, carpetas, archivos in os.walk(ruta_busqueda):
        for archivo in archivos:
            # Obtener la ruta completa del archivo
            ruta_completa = os.path.join(raiz, archivo)
            
            # Extraer el nombre sin extensión y la extensión en minúsculas
            nombre_sin_ext, extension = os.path.splitext(archivo)
            extension = extension.lower()

            try:
                # Identificar el formato por la extensión
                if extension in ['.csv', '.txt']:
                    frames_[nombre_sin_ext] = pd.read_csv(ruta_completa)
                elif extension in ['.parquet', '.pq']:
                    frames_[nombre_sin_ext] = pd.read_parquet(ruta_completa)
                elif extension in ['.xlsx', '.xls']:
                    frames_[nombre_sin_ext] = pd.read_excel(ruta_completa)
                elif extension == '.json':
                    frames_[nombre_sin_ext] = pd.read_json(ruta_completa)
                elif extension in ['.feather', '.ft']:
                    frames_[nombre_sin_ext] = pd.read_feather(ruta_completa)
                elif extension == '.dbf':
                    tabla_aux = DBF(ruta_completa)
                    frames_[nombre_sin_ext] = pd.DataFrame(iter(tabla_aux))
                else:
                    print(f"⚠️ Formato omitido: {archivo}")
                    continue

                print(f"✅ Cargado exitosamente: {os.path.relpath(ruta_completa, ruta_busqueda)}")

            except Exception as e:
                print(f"❌ Error al cargar {archivo}: {e}")

    for nombre_var, f in frames_.items():
        # Limpiamos el nombre para asegurar que sea un nombre de variable válido en Python
        nombre_limpio = nombre_var.replace(" ", "_").replace("-", "_")
        
        # Asignamos el DataFrame a una variable global con ese nombre
        globals()[nombre_limpio] = f
        print(f"Variable creada: {nombre_limpio}")

    return frames_

mapeo_enif = ruta_bases + "/inegi_20260906/ENIF_2024_APOYO/super_diccionario_enif_final.xlsx"

mapeo_global = pd.read_excel(mapeo_enif, sheet_name="2024")

mapeo_global

ruta_enif_24 = ruta_bases + "/inegi_20260906/enif_2024_csv"

frames_enif_24 = camina_carpetas(ruta_busqueda= ruta_enif_24)

mapeo_2024_tsdem        = mapeo_global[mapeo_global['Archivo']=='tsdem'].reset_index(drop=True)
mapeo_2024_tmodulo      = mapeo_global[mapeo_global['Archivo']=='tmodulo'].reset_index(drop=True)
mapeo_2024_tvivienda    = mapeo_global[mapeo_global['Archivo']=='tvivienda'].reset_index(drop=True)
mapeo_2024_thogar       = mapeo_global[mapeo_global['Archivo']=='thogar'].reset_index(drop=True)

display(mapeo_2024_thogar)
display(mapeo_2024_tmodulo)
display(mapeo_2024_tsdem)
display(mapeo_2024_tvivienda)

#dic_mapeo_2024_thogar       = dict(zip(mapeo_2024_thogar['mnemonico_original'],     mapeo_2024_thogar['snake_case']))
#dic_mapeo_2024_tmodulo      = dict(zip(mapeo_2024_tmodulo['mnemonico_original'],    mapeo_2024_tmodulo['snake_case']))
#dic_mapeo_2024_tsdem        = dict(zip(mapeo_2024_tsdem['mnemonico_original'],      mapeo_2024_tsdem['snake_case']))
#dic_mapeo_2024_tvivienda    = dict(zip(mapeo_2024_tvivienda['mnemonico_original'],  mapeo_2024_tvivienda['snake_case']))

TVIVIENDA_24 = TVIVIENDA
del TVIVIENDA
TVIVIENDA_24.sample(n=10, random_state=787)

TSDEM_24 = TSDEM
del TSDEM
TSDEM_24.sample(n=10, random_state=787)

TMODULO_24 = TMODULO
del TMODULO
TMODULO_24.sample(n=10, random_state=787)

THOGAR_24 = THOGAR
del THOGAR
THOGAR_24.sample(n=10, random_state=787)

# 2024, identificamos las llaves primarias y foraneas de la tablas deacuerdo a la figura de entidad relación de ENIF 2024
print(f"TMODULO: {TMODULO_24.shape[0]}")
print(f" - persona elegida (llavemod): {TMODULO_24.drop_duplicates(subset='LLAVEMOD').shape[0]}")
print(f" - vivienda: {TMODULO_24.drop_duplicates(subset='LLAVEVIV').shape[0]}")
print(f" - hogar: {TMODULO_24.drop_duplicates(subset='LLAVEHOG').shape[0]}")

print(f"TSDEM: {TSDEM_24.shape[0]}")
print(f" - persona hogar (llavesde): {TSDEM_24.drop_duplicates(subset='LLAVESDE').shape[0]}")
print(f" - vivienda: {TSDEM_24.drop_duplicates(subset='LLAVEVIV').shape[0]}")
print(f" - hogar: {TSDEM_24.drop_duplicates(subset='LLAVEHOG').shape[0]}")

print(f"THOGAR: {THOGAR_24.shape[0]}")
print(f" - hogar: {THOGAR_24.drop_duplicates(subset='LLAVEHOG').shape[0]}")
print(f" - vivienda: {THOGAR_24.drop_duplicates(subset='LLAVEVIV').shape[0]}")

print(f"TVIVIENDA: {TVIVIENDA_24.shape[0]}")
print(f" - vivienda: {TVIVIENDA_24.drop_duplicates(subset='LLAVEVIV').shape[0]}")

# sdem con modulo
llaves = ['LLAVEHOG',
          'LLAVEVIV',
          'LLAVEMOD']

TSDEM_24 = TSDEM_24.rename(columns={'LLAVESDE':'LLAVEMOD'})

cols_dup = TMODULO_24.columns.intersection(TSDEM_24.columns).difference(llaves)

enif_2024_t2 = pd.merge(left=TSDEM_24,
                        right=TMODULO_24.drop(columns=cols_dup),
                        how='right',
                        on=llaves
                        )

enif_2024_t2

# hogar con sdem-modulo
llaves = ['LLAVEHOG',
          'LLAVEVIV']

cols_dup = THOGAR_24.columns.intersection(enif_2024_t2.columns).difference(llaves)

enif_2024_t3 = pd.merge(left=enif_2024_t2,
                        right=THOGAR_24.drop(columns=cols_dup),
                        how='left',
                        on=llaves
                        )

enif_2024_t3

# vivienda con sdem-modulo-hogar
llaves = ['LLAVEVIV']

cols_dup = TVIVIENDA_24.columns.intersection(enif_2024_t3.columns).difference(llaves)

enif_2024_t4 = pd.merge(left=enif_2024_t3,
                        right=TVIVIENDA_24.drop(columns=cols_dup),
                        how='left',
                        on=llaves
                        )

enif_2024_t4

enif_2024_full = enif_2024_t4
enif_2024_full['anio'] = '2024'
enif_2024_full.columns

del TMODULO_24, TSDEM_24, THOGAR_24, enif_2024_t2, TVIVIENDA_24, enif_2024_t3, enif_2024_t4

# Las preguntas que hay que sumar y considerar para generar la variable respuesta de cantidad de creditos
producto_cred = [
    "P6_2_1",
    "P6_2_2",
    "P6_2_3",
    "P6_2_4",
    "P6_2_5",
    "P6_2_6",
    "P6_2_7",
    "P6_2_8",
    "P6_2_9"
    ]

# Se recodifica para facilitar la suma en cad una de las columnas
for col in producto_cred:
    enif_2024_full[col] = enif_2024_full[col].replace({2: 0})
    display(enif_2024_full[col].value_counts(dropna=False))

enif_2024_full['cantidad_creditos'] = enif_2024_full[producto_cred].sum(axis=1)

# Generamos la variable binaria de tener o no productos de crédito
enif_2024_full['tiene_creditos'] = np.where(enif_2024_full['cantidad_creditos'] > 0, 1, 0)

# MacroVariable de variable objetivo
y1_ = ['tiene_creditos']
y2_ = ['cantidad_creditos']

print(f'2024\n{enif_2024_full[y1_].value_counts()}')

df = enif_2024_full.drop(columns=producto_cred).copy()

df

del enif_2024_full

# primero se genera la llave única por encuesta y se eliminan las demás variables de identificación de unicidad
df.sample(n=10, random_state=787)

df.shape

df.shape

# Eliminamos columnas repetidas
df.columns.tolist()

# se genera llave única con reset_index
df = df.copy()

df = df.reset_index(drop=False)

# verificamos que sean únicos
print(f'Valores únicos index: {df['index'].drop_duplicates().shape[0]}\nValores únicos dataframe: {df.shape[0]}')

um_ = ['index']

todas_ = df.columns.to_list()

for c in df.columns:
    print(c, df[c].map(type).unique().tolist())

# Unidad Muestral
um_ = ['index']

# Variable Objetivo
y_ = ['tiene_creditos']

# Variables eliminadas
dilit_ = ['anio','EDAD',
          'LLAVEHOG','LLAVEVIV','LLAVEMOD',
          'FAC_HOG','FAC_PER','FAC_VIV',
          'VIV_SEL','FOLIO','EST_DIS','UPM_DIS','N_REN','HOGAR',
          'FILTRO_S5_1','FILTRO_S5_2','FILTRO_S5_3','FILTRO_S6_1','FILTRO_S8_1','FILTRO_S9_1']

# Variables numéricas
v_ = ['P0_1','P0_2','P0_3','P0_4_1A','P1_1','P1_3','P2_8','EDAD_V','P3_11A','P5_11','P10_6_1','P10_9_1','P10_9_2']

# Variables categóricas
c_ = df.drop(columns=um_ + y_ + dilit_ + v_ + y2_).columns.to_list()

print(f"{df.shape[1]}, {len(dilit_)+len(c_)+len(v_)+len(y_)+len(y2_)}")

df = df.drop(columns=dilit_)
df = df.drop(columns=y2_)

# Aplica la conversión a lo largo de las columnas especificadas en la lista v_
df[v_] = df[v_].apply(pd.to_numeric, errors='coerce').astype('Int64')

df[c_] = df[c_].astype('str')

df.rename(columns={c:'v_'+c for c in v_}, inplace=True)
df.rename(columns={c:'c_'+c for c in c_}, inplace=True)

df.sample(n=10, random_state=787)

c_ = [c for c in  df.columns.tolist() if c.startswith('c_') ]
v_ = [c for c in  df.columns.tolist() if c.startswith('v_') ]

df.shape

c_

v_

df[y_].hist(
    color='#008080',
    grid=False
)

df[y_].value_counts()

def calculo_iv(df, v, tgt, um):
    # 1. Crear la tabla pivote
    aux = df.pivot_table(index=v, columns=tgt, values=um[0], aggfunc='count', fill_value=0)
    
    # 2. Asegurar que existan ambas columnas (0 y 1) en la tabla pivote por si alguna clase está ausente
    for col in [0, 1]:
        if col not in aux.columns:
            aux[col] = 0
            
    # Reordenamos las columnas para que siempre sea [0, 1]
    aux = aux[[0, 1]]
    
    # 3. Cálculo de proporciones y WoE/IV
    aux[[0, 1]] = aux / aux.apply(np.sum)
    aux['w'] = np.log((aux[0] + 1e-6) / (aux[1] + 1e-6))  # Añadimos un pequeño epsilon por seguridad contra divisiones entre cero
    aux['iv'] = (aux[0] - aux[1]) * aux['w']
    
    # Retornamos el nombre de la variable y la suma total del IV
    return [v, aux['iv'].sum()]

def normalizar_categoria(serie):

    return (
        serie.astype("string")
        .str.strip()
        .replace("", pd.NA)
        .fillna("__FALTANTE__")
    )


def clasificacion_woe(df, v, tgt, um=None, alpha=0.5):

    # Verificar columnas duplicadas
    if not df.columns.is_unique:
        raise ValueError(
            "Existen nombres de columnas duplicados"
        )

    # Variable objetivo
    y = pd.to_numeric(
        df[tgt],
        errors="coerce"
    )

    # WoE requiere clasificación binaria
    if not y.dropna().isin([0, 1]).all():
        raise ValueError(
            "WoE requiere una variable objetivo binaria: 0 y 1"
        )

    if y.dropna().nunique() != 2:
        raise ValueError(
            "La muestra debe contener ambas clases: 0 y 1"
        )

    # Conservar registros con objetivo conocido
    validos = y.notna()

    x = normalizar_categoria(
        df.loc[validos, v]
    ).reset_index(drop=True)

    y = (
        y.loc[validos]
        .astype(int)
        .reset_index(drop=True)
    )

    # Contar observaciones por categoría y clase
    tabla = pd.crosstab(
        x,
        y
    ).reindex(
        columns=[0, 1],
        fill_value=0
    )

    # Número de categorías
    k = len(tabla)

    # Suavizado de frecuencias
    p0 = (
        (tabla[0] + alpha)
        / (tabla[0].sum() + alpha * k)
    )

    p1 = (
        (tabla[1] + alpha)
        / (tabla[1].sum() + alpha * k)
    )

    # Calcular WoE
    woe = np.log(p0 / p1)

    # Convertir a diccionario
    mapa = woe.astype(float).to_dict()

    return v, mapa

def freq(df, var):
    if type(var) != list:
        var = [var]
    for v in var:
        #v = 'state'
        aux = df[v].value_counts().to_frame().rename(columns={'count':'FA'})
        aux['FR'] = aux['FA'] / aux['FA'].sum()
        aux[['FAA','FRA']] = aux.apply(  np.cumsum )
        print(f"La variable: {v}")
        display(aux)
        print("\n")

def normalizar(df, v, umbral):
    # 1. Validar que la columna exista y tenga datos
    if v not in df.columns or df[v].dropna().empty:
        print(f"Advertencia: La columna '{v}' está vacía o no existe.")
        return df
    
    # 2. Calcular proporciones
    aux = df[v].value_counts(normalize=True).to_frame(name='proportion')
    
    # 3. Asignar 'CAT_PEQUE' si es menor al umbral, de lo contrario mantener el índice
    aux[f"n_{v}"] = np.where(aux['proportion'] < umbral, 'CAT_PEQUE', aux.index)
    
    # 4. Obtener la moda (la categoría con mayor proporción) de forma segura
    if not aux.empty:
        moda = aux.iloc[0][f'n_{v}']
        
        # Si la suma de todas las 'CAT_PEQUE' es menor al umbral, reasignarlas a la moda
        mask_peque = aux[f'n_{v}'] == 'CAT_PEQUE'
        if aux.loc[mask_peque, 'proportion'].sum() < umbral:
            aux.loc[mask_peque, f'n_{v}'] = moda
            
    # 5. Crear un diccionario de mapeo rápido y seguro (Evita merges que alteren filas)
    mapeo = pd.Series(aux[f'n_{v}'].values, index=aux.index).to_dict()
    
    # 6. Aplicar el mapeo a la columna original o crear la nueva columna n_v
    df[f'n_{v}'] = df[v].map(mapeo)
    
    return df

def discretizar(df_aux, v, k):

    kb = KBinsDiscretizer(n_bins=k, encode='ordinal', strategy='quantile', subsample=None)
    df_aux = df_aux.copy()

    # Asegurar que no haya valores NaN antes de discretizar
    df_aux[v] = pd.to_numeric(df_aux[v], errors='coerce')
    df_aux = df_aux.dropna(subset=[v])

    # Ajustar el discretizador
    kb.fit(df_aux[[v]])

    # Obtener los intervalos como strings usando pd.cut()
    bins = kb.bin_edges_[0]  # Extraer los límites de los bins
    df_aux[f'd_{v}_{k}'] = pd.cut(df_aux[v], bins=bins, include_lowest=True).astype(str)

    return df_aux

def variables_correlacionadas(dataframe, columnas_num, umbral):
    matriz_corr = dataframe[columnas_num].corr().abs()

    mask = matriz_corr < 1.0
    
    columnas_con_alta_corr = matriz_corr[mask].max() > umbral
    
    lista_variables = columnas_con_alta_corr[columnas_con_alta_corr].index.tolist()
    
    return lista_variables


def imputar_columnas(df, columnas, estrategia="most_frequent"):

    df = df.copy()

    if isinstance(columnas, str):
        columnas = [columnas]

    columnas = list(dict.fromkeys(columnas))

    # Comprobar si faltan columnas
    faltantes = [
        col for col in columnas
        if col not in df.columns
    ]

    if faltantes:
        raise KeyError(
            f"Estas columnas no existen: {faltantes}"
        )

    # Identificar columnas completamente vacías
    vacias = [
        col for col in columnas
        if df[col].isna().all()
    ]

    # Excluir columnas sin información
    validas = [
        col for col in columnas
        if col not in vacias
    ]

    if not validas:
        print("No hay columnas con información para imputar.")
        return df

    # Preparar imputador
    im = SimpleImputer(
        strategy=estrategia,
        add_indicator=False
    )

    # Aplicar imputación
    datos_imputados = im.fit_transform(df = df.drop(columns=y2).df[validas]
    )

    # Reconstruir DataFrame
    resultado = pd.DataFrame(
        datos_imputados,
        columns=validas,
        index=df.index
    )

    # Actualizar las columnas
    df[validas] = resultado

    print(f"Columnas imputadas: {len(validas)}")
    print(f"Columnas vacías conservadas: {len(vacias)}")

    return df

def calculo_iv_df(df, v, tgt, um):
    aux = df.pivot_table(index=v, columns=tgt, values=um[0], aggfunc='count', fill_value=0)
    for col in [0, 1]:
        if col not in aux.columns:
            aux[col] = 0
    aux = aux[[0, 1]]
    aux[[0, 1]] = aux / aux.apply(np.sum)
    aux['w'] = np.log((aux[0] + 1e-6) / (aux[1] + 1e-6))
    aux['iv'] = (aux[0] - aux[1]) * aux['w']
    return {'variable': v, 'iv': aux['iv'].sum()}

for c in c_:
    freq(df, c)

k = 0.04 # lo recomendable es un valor entre 0.03 y 0.05
for c in c_:
    df = normalizar(df, c, k)    

n_ = [c for c in df.columns if c.startswith('n_')]

len(c_), len(n_)

for c in n_:
    freq(df, c)

df[n_].sample(n=10, random_state=787315)

unarias = [ v for v, conteo in zip( n_  , [df[v2].unique().shape[0] for v2 in n_ ] ) if conteo == 1 ]

len(unarias) , unarias

# quitamos las variables unarias
n_ = [ c for c in n_ if c not in unarias ]

len(c_) , len(n_)

df[v_].describe(percentiles=np.arange(0,1.01,0.1))

df[v_].hist(
    color='#008080',
    grid=False,
    figsize=(25, 25)
)

miss = (1 - df[v_].describe().T[['count']] /len(df)) *100

miss

miss[miss['count']>90]

df['v_P1_3'] = df['v_P1_3'].replace({pd.NA: 1})

df[v_].hist(
    color='#008080',
    grid=False,
    figsize=(25, 25)
)

miss = (1 - df[v_].describe().T[['count']] /len(df)) *100
miss[miss['count']>0.10]

# eliminamos dichas columnas
miss = df[v_].isna().mean().to_frame(name='count').reset_index()
dilit_ = miss[miss['count'] > 0.10]['index'].tolist()
print(dilit_)

v_ = [col for col in v_ if col not in dilit_]

vt = VarianceThreshold(threshold=0.25)

vt.fit(df[v_])

sin_varianza = [ v for v, u in zip(v_ , vt.get_support() ) if not(u) ]

print(f'{len(sin_varianza)}\n{sin_varianza}')

df[sin_varianza].hist(
    color='#008080',
    grid=False,
    figsize=(10, 10)
)

v_ = [i for i in v_ if i not in sin_varianza]

print(f'{len(v_)}\n{v_}')

df[v_].hist(
    color='#008080',
    grid=False,
    figsize=(20, 20)
)

ext = df[v_].describe(percentiles=[.01, .99]).T[['1%', '99%']].reset_index()
ext.columns = ['variable', 'li', 'ls']  # Aseguramos nombres limpios para las columnas

outliers_dict = {}
for v, li, ls in ext.values:
    if v in df.columns:
        outliers_dict[f'ol_{v}'] = ((df[v] < li) | (df[v] > ls)).astype(int)

df_outliers = pd.DataFrame(outliers_dict, index=df.index)
df = pd.concat([df, df_outliers], axis=1)

df['ext'] = df_outliers.max(axis=1)

df.drop(df_outliers.columns, axis=1, inplace=True)

df['ext'].value_counts(normalize=True) * 100

df['ext'].value_counts()

# Selecciono los que NO son extremos o Eliminar extremos
df = df.loc[df['ext'] == 0].reset_index(drop=True).drop(['ext'],axis=1)

df.shape

#for c in v_:
#    print(c, df[c].map(type).unique().tolist() )

df[v_].corr()

corr_df = df[v_].corr()
plt.figure(figsize=(20,20))
sns.heatmap( corr_df , annot=True )
plt.show()

# definimos las varibales e interes para analizar a profundidad
lst_var_corrs_interes = variables_correlacionadas(df, v_, umbral=0.4)

# siempre graficar esto con una muestra
sns.pairplot(df[lst_var_corrs_interes].sample(100, random_state=787),
             plot_kws={'color': '#008080', 'alpha': 0.6},
             diag_kws={'color': '#008080', 'fill': True}
             )

df[v_] = df[v_].astype('float')

vc = VarClusHi(df=df[v_], feat_list=v_)

vc.varclus()

rs = vc.rsquare
rs = rs.sort_values( by = ['Cluster','RS_Ratio'] ,ascending=[1,1] ).reset_index(drop=True)
rs['id'] = rs.groupby('Cluster').cumcount() + 1
rs

v_ = rs.loc[ rs['id'] <= 5 ]['Variable'].tolist()

len(v_), v_

df[v_].hist(
    color='#008080',
    grid=False,
    figsize=(10,10)
)

#%%time
for c in v_:
    print("Discretizando columna: ",c)
    for k in range(2,7): ## Los bines se trabajan de manera iterativa aquí van de 2 a 6
        df = discretizar( df, c , k )

df.sample(n=10, random_state=787)

d_ = df.filter(like='d_').columns.tolist()

d_

Xt, Xv, yt, yv = train_test_split( df[d_+c_+n_+um_], df[um_+y_], train_size=0.7 , random_state=787315)

Xt.shape , yt.shape, Xv.shape, yv.shape

Xt = Xt.merge( yt, on=um_ , how='inner'  ).reset_index(drop=True)

Xt

# Eliminar columnas duplicadas en Xt (conservando la primera ocurrencia)
Xt = Xt.loc[:, ~Xt.columns.duplicated()]

# Después, vuelve a ejecutar tu cálculo de IV sin problemas:
iv = pd.DataFrame(
    map(lambda v: calculo_iv(Xt, v, y_, um_), d_), 
    columns=['variable', 'iv']
)

iv

iv['raiz'] = iv['variable'].map( lambda x: '_'.join( x.split('_')[1:-1] ) )

iv

iv = iv.sort_values( by=['raiz','iv'],ascending=[1,0] ).reset_index(drop=True)
iv['id'] = iv.groupby( 'raiz' ).cumcount()+1

iv

mejor_d_ = iv.loc[iv.id == 1]['variable'].tolist()

## Estás son mis mejores variables discretizadas para mi WoE. 
## Tienen el mayor poder predictivo por cada variable raiz. 
len(mejor_d_) , mejor_d_

df[mejor_d_]

ivd = pd.DataFrame(list(map(lambda v: calculo_iv_df(df, v, y_, um_), n_)))

ivd = ivd.sort_values('iv', ascending=False).reset_index(drop=True)

ivd.head(10)

ivd[ivd['iv']<=1]

# esta esta sobre ajustado
Xt[['tiene_creditos','n_c_P5_5_9']].value_counts().reset_index()

# no sobre ajustado
Xt[['tiene_creditos','n_c_P8_7_8']].value_counts().reset_index()

# no sobre ajustado
Xt[['tiene_creditos','n_c_P5_6_9']].value_counts().reset_index()

mejor_n_ = ivd[ (ivd['iv'] >= 0.02 ) & (ivd['iv'] < 1 ) ]['variable'].tolist()

len(mejor_n_), mejor_n_

mejores_ = mejor_d_ + mejor_n_

len(mejores_),mejores_

df[mejores_].head()

X = pd.concat([Xt,Xv],ignore_index=True)
y = pd.concat([yt,yv],ignore_index=True)

X.shape, y.shape

tad = X[um_+mejores_].merge( y , on = um_ , how='inner').reset_index(drop=True)

tad

tad[y_[0]].value_counts(1)*100

tad.drop(columns=um_+y_).dtypes

#tad.to_parquet('Bases/enif2024_clasifica_proyecto.parquet',
#               engine = 'fastparquet')

#%time
# sistema
import os

# regular expresions
import re

# herrameintas
from functools import reduce

# manipulacion datos
import pandas as pd
import numpy as np
from dbfread import DBF

# graficación
import matplotlib.pyplot as plt
import plotly.express as px
import seaborn as sns

# estadística
from sklearn.model_selection import train_test_split
from sklearn.metrics import roc_auc_score,accuracy_score,confusion_matrix
from sklearn.linear_model import LogisticRegression
from scipy.stats import ks_2samp
from sklearn.feature_selection import VarianceThreshold
from varclushi import VarClusHi
import scipy.stats as stats

# preprocesamiento
from sklearn.preprocessing import KBinsDiscretizer
from sklearn.impute import SimpleImputer
from sklearn.preprocessing import OneHotEncoder, StandardScaler
from sklearn.preprocessing import TargetEncoder
from sklearn.model_selection import StratifiedKFold, cross_validate
from sklearn.compose import ColumnTransformer

# parquet
import fastparquet

# modelacion
from sklearn.model_selection import train_test_split
from sklearn.metrics import mean_squared_error, mean_absolute_error, r2_score, accuracy_score, confusion_matrix, classification_report
from sklearn.pipeline import Pipeline
from sklearn.model_selection import cross_val_predict
from sklearn.metrics import roc_auc_score, average_precision_score


# ruta con archivos
ruta_bases = "/home/brauliocb126/Documents/Diplomado/Proyecto/Bases" #cpu
#ruta_bases = "/home/brauliocb/Documents/Diplomado/Proyecto/Bases" #laptop

df = pd.read_parquet(os.path.join(ruta_bases + '/enif2024_clasifica_proyecto.parquet'))

df

df.dtypes

# Unidad Muestral
um_ = ['index']

# Variable Objetivo
y_ = ['tiene_creditos']

# Variables Discretizadas
d_ = [c for c in  df.columns.tolist() if c.startswith('d_') ]

# Variables Normalizadas
n_ = [c for c in  df.columns.tolist() if c.startswith('n_') ]

X = df[d_ + n_]
y = df[y_]

dft, dfv = train_test_split(
    df, test_size=0.2, random_state=787, stratify=df[y_]
)   

Xt, yt = dft[d_ + n_], dft[y_]
Xv, yv = dfv[d_ + n_], dfv[y_]

print(Xt.shape, Xv.shape)

cv = StratifiedKFold(n_splits=5, shuffle=True, random_state=787)   # mismos folds para todos los modelos
scoring = ["roc_auc", "average_precision"]

# folds/ particiones
k = 5

folds_dictionary = {}
for fold, (train_idx, val_idx) in enumerate(cv.split(Xt, yt)):
    folds_dictionary[fold] = {
        "train_idx": train_idx,
        "val_idx": val_idx
    }

folds_dictionary[1]['val_idx'][:10], folds_dictionary[2]['val_idx'][:10]

auxt = Xt.iloc[folds_dictionary[1]["train_idx"]]
auxv = Xt.iloc[folds_dictionary[1]["val_idx"]]

# ESCALAMIENTO
#ss = StandardScaler()

#ss.fit(auxt[v_])

#auxt_s = ss.transform(auxt[v_])
#auxv_s = ss.transform(auxv[v_])


# ONE-HOT ENCODING 
ohe = OneHotEncoder(handle_unknown="ignore", sparse_output=False)

ohe.fit(auxt[d_ + n_])


# Todo lo que aprende de los datos va dentro del pipeline → se reajusta en cada fold
#num_pipe = Pipeline([("imputar", SimpleImputer(strategy="median")),
#                     ("escalar", StandardScaler())])

preproc_ohe = ColumnTransformer([
    ("cat", OneHotEncoder(handle_unknown="ignore", sparse_output=False), d_ + n_),
])

pipe_ohe = Pipeline([("preproc", preproc_ohe),
                     ("modelo", LogisticRegression(max_iter=1000))])
pipe_ohe


res_ohe = pd.DataFrame(cross_validate(pipe_ohe, Xt, yt, cv=cv,
                                      scoring=scoring, return_train_score=True))
res_ohe

resumen_ohe = res_ohe.filter(regex="^(train|test)_").agg(["mean", "std"])
brecha = resumen_ohe.loc["mean", "train_roc_auc"] - resumen_ohe.loc["mean", "test_roc_auc"]
print(f"Brecha AUC train − validación: {brecha:.3f}")

resultados = {"A. One-hot": res_ohe}   # aquí se agregarán B y C para la comparación
resumen_ohe

cat_te = Pipeline([("te", TargetEncoder(random_state=787)),  
                   ("escalar", StandardScaler())])           

preproc_te = ColumnTransformer([
    ("cat", cat_te, d_+n_)
])

pipe_te = Pipeline([("preproc", preproc_te),
                    ("modelo", LogisticRegression(max_iter=1000))])
pipe_te


res_te = pd.DataFrame(cross_validate(pipe_te, Xt, yt, cv=cv,   # mismo cv → mismos folds que one-hot
                                     scoring=scoring, return_train_score=True))
resultados["B. Target encoding"] = res_te
res_te.filter(regex="^(train|test)_").agg(["mean", "std"])


comparacion = pd.DataFrame({
    nombre: {
        "AUC (media)": res["test_roc_auc"].mean(),
        "AUC (sd)": res["test_roc_auc"].std(),
        "AP (media)": res["test_average_precision"].mean(),
        "AP (sd)": res["test_average_precision"].std(),
        "Brecha AUC train − val": res["train_roc_auc"].mean() - res["test_roc_auc"].mean(),
    }
    for nombre, res in resultados.items()
}).T
comparacion.round(4)


folds = np.arange(1, cv.get_n_splits() + 1)
plt.figure(figsize=(7, 4))
for nombre, res in resultados.items():
    plt.plot(folds, res["test_roc_auc"], marker="o", label=nombre)
plt.xticks(folds)
plt.xlabel("Fold")
plt.ylabel("ROC AUC (validación)")
plt.title("Mismos folds para ambos modelos: comparación pareada")
plt.legend()
plt.grid(alpha=0.3)
plt.tight_layout()
plt.show()

dif = resultados["B. Target encoding"]["test_roc_auc"] - resultados["A. One-hot"]["test_roc_auc"]
print(f"Diferencia B − A por fold: {dif.round(4).tolist()}")
print(f"Media: {dif.mean():.4f}  |  B gana en {(dif > 0).sum()} de {len(dif)} folds")


modelos = {"A. One-hot": pipe_ohe, "B. Target encoding": pipe_te}
ganador = comparacion["AUC (media)"].idxmax()            # la decisión se toma con CV, NO con test
modelo_final = modelos[ganador].fit(Xt, yt)    # reentrenar con todo train
print("Modelo elegido:", ganador)


def get_classification_metrics(y_true, y_proba, threshold=0.5):
    y_pred = (y_proba >= threshold).astype(int)
    print(classification_report(y_true, y_pred, digits=3))
    print(f"ROC AUC: {roc_auc_score(y_true, y_proba):.4f}")

proba_t = pipe_ohe.predict_proba(Xt)[:, 1]
proba_v = pipe_ohe.predict_proba(Xv)[:, 1]

print("Entrenamiento (datos vistos)")
get_classification_metrics(yt, proba_t)
print("Prueba (datos no vistos)")
get_classification_metrics(yv, proba_v)
