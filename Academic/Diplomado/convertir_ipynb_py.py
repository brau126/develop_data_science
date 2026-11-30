import json

def extraer_codigo_ipynb(archivo_origen, archivo_destino):
    # 1. Leer el archivo .ipynb (JSON)
    with open(archivo_origen, "r", encoding="utf-8") as f:
        notebook = json.load(f)

    codigo_completo = []

    # 2. Recorrer todas las celdas
    for celda in notebook.get("cells", []):
        # Filtrar solo las celdas que sean de tipo 'code'
        if celda.get("cell_type") == "code":
            # Extraer las líneas de código de la celda
            lineas_codigo = "".join(celda.get("source", []))
            if lineas_codigo.strip():  # Evitar celdas vacías
                codigo_completo.append(lineas_codigo)

    # 3. Guardar el código extraído en un archivo de Python (.py)
    # Separamos el código de cada celda con dos saltos de línea
    with open(archivo_destino, "w", encoding="utf-8") as f:
        f.write("\n\n".join(codigo_completo))

    print(f"¡Éxito! Código extraído correctamente en '{archivo_destino}'")


def main():
    cache_new = input("¿Usa las variables cache guardadas en el codigo? y / n \n")

    if cache_new == "y":
        ruta = "/home/brauliocb126/Documents/Diplomado/Proyecto/"
        archivo_notebook = "modelo_enif_2024.ipynb"
        archivo_python = "modelo_enif_2024.py"

    else:
        ruta = input("")
        archivo_notebook = input("")
        archivo_python = input("")

    extraer_codigo_ipynb(ruta+archivo_notebook, ruta+archivo_python)

main()
