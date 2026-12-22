####Funciones_auxiliares
import pandas as pd
import numpy as np

import numpy as np
import pandas as pd


def aniversarios_vectorizados(fechas, n,corte):
    """
    Equivalente a sumar n años con lubridate %m+%.
    Ajusta el 29 de febrero al 28 de febrero
    cuando el año de destino no es bisiesto.
    """

    fechas = pd.DatetimeIndex(fechas)

    anios = fechas.year.to_numpy() + n
    meses = fechas.month.to_numpy()
    dias = fechas.day.to_numpy()

    bisiesto = (
        (anios % 4 == 0)
        & ((anios % 100 != 0) | (anios % 400 == 0))
    )

    dias_ajustados = np.where(
        (meses == 2) & (dias == 29) & ~bisiesto,
        28,
        dias
    )

    return pd.to_datetime({
        "year": anios,
        "month": meses,
        "day": dias_ajustados
    }).to_numpy(dtype="datetime64[D]")

def Duracion_eficiente(DT,corte):

    DT = DT.copy()

    inicio = pd.to_datetime(
        DT["inicio_vig"]
    ).to_numpy(dtype="datetime64[D]")

    fin = pd.to_datetime(
        DT["Fin_vig"]
    ).to_numpy(dtype="datetime64[D]")

    corte = pd.to_datetime(
        DT["Fecha_cierre"]
    ).to_numpy(dtype="datetime64[D]")

    if (
        np.isnat(inicio).any()
        or np.isnat(fin).any()
        or np.isnat(corte).any()
        or np.any(fin < inicio)
    ):
        raise ValueError("Fechas inválidas")

    N = len(DT)

    periodos = [[] for _ in range(N)]
    dias_periodos = [[] for _ in range(N)]

    duracion_p = np.full(N, np.nan)

    inicio_anios = pd.DatetimeIndex(inicio).year.to_numpy()
    fin_anios = pd.DatetimeIndex(fin).year.to_numpy()

    max_periodos = int(
        np.max(fin_anios - inicio_anios) + 2
    )

    for n in range(max_periodos):

        inicios = aniversarios_vectorizados(inicio, n)

        activos = inicios <= fin

        if not activos.any():
            break

        # Se suma un año a cada inicio ya ajustado,
        # igual que en tu función de R.
        siguientes = aniversarios_vectorizados(inicios, 1)

        fines = np.minimum(
            siguientes - np.timedelta64(1, "D"),
            fin
        )

        dias = (
            fines - inicios
        ).astype("timedelta64[D]").astype(np.int64) + 1

        contiene_corte = (
            activos
            & (corte >= inicios)
            & (corte <= fines)
        )

        duracion_p[contiene_corte] = dias[contiene_corte]

        indices = np.flatnonzero(activos)

        for i in indices:
            periodos[i].append(str(n + 1))
            dias_periodos[i].append(str(dias[i]))

    DT["dias_DP"] = ["|".join(x) for x in periodos]
    DT["Periodo_DP"] = ["|".join(x) for x in dias_periodos]
    DT["DuracionP"] = duracion_p

    return DT

def dias_hasta_fin_periodo(inicio, fin, fecha_cierre):

    inicio = pd.Timestamp(inicio).normalize()
    fin = pd.Timestamp(fin).normalize()
    fecha_cierre = pd.Timestamp(fecha_cierre).normalize()

    if pd.isna(inicio) or pd.isna(fin) or pd.isna(fecha_cierre):
        raise ValueError("Fechas inválidas")

    if fecha_cierre < inicio or fecha_cierre >= fin:
        return 0

    n = fecha_cierre.year - inicio.year

    inicio_periodo = aniversario(inicio, n)

    if inicio_periodo > fecha_cierre:
        n -= 1

    fin_periodo = min(
        aniversario(inicio, n + 1),
        fin
    )

    return int((fin_periodo - fecha_cierre).days)

def Duracion_remanente(DT):

    DT = DT.copy()

    DT["DuracionR"] = [
        dias_hasta_fin_periodo(x, y, z)
        for x, y, z in zip(
            DT["inicio_vig"],
            DT["Fin_vig"],
            DT["Fecha_cierre"]
        )
    ]

    return DT



