import pandas as pd
import numpy as np
from datetime import datetime

# True if t2=t1 is smaller than 2 days
def inRecallTimeWindow(t1,t2):
    timeWindowDays = 2.0
    dt1 = datetime.strptime(t1,"%Y/%m/%d %H:%M:%S")
    dt2 = datetime.strptime(t2,"%Y/%m/%d %H:%M:%S")
    delta = dt2 - dt1
    hours = int(delta.total_seconds()/3600.0) # ya que tengo la funcion, que me de las horas
    days = int(delta.total_seconds()/86400.0)
    return(days<timeWindowDays, hours)

def process_customercalls(customercalls):
    # Iteramos con cada customer y el dataframe de sus llamadas
    for customer_id, group in customercalls.items():
        for i in range(len(group)-1):
            # calculo inRecallTimeWindow para cada par de llamadas consecutivas de cada cliente
            in_window, hours = inRecallTimeWindow(group.iloc[i]['call_ts'], group.iloc[i+1]['call_ts'])
            # si para i, i+1 es true, i marcamos con is_precursor = true y i+1 con is_recall = true
            if in_window:
                group.at[group.index[i], 'is_precursor'] = True
                group.at[group.index[i+1], 'is_recall'] = True
                # a i+1 le pasamos el precursor_call_id el call_id de i y hours_from_first_call las horas calculadas en la funcion
                group.at[group.index[i+1], 'precursor_call_id'] = group.iloc[i]['call_id']
                group.at[group.index[i+1], 'hours_from_first_call'] = hours
        # sobreescribimos el group en el diccionario para mantener los cambios
        customercalls[customer_id] = group
    return customercalls

# Cargamos dataset
calls = pd.read_csv('data/calls_without_target.csv', sep=';', header= 0)

# aseguramos que esté ordenado
calls = calls.sort_values('call_ts')
#print(calls.head())
#print(calls.info())

#print(calls.iloc[0]['call_ts'])
#print(calls.iloc[3000]['call_ts'])

#print(inRecallTimeWindow(calls.iloc[0]['call_ts'], calls.iloc[3000]['call_ts']))

# Inicializamos las columnas nuevas para todas las llamadas
calls['is_precursor'] = False
calls['is_recall'] = False
calls['precursor_call_id'] = None
calls['hours_from_first_call'] = None

# Creamos un diccionario customercalls con un dataframe de calls para cada customer_id
customercalls = {}
for customer_id, group in calls.groupby('customer_id'):
    customercalls[customer_id] = group

#print(customercalls[819517533])

# 819517533 -- 27
# 862169547 -- 6
# 921000105046 -- 6

customercalls = process_customercalls(customercalls)

# desmontamos el group by para obtener el dataset con los nuevos flags y le quitamos customer y timestamp

calls_with_flags = pd.concat(customercalls.values()).drop(columns=['customer_id', 'call_ts'])

# guardar

calls_with_flags.to_csv('data/calls_with_flags.csv', sep=';', index=False)

# la siguiente pregunta nos dice de cómo este proceso se podria paralelizar en distintas máquinas
# partiria el diccionario customercalls en chunks de n clientes como map
# cada máquina ejecutando process_customercalls con su chunk sería el reduce
# finalmente un combine para obtener el dataset final

