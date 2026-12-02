# Intoducción a Python

# Daniel Fuertes
# Oscar Moreno
# Marc Torres

# 2-12-2026


# versión con Pandas DataFrames



# Testing en clase


our_dict = { # key-value pairs
    "One": 1,
    "Elefant": 33
}

print(our_dict["Elefant"])

# range(0,6,1) -> (start,stop, step)

for val in "string" :
    if val == "r":
        continue
    elif val == "n":
        break
    print(val)  # Imprime s, t, i, g antes de encontrar "n"

def a_function(param):
    return param * 2

print(a_function(5))  # Imprime 10

# numpy, pandas implementadas en código c muy eficientes
# scikit-learn implementada en código c muy eficiente para machine learning
# keras es muy fácil de utilizar para redes neuronales
# pytorch es el de facto estándard para redes neuronales

print("Vamos con numpy")

import numpy as np
import pandas as pd


escalar = np.array([1, 2, 3, 4, 5])

print(escalar.shape)

arr = np.array([[1, 2, 3], [4, 5, 6]])
print(arr)
print(arr.shape)

# apache airflow
# Es una plataforma para programar, monitorizar, automatizar y gestionar flujos de trabajo (workflows) de manera eficiente.

# dask
# Es una biblioteca para computación paralela en Python que permite trabajar con grandes volúmenes de datos de manera eficiente, similar a pandas pero distribuido.
# lo mas serio es usar pyspark

# pyspark
# Es una biblioteca para procesamiento distribuido de grandes volúmenes de datos, similar a Apache Spark pero con integración en Python.

# las excepciones en Python se manejan con try-except, no hay que propagar el error hacia arriba obligatoriamente

# anaconda es un gestor de entornos y paquetes para Python, es muy pesado y lento

# miniconda es más reducido y minimalista

# conda-forge o mini-forge es lo mismo pero aun mas minimalista

import pip
pip install virtualenv

