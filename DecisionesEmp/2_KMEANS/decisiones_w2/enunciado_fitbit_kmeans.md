# Análisis de clústeres de usuarios de Fitbit con k-means

## Contexto

El conjunto de datos `dailyActivity_merged` contiene información diaria recogida por dispositivos Fitbit sobre la actividad física de sus usuarios.

Fitbit, empresa de wearables propiedad de Google, desea comprender mejor los distintos perfiles de uso de sus dispositivos. Actualmente trata a todos los usuarios de forma similar, pero sospecha que existen segmentos claramente diferenciados en función de sus hábitos de actividad física.

## Utilidad del análisis

Identificar estos segmentos permitiría diseñar:

- Recomendaciones personalizadas de actividad física.
- Programas de fidelización.
- Planes de entrenamiento adaptados a distintos niveles.
- Campañas de marketing más efectivas.
- Estrategias para reducir el abandono del dispositivo.

## Tipo de problema

La empresa dispone únicamente de información sobre el comportamiento de los usuarios y no dispone de una variable objetivo que quiera predecir. Por tanto, nos encontramos ante un problema de **aprendizaje no supervisado**.

## Objetivo

Utilizar **k-means** para realizar un análisis de clústeres e identificar grupos homogéneos de usuarios de Fitbit a partir de sus patrones de comportamiento.

## Tareas

1. **Inspeccionar y describir los datos.**
2. **Seleccionar las variables** que se utilizarán en el análisis.
3. **Poner las variables en una escala común.**
4. **Elegir el número de grupos (`k`)** usando el método del codo.
   - Si este método no ayuda a tomar una decisión, investigar el método **Silhouette** y explicar brevemente cómo funciona.
5. **Ejecutar k-means** con el número de grupos elegido.
6. **Ilustrar las principales variables que distinguen entre los grupos** e interpretar las diferencias.
7. **Describir los grupos** obtenidos.
