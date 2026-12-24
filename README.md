# Análisis de datos y modelos de transporte

Soy Andrés David Pérez Yela, estudiante de último semestre de Ingeniería Civil en la Universidad Nacional de Colombia, con énfasis en tránsito y transporte. Estos son tres trabajos en R del curso Estadística Aplicada al Transporte.

Autores: Andrés David Pérez Yela y Deisy Daniela Usamag.

### [Generación de viajes por hogar, Bogotá](01_generacion_de_viajes_bogota)

Cuántos viajes hace un hogar en la hora pico de la mañana según ocupados, estudiantes, vehículos e ingreso. Se compararon cinco regresiones en 1.267 hogares que no se usaron para estimarlas. El mejor modelo explica el 37 % de la variación.

[![Viajes por hogar](01_generacion_de_viajes_bogota/graficos/fig_08_TendenciasClave.png)](01_generacion_de_viajes_bogota/generacion_de_viajes.R)

### [Heridos en siniestros viales por zona, Bogotá](02_heridos_en_siniestros_bogota)

Qué características de cada zona se asocian con más adultos mayores y niños heridos, 2019 a 2023. Se compararon cuatro modelos de conteo y el de mejor ajuste fue el binomial negativo inflado en ceros. El mapa de resultados está en [sig-mapas](https://github.com/andresdavidperezyela/sig-mapas).

[![Razón de tasas](02_heridos_en_siniestros_bogota/graficos/razon_tasas_adultos_mayores.png)](02_heridos_en_siniestros_bogota/modelos_de_conteo.R)

### [Elección de vehículo eléctrico, Colombia](03_eleccion_de_vehiculo_electrico)

Qué pesa al escoger entre un carro a gasolina, híbrido o eléctrico, con una encuesta en cinco ciudades. Son modelos logit multinomial, anidado y mixto, estimados en Apollo, y cinco escenarios de política pública.

[![Escenarios](03_eleccion_de_vehiculo_electrico/graficos/g17_escenarios_cuotas.png)](03_eleccion_de_vehiculo_electrico/2_modelos_apollo.R)

## Datos

Las bases son del curso y no se publican, por eso los códigos no corren sin ellas. Los resultados muestran asociación, no causa. Son trabajos académicos.
