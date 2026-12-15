dashboardF1 26.12: destacados, columnas propias, comparación de cinco y tarjetas emparejadas

Esta release deja destacar pilotos con un clic en su sigla y verlos en la comparación de vueltas (#3), que ahora compara hasta cinco coches del directo (#5). Live Timing, Pilotos y Constructores eligen y ordenan sus columnas, y Live Timing gana los sectores S1–S3 (#3, #5). En edición se meten y se sacan tarjetas, y dos tarjetas que se tocan se emparejan para redimensionarse juntas (#5, #6). Con el diferido, la cuenta de la derecha calla tras el fin de sesión (#3, #6), y cada release de GitHub sale sola con sus notas (#4).

## Destacados y comparación (#3, #5)

- **Cada sigla se pulsa** en Live Timing, Pilotos y Tyre Strategy para destacar a ese piloto; otra pulsación lo quita.
- **Lap Comparison toma a los destacados** con la marca «destacado», hasta su tope, y avisa de los que no caben.
- **Hasta cinco coches del directo**, cada uno con su vuelta; las trazas pintan los cinco, con la fila Δ de los dos primeros.

## Tablas (#3, #5)

- **«Columnas ▾»** ordena y cierra columnas en Live Timing, Pilotos y Constructores; se guardan con el layout.
- **Live Timing gana S1–S3**, tras Best Lap, con su color y su mejor marca.
- **El alto que sobra** en las tablas se reparte entre los bordes, el hueco bajo el título y cada fila.

## Tarjetas (#5, #6)

- **En edición, «+ Widget ▾»** mete una tarjeta donde cabe y su ✕ la saca; la última no se saca nunca.
- **El eslabón entre dos tarjetas que se tocan** las empareja: comparten la junta y su separador las redimensiona juntas. Las parejas se guardan como los grupos.

## Diferido y fin de sesión (#3, #6)

- **Con el diferido, la cuenta de la derecha calla** si la sesión acabó hace menos que el diferido.
- **Tras una bandera roja**, la cuenta de reanudación acepta una parte nueva, y la hora anunciada sale como « (anunciada)».

## Datos del directo (#3, #5)

- El backend sirve la radio de equipo del directo (`GET /api/radio`), todavía sin widget, y el feed trae los sectores, la radio y las posiciones.

## Releases (#4)

- Al empujar la etiqueta de una release, GitHub la publica sola con las notas que viven en el repositorio.
