dashboardF1 26.12 · Abu Dhabi: control de carrera y tiempo, en directo y de sesiones pasadas

Esta release suma dos widgets a la página: los avisos de dirección de carrera y el tiempo de la pista, los dos en directo y de
cualquier sesión pasada que se elija en el selector, y los dos siguiendo el diferido.

## Control de carrera (#1, #2)

- **Todos los avisos de dirección de carrera**, con su hora y su sesión, agrupados por tipo. En directo llegan del feed; de una
  sesión pasada, de FastF1.
- **La bandera blanca y negra cuenta como aviso de comisarios**, venga como bandera o solo como texto, y las vueltas devueltas van
  junto a las borradas.
- Sin avisos, el widget sale vacío y sin cabecera.

## Tiempo (#1, #2)

- **Las lecturas de la pista con su gráfica**, en directo y de una sesión pasada. La última hora del eje no se sale del borde.
- **En la banda, los datos que se elijan**: cada sitio recuerda los suyos en el navegador.
- La historia del directo se guarda en disco y empieza de cero al cambiar de sesión.

## Los dos widgets

- Piden la sesión elegida en el selector, o el directo si es la que está en pista, y respetan el diferido.

## Grabación de las sesiones

- Una grabación se da por cortada cuando su fichero lleva 50 s sin escribirse, contados desde la hora prevista de la sesión.
