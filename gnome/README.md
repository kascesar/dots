# GNOME

Aspecto de vidrio líquido para GNOME Shell y para las aplicaciones GTK 4, con tema claro y oscuro.

`setup.sh` aplica estos archivos desde la raíz del repo, después de que `install-deps.sh` instala las extensiones.

| Archivo | Qué configura |
|---|---|
| `gtk.css` | Fondo transparente de las aplicaciones GTK 4. Se enlaza en `~/.config/gtk-4.0/gtk.css`. |
| `background-logo.dconf` | Logo de Fedora sobre el fondo de pantalla: archivo, opacidad, tamaño y posición. |
| `../popshell/blur-my-shell.dconf` | Efectos de vidrio de menús, barra superior, dock, carpetas y ventanas. |

## Extensiones

| Extensión | Función | Paquete en Fedora |
|---|---|---|
| Blur my Shell | Dibuja el vidrio detrás de los menús y las ventanas. | Se descarga desde extensions.gnome.org |
| Light Style | Usa menús claros cuando el tema del sistema es claro. | `gnome-shell-extension-light-style` |
| Background Logo | Muestra el logo de Fedora en el fondo de pantalla. | `gnome-shell-extension-background-logo` |

GNOME detecta una extensión nueva después de cerrar sesión y volver a entrar. `setup.sh` omite las extensiones que GNOME todavía no detecta, así que hay que ejecutarlo de nuevo tras entrar.

## Tema claro y oscuro

El botón "Estilo oscuro" de los ajustes rápidos alterna entre los dos temas. GNOME Shell mantiene los menús oscuros cuando el botón está apagado, aunque las aplicaciones estén en claro. Light Style cambia ese comportamiento para que los menús también sean claros.

Cada componente de Blur my Shell tiene un efecto para cada tema, y la extensión elige el que corresponde al tema de GNOME Shell. Los efectos se editan en la sección de pipelines de sus preferencias. Los menús, el dock, las carpetas y las ventanas comparten "Menús (vidrio líquido)" y su versión clara, por lo que un cambio en ese efecto los modifica a todos.

## Aplicaciones con vidrio

El vidrio aparece en las aplicaciones que cumplen dos condiciones: leen `gtk.css` y están en la lista de aplicaciones de Blur my Shell. La lista incluye `org.gnome.*`. Una aplicación GTK 4 fuera de la lista queda transparente y sin desenfoque; para corregirla hay que agregar su clase de ventana a la lista.

Las aplicaciones que no usan libadwaita, como Firefox, y normalmente las Flatpak conservan su fondo opaco.

## Guardar cambios

Los archivos `.dconf` son copias, no enlaces. Un cambio hecho en las preferencias de una extensión se pierde al ejecutar `setup.sh` si antes no se guarda en el repo:

```bash
dconf dump /org/gnome/shell/extensions/blur-my-shell/ > popshell/blur-my-shell.dconf
dconf dump /org/gnome/shell/extensions/background-logo/ > gnome/background-logo.dconf
```
