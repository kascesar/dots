# -*- mode: sh; -*-

alias nano="nano -lET 4 "

##  bat
if command -v batcat &>/dev/null; then
    alias cat="batcat --style changes,header,rule,snip --theme 'Monokai Extended Origin' "
elif command -v bat &>/dev/null; then
    alias cat="bat --style changes,header,rule,snip --theme 'Monokai Extended Origin' "
fi

## exa (eza)
if command -v eza &>/dev/null; then
    alias ls="eza --icons --group-directories-first -l "
fi

## yazi
# Suelo olvidar el nombre de este complemento
# agrego el alias al que asocio el funcionamiento
alias files=y
alias folder=y

alias calibre-sync='rclone bisync Calibre:calibre ~/Calibre'

## chat-tts
# Lector en voz alta del chat de Twitch (servicio de usuario)
alias chat-on='systemctl --user start chat-tts'
alias chat-off='systemctl --user stop chat-tts'

## kill-work
# Cierra las aplicaciones de trabajo: Teams (flatpak teams-for-linux) y Outlook
# (aplicación web instalada en Brave Origin). Outlook no tiene proceso propio:
# corre dentro del proceso principal de Brave, que se reconoce por el --app-id
# con que lo abre el lanzador. Si Brave ya estaba abierto antes de abrir
# Outlook, la ventana de Outlook vive en ese proceso y cerrarla implica cerrar
# todo Brave.
kill-work() {
    flatpak kill com.github.IsmaelMartinez.teams_for_linux 2>/dev/null \
        && echo "Teams cerrado" || echo "Teams no estaba abierto"
    pkill -f -- '[-]-app-id=kedphpgifhlanjbllppakgjocbigckag' \
        && echo "Outlook cerrado" || echo "Outlook no estaba abierto"
}
