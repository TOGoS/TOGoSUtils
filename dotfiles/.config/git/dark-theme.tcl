tk_setPalette \
    background #303030 \
    foreground #eeeeee \
    activeBackground #484848 \
    activeForeground #ffffff \
    disabledForeground #909090 \
    selectBackground #505050 \
    selectForeground #ffffff \
    insertBackground #ffffff

ttk::style theme create gitk-dark -parent clam -settings {
    ttk::style configure . \
        -background #303030 \
        -foreground #eeeeee \
        -fieldbackground #202020 \
        -troughcolor #202020 \
        -bordercolor #606060 \
        -lightcolor #484848 \
        -darkcolor #202020 \
        -selectbackground #505050 \
        -selectforeground #ffffff

    ttk::style map . \
        -background {disabled #303030 active #484848} \
        -foreground {disabled #909090}

    ttk::style map TCombobox \
        -fieldbackground {readonly #202020} \
        -foreground {readonly #eeeeee}
}
