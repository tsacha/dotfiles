function get_color_scheme
    switch (uname)
        case Darwin
            # Runs at every shell start: defaults is much cheaper than spinning up osascript.
            if test "$(defaults read -g AppleInterfaceStyle 2>/dev/null)" = Dark
                echo dark
            else
                echo light
            end
        case Linux
            if set -q WSL_DISTRO_NAME; or set -q WSL_INTEROP
                if reg.exe query 'HKCU\Software\Microsoft\Windows\CurrentVersion\Themes\Personalize' /v AppsUseLightTheme 2>/dev/null | string match -q '*0x0*'
                    echo dark
                else
                    echo light
                end
            else if string match -q '*KDE*' -- "$XDG_CURRENT_DESKTOP"; and command -q kreadconfig6
                if kreadconfig6 --file kdeglobals --group KDE --key LookAndFeelPackage | string match -q '*dark*'
                    echo dark
                else
                    echo light
                end
            else if command -q gsettings
                if test "$(gsettings get org.gnome.desktop.interface color-scheme 2>/dev/null | string trim)" = "'prefer-dark'"
                    echo dark
                else
                    echo light
                end
            else
                echo light
            end
        case '*'
            echo light
    end
end
