# defish.R: fully uninstall stockfishR, for testing a blank-slate install.
#
# Deletes everything stockfishR keeps in your user directories (engines
# installed by install_stockfish() live under "data"), then removes the
# package itself. Restart R afterwards, then confirm it is gone with the
# requireNamespace() check at the bottom (FALSE means uninstalled).

unlink(tools::R_user_dir("stockfishR", "data"),   recursive = TRUE) # Engines + data
unlink(tools::R_user_dir("stockfishR", "cache"),  recursive = TRUE) # Cache
unlink(tools::R_user_dir("stockfishR", "config"), recursive = TRUE) # Config

remove.packages("stockfishR")

# requireNamespace("stockfishR", quietly = TRUE) # Check if stockfishR is gone
