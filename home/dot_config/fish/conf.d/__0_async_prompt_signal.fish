# Must load before __async_prompt.fish, which reads it when installing its handler.
# The plugin signals $fish_pid, which Rex reuses to exec a resumed program: SIGUSR1 would kill it, SIGURG is ignored by default.
set -g async_prompt_signal_number SIGURG
