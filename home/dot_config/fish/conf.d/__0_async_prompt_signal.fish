# Named to load before __async_prompt.fish, which reads this when installing its handler (config.fish is too late).
# The plugin signals $fish_pid, where Rex's program resume execs the resumed program: SIGUSR1 would kill it, SIGURG is ignored by default.
set -g async_prompt_signal_number SIGURG
