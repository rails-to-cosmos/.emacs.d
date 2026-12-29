# Wrike token refresh for Emacs

This is an Emacs Lisp replacement for the interactive refresh flow in `@wdt/auth-token-refresh` 1.2.1. It requires Emacs 28.1 or newer and no Node.js package. The implementation is in `src/wrike.el`, which `init.el` loads automatically.

Run `M-x wrike-connect` to connect to Cisco VPN and then refresh the tokens. The refresh flow shows where to issue each token, accepts token values through masked prompts, and lets you keep an existing value by pressing Return. It updates `~/.wrike.env` (or your chosen path) and the current Emacs process environment. The first run asks whether tokens are needed by GUI apps, terminal programs, or both. `wrike-token-refresh` is available from Lisp with an optional non-nil argument to choose the profile again.

During refresh, token status uses the JWT expiration claim when present. For opaque tokens, it uses the eight-hour lifetime for the AI Proxy and Wrike tokens; GitLab expiry remains unknown.

On macOS, the GUI and both profiles also call `launchctl setenv` and offer to restart Claude Desktop if it is running. The terminal and both profiles offer to add a source line to `~/.zshrc`. Source the env file in already-open terminals after a refresh.

Preferences and expiry state use the same `~/.config/wrike-tokens/{config,state}.json` files as the published CLI. Env and JSON writes use private file permissions. Existing unrelated lines in the env file are preserved.

The published 1.2.1 executable does not contain the Claude Desktop config patching described in its README, so this implementation follows the executable's token refresh behavior.

Run the tests with:

```sh
emacs -Q --batch -L src -l test/test-wrike.el -f ert-run-tests-batch-and-exit
```
