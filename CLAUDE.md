- Main emacs is doom, its config is in .doom.d
- android emacs which is the start of my own personal emacs for android, lives at /android in a literate config
- Prefer literate org files that tangle to configs over just having config files
- when writing vanniliaemacs code, try and follow doom emac standards
- emacs lisp code for doom emacs goes in lisp standard gnu style lib/packages thats def not config goes into lisp/elisp/
- this is currently a desktop running nixos with flakes
- when making scripts ensure they are nixified if possible
- test your code extensivly
- query the user for use cases
- web search/crawling goes through the websearch meta MCP or `websearch` CLI (web-search skill): searx+yacy+brave fan-out, provider failures are notes not failures

## Discord reporting

Announce important work to Discord through the `discord-reporting` skill:
the start / milestone / finish loop via the `discord-report` wrapper over
the `discord-notify` webhook skill. Channel routing is declarative in the
global Prolog config
`${XDG_CONFIG_HOME:-~/.config}/discord-notify/routes.pl`
(`channel/2`, `notify_route/2`, `notify_policy/1`): consult it instead of
guessing a channel. Named webhooks live as 0600 files under
`~/.config/discord-notify/webhooks/` and are managed with the `/new-notify`
and `/notify` commands; `discord-notify status` lists them masked. Always
ask the user before notifying unless the user explicitly pre-authorized
that exact message. Never place webhook URLs, tokens, or private paths in
messages, repos, or logs.
