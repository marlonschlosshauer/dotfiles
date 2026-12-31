---
name: emacs
description: when you need access to the users Emacs instance
---

# Emacs

The user writes code and coordinates with you in Emacs.

Run elisp in their active Emacs with:

```sh
emacsclient --alternate-editor=false --eval '…'
```

If emacsclient cannot find the socket or connect, tell the user to run `M-x server-start`. If they didn't ask for something involving Emacs, state why you need it.
