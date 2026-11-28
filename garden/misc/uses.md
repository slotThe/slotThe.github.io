---
title: Uses This
date: 2026-09-12
---

Here is a list of the hard and software that I live in;
most of this should not really be a surprise to anyone who knows me.

# Hardware

+ Laptop: [TUXEDO Aura 14](https://www.tuxedocomputers.com/en/TUXEDO-Aura-14-Gen3.tuxedo)

  It's *fine*, but I kinda wish I'd gone for a [Framework](https://frame.work/) instead.
  Battery life after two years is already down by around 50%.
  Supported a local-ish company, I guess, which is something.

+ Keyboard: [Keyboardio Atreus](https://shop.keyboard.io/products/keyboardio-atreus)

  This keyboard is so good—and small enough that I can just carry it between my home and my work,
  meaning I can just have one and be happy.
  I've written a [review](/posts/atreus-review.html) about it at some point,[^2]
  in case you want to have a look.

+ Phone[^1]: [Fairphone 3](https://en.wikipedia.org/wiki/Fairphone_3)

  It's repairable!
  The [end of official support](https://support.fairphone.com/hc/en-us/articles/4402587214737-Fairphone-3-End-of-Sales) is upon us,
  but [LineageOS](https://lineageos.org/) still works…

+ Writing: [reMarkable](https://remarkable.com) 2

  I *adore* writing with pen and paper,
  but at some point the logistics of keeping swathes of possibly relevant information around essentially forever becomes too much.
  If I was more disciplined—and had much more time—I'd say if it isn't in [Org-roam] at the end of the week then it doesn't exist, but I'm not quite there yet.
  A no-nonsense electronic writing device that's not completely terrible to write on is a good middle ground, I think,
  although I still sometimes try to write more ephemeral notes (think, definitely in the bin by the end of the day) on regular paper.

# Software

Most of these programs are heavily configured.
My dotfiles are [freely available](https://codeberg.org/slotThe/dotfiles) on Codeberg.

+ OS: [NixOS](https://nixos.org/)
+ Window manager: [XMonad](https://xmonad.org/) ❤️

  The first open source project that I really worked on, and it's still something very close to my heart.
  Plus, it's hands down the best window manager I've ever used.

+ Terminal emulator: [ghostty](https://ghostty.org/)
+ Shell: [fish](https://fishshell.com/)

  Fish is such a joy to use.
  Since I already spend way too much time customising Emacs,
  I figured that having a shell that "just works" might be a good choice—and it was!

  Special shout out goes to eshell, which I also sometimes use in case extra Emacs integration is necessary.

+ LaTeX: [AUCTeX](https://www.gnu.org/software/auctex/) ([Emacs])
+ Mail: [notmuch](https://notmuchmail.org/) ([Emacs])
+ Notes: [Org-roam] ([Emacs])
+ To-Do: [Org](https://orgmode.org/) ([Emacs])
+ Calendar: [Org](https://orgmode.org/) ([Emacs])
+ RSS Reader: [elfeed](https://github.com/emacs-elfeed/elfeed) ([Emacs])
+ Coding: [Emacs](https://www.gnu.org/software/emacs/) ([Emacs])
+ Browser: [Firefox](https://www.firefox.com/)
+ Chat: [Matrix](https://matrix.org/), [Signal](https://signal.org/), [Telegram](https://telegram.org/)
+ Password Manager: [pass(1)](https://www.passwordstore.org/)
  * 2FA: [pass-otp](https://github.com/pass-extension/pass-otp)
+ VPN: [Mullvad](https://mullvad.net/)
+ Static site generator: [Hakyll](https://jaspervdj.be/hakyll/)

  Being just *so* comfy, it saved me from having to do the most cliché nerd-has-a-blog thing imaginable and writing my own SSG.[^3]

  People say that the abstractions are a little hard to grok,
  but after a short settling in period things feel pretty natural.
  The fact that
  [my hakyll config](https://codeberg.org/slotThe/website/src/branch/main/src/site.hs)
  is over 1000 lines is perhaps a bit horrifying to you,
  but all things (and lines of code) considered, I think it's still relatively simple.[^4]

+ Hosting: [Hetzner](https://www.hetzner.com)

  It comes for free with the domain, and the server is within the EU—what's not to like?

[Emacs]: https://www.gnu.org/software/emacs/
[Org-roam]: https://www.orgroam.com/

[^1]: Eww, I know. But try surviving in today's world without occasionally having access to a phone...
      Funnily enough, I don't think I've *ever* bought a phone myself.
      It's always just been hand-me-downs from—formerly—my parents, or—currently—my partner when they're getting new phones for themselves,
      for one reason or another.
      I can live with that, I think.

[^2]: Though the "review" mostly ended up as me being happy that [QMK](https://qmk.fm/) exists.

[^3]: One day, perhaps.
      Almost certainly in a completely impractable language.

[^4]: And, to be fair, only around 500 of those lines are code.
