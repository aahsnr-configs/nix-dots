# Top 3 Agent Skills for Emacs Lisp & Emacs Configuration

These three skills cover distinct layers—idiomatic Emacs Lisp code quality, Emacs configuration and debugging, and live Emacs introspection—without duplicating instructions in your context window.

---

## 1. `emacs-lisp` (`jkitchin/skillz` / `jkitchin/knowhow`)
**Best for:** Writing idiomatic Emacs Lisp

Enforces Bozhidar Batsov's Emacs Lisp Style Guide, including lexical binding headers, package-prefixed public symbols, `defcustom`, autoload cookies, macro `declare` forms, docstrings, and graceful error handling. Beyond its 18.1 KB `SKILL.md`, it bundles a 10.6 KB `QUICK_REFERENCE.md` and four working `.el` templates (`library-functions.el`, `major-mode.el`, `minor-mode.el`, and `package-template.el`), and holds a Grade A (100/100) security scan on Skills Directory.

* **Install:**
  ```bash
  npx -y skills add jkitchin/skillz --skill emacs-lisp
  ```
  *(Alternatively installable via `jkitchin/knowhow`)*
* **Links:**
  * [Skills Directory Audit & Preview](https://www.skillsdirectory.com/skills/jkitchin-emacs-lisp)
  * [GitHub (`jkitchin/knowhow`)](https://github.com/jkitchin/knowhow)

---

## 2. `emacs-configuration-assistant` (`captainflasmr/ollama-buddy`)
**Best for:** Configuring and debugging Emacs

Fills the configuration gap that pure language-style skills skip, holding a Grade A rating on Skills Directory. Because `captainflasmr` maintains modular skills inside `.agents/skills/`, you can install just `emacs-configuration-assistant` and optionally add `elisp-debugging-guide` from the same repository without pulling in unrelated skills.

* **Install:**
  ```bash
  npx skills add https://github.com/captainflasmr/ollama-buddy --skill emacs-configuration-assistant
  ```
* **Links:**
  * [GitHub (`captainflasmr/ollama-buddy`)](https://github.com/captainflasmr/ollama-buddy)
  * [Skills Directory (`emacs-configuration-assistant`)](https://www.skillsdirectory.com/skills/captainflasmr-emacs-configuration-assistant)
  * [Optional Companion: `elisp-debugging-guide/SKILL.md`](https://github.com/captainflasmr/ollama-buddy/blob/main/.agents/skills/elisp-debugging-guide/SKILL.md)

---

## 3. `xenodium/emacs-skills` (`describe` + `emacsclient`)
**Best for:** Grounding the agent in your live Emacs instance

Instead of letting the agent guess APIs or keybindings from training data, the lightweight 25-line `describe` skill runs a bundled helper (`agent-skill-describe.el`) via `emacsclient --eval` to query your running Emacs instance across functions, variables, faces, key bindings, `apropos`, `info`, and `shortdoc` in a single call. Pair it with the repo's auto-activating `emacsclient` skill so the agent always targets your live daemon rather than spawning separate `emacs` processes.

> **Tip:** Since the repository also includes unrelated charting and macOS/Xcode skills, cherry-pick only the `skills/describe` and `skills/emacsclient` directories (plus `skills/open` or `skills/select` if you want direct buffer/region jumping) into your skills folder.

* **Install:**
  ```bash
  git clone --depth 1 https://github.com/xenodium/emacs-skills.git
  # Copy skills/describe and skills/emacsclient into your .agents/skills/ directory
  ```
* **Links:**
  * [GitHub (`xenodium/emacs-skills`)](https://github.com/xenodium/emacs-skills)
  * [`skills/describe/SKILL.md`](https://github.com/xenodium/emacs-skills/blob/main/skills/describe/SKILL.md)

---

## How They Work Together

Together, `xenodium`'s `describe` and `emacsclient` verify what actually exists in your installed Emacs environment, `emacs-configuration-assistant` handles init structure and troubleshooting, and `jkitchin`'s `emacs-lisp` keeps every generated snippet or package compliant with modern Elisp conventions.