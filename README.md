# Null Line

A pixel-art game that teaches data cleaning, wrangling and analysis by typing real Python, R and SQL. It runs on the phone and works offline once stored.

## Publish it and add it to an iPhone

1. Create a repository called `null-line`. It must be public, unless the account has GitHub Pro.
2. Open Settings, then Pages, and set Source to **GitHub Actions**.
3. On the Code tab, choose Add file, Upload files, and drag in everything from this folder, including `.github`. Commit.
4. When "Publish game" has a green check in the Actions tab, the game is at `https://YOUR-NAME.github.io/null-line/`

To update it, upload the changed files. The phone picks up a new version the next time it opens online, and shows it the time after that. Progress is kept.

First time on an iPhone: open the site in Safari, tap Share, then Add to Home Screen. Open it from the icon on Wi-Fi and wait for "Ready for offline".

Progress lives only on the phone. Removing the Home Screen icon erases it, so use "Save a copy" at the bottom of the map first.

## What is inside

- `www/js/lessons.js`: stations, tasks and sample answers
- `www/js/teach/`: the worked lessons behind the Tools button. After editing one, run `python3 tools/make-lessons.py` to refresh its results
- `www/js/data.js`: invented clinic tables, made by `tools/make-data.py`
- `www/js/answers.js`: answer tables, made by `npm run test` (needs Python with Playwright, and Chrome)
- `www/js/`: the game, pixel art, answer checker, engines and offline storage

R uses webR. Its tidyverse verbs come from poorman, a plain R copy of the main dplyr and tidyr functions, so `.by`, ggplot2 and rarer functions are missing. Python uses Pyodide with pandas 3. SQL uses SQLite (sql.js). Each keeps its own license.
