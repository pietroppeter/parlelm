# parlelm

an implementation of mastermind with 5 letter words on a constrained vocabulary with a UI
that might be inspired to something mentioned in this [article](https://www.404media.co/nytimes-files-copyright-takedowns-against-hundreds-of-wordle-clones/).

goal is to have in production version that can replace this (with changes in the UI, e.g. color changes) https://github.com/pietroppeter/wordle-it

![parlelm on a phone: board, archive and dark theme](docs/screenshot.png)

What it does:
- one word a day, the same for everybody: it changes at midnight UTC+1 (Italian standard time) all year round
- every match has its own shape as well as its own color, so telling the colors apart is not needed
- games are saved on the device, with statistics
- calendar with your past games, where you can also play the days you missed
- custom games: choose a word and send the link to a friend
- share the result of a game
- light and dark theme, on screen and physical keyboard

Started at [![Open Source Saturday](https://img.shields.io/badge/%E2%9D%A4%EF%B8%8F-open%20source%20saturday-F64060.svg)](https://www.meetup.com/it-IT/Open-Source-Saturday-Milano/)
Shared project by @pietroppeter (beginner in Elm and functional languages) and @akiross (code ninja that wants to put more Elm in production).

We also tried (on the first meetup) to have a NixOS based Elm setup with help by @kristoff-it but it did not work out.
In the end it is actually very simple to just setup elm with the installer.

## Building

You need [Node.js](https://nodejs.org), which installs the right versions of the Elm tools.

```
npm install
npm run build
```

Then serve the `static` folder, for example with `python3 -m http.server -d static`.

Every push to `main` is tested, built and published to GitHub Pages.

## Tests

The tests are in the `tests` folder and use elm-explorations/test and node-test-runner:

```
npm test
```

## Where things are

- `src/Main.elm`: state of the app and messages
- `src/View.elm` and `src/View/`: board, keyboard and dialogs
- `src/Word.elm` and `src/Game.elm`: matching and rules of the game
- `src/History.elm`: saved games and statistics
- `src/Calendar.elm`: days, months and when the word changes
- `src/Challenge.elm`: links of the custom games
- `src/Parole.elm`: the dictionary and the list of secret words
- `static/`: page, animations, font ([Bricolage Grotesque](https://github.com/ateliertriay/bricolage), OFL license) and `ports.js`, the bridge to the browser
