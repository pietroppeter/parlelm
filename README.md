# parlelm

an implementation of mastermind with 5 letter words on a constrained vocabulary with a UI
that might be inspired to something mentioned in this [article](https://www.404media.co/nytimes-files-copyright-takedowns-against-hundreds-of-wordle-clones/).

goal is to have in production version that can replace this (with changes in the UI, e.g. color changes) https://github.com/pietroppeter/wordle-it

![parlelm on a phone: board, archive and dark theme](docs/screenshot.png)

What it does:
- one word a day, the same for everybody: it changes at midnight UTC+1 (Italian standard time) all year round
- every match has its own shape as well as its own color, so telling the colors apart is not needed
- games are saved on the device, with statistics, also the ones brought from the old Parle
- calendar with your past games, where you can also play the days you missed, or play again a game that is over (the first one counts for the statistics)
- custom games: choose a word and send the link to a friend
- share the result of a game
- styles to choose and change at [parle.it/stile](https://parle.it/stile/)
- light and dark theme (the palette button has the themes and the link to the styles), on screen and physical keyboard

Started at [![Open Source Saturday](https://img.shields.io/badge/%E2%9D%A4%EF%B8%8F-open%20source%20saturday-F64060.svg)](https://www.meetup.com/it-IT/Open-Source-Saturday-Milano/)
Shared project by @pietroppeter (beginner in Elm and functional languages) and @akiross (code ninja that wants to put more Elm in production).

We also tried (on the first meetup) to have a NixOS based Elm setup with help by @kristoff-it but it did not work out.
In the end it is actually very simple to just setup elm with the installer.

## Styles

The page at `/stile/` is an editor, with a guide in Italian for whoever is not into this kind of things. The style is all in the address, and the game reads it from there:

- `?stile=hokusai` is a ready-made style: `munari`, `sottsass`, `carle`, `lionni`, `bruna`, `matisse`, `hokusai`, `kusama`, `tanaka`, `iwasaki`, `natale`, `capodanno`, `pasqua`, `ferragosto`, `halloween`, or `oggi` for the default one
- `colori`, `forme`, `carattere`, `trame` and `animazioni` take one part from another style: `?stile=munari&colori=hokusai&animazioni=carle`
- `tema=chiaro` or `tema=scuro` chooses the theme
- `chiaro.exact=0a7d5c` and `scuro.exact=0a7d5c` change one color, with the names of `src/Theme.elm`
- `forma.exact`, `forma.present`, `forma.missing`, `forma.typed` and `forma.key` change one shape, `font` the font
- `scopri`, `scrivi`, `rifiuta` and `vinci` change one animation, `velocita=150` their speed
- `sfondo.animato=1` or `0` moves the background or keeps it still, for the patterns in `MOTION` in `static/styles.js`
- `emoji=🌊🔴⬛` changes the emoji of the shared result (right place, wrong place, missing), `emoji=carle` takes them from another style
- `fine.1` to `fine.6` change the message for who wins with that number of guesses, `fine.persa` the one for who loses, where `PAROLA` becomes the word
- `link=no` leaves the link out of the shared result, `link=stile` adds the style to it. Challenges always have their link

The other parameters are in `NUMBERS` and `CHOICES` in `static/styles.js`. What is not valid is ignored, and without parameters the game has its usual look.

## Building

You need [Node.js](https://nodejs.org), which installs the right versions of the Elm tools.

```
npm install
npm run build
```

Then serve the `static` folder, for example with `python3 -m http.server -d static`.

Every push to `main` is tested, built and published to GitHub Pages.

## Tests

The tests are in the `tests` folder. Those of the game use elm-explorations/test and node-test-runner, those of the styles the test runner of Node:

```
npm test
```

## Where things are

- `src/Main.elm`: state of the app and messages
- `src/View.elm` and `src/View/`: board, keyboard and dialogs
- `src/Word.elm` and `src/Game.elm`: matching and rules of the game
- `src/History.elm`: saved games and statistics
- `src/Messages.elm`: messages at the end of a game
- `src/Sharing.elm`: emoji and link of the shared result
- `src/Calendar.elm`: days, months and when the word changes
- `src/Challenge.elm`: links of the custom games
- `src/Parole.elm`: the dictionary and the list of secret words
- `src/Theme.elm`: the default style, and the decoder of the others
- `static/styles.js`: the styles and how they are written in the address
- `static/stile/`: the style editor
- `static/`: page, `animations.css`, fonts of the styles (`fonts/README.txt`), font of the game ([Bricolage Grotesque](https://github.com/ateliertriay/bricolage), OFL license) and `ports.js`, the bridge to the browser
