# Syllable Splitter

**English** | [Português](README.pt-BR.md)

A complete project for automatic syllable segmentation in Portuguese, implemented with Haskell on the backend and Elm on the frontend, using Bulma CSS via Elm-Bulma for a modern, responsive interface.

## Architecture

- **Backend (Haskell)**: REST API implemented with Servant, syllabification algorithms based on Portuguese phonetic rules, automated tests and a CLI.
- **Frontend (Elm + Elm Land + Elm-Bulma)**: responsive SPA, REST integration, Bulma visual components, error handling, adaptive layout and improved UX.

## Features

- ✅ Automatic syllable segmentation based on phonetic rules
- ✅ Support for compound words, hiatus and diphthongs
- ✅ REST API for integration
- ✅ Modern, responsive web interface (Bulma CSS)
- ✅ Elm-Bulma components for forms, buttons, notifications and layout
- ✅ Robust error handling and visual feedback
- ✅ Automated tests (backend)

## How to run

### Prerequisites

- Haskell/Cabal (for the backend)
- Node.js v18+ (for the frontend)
- Elm (installed automatically by elm-land)

### Running the full project

1. **Backend:**

   ```bash
   cd backend
   cabal run syllable-exe -- api
   ```

   The backend will be available at `http://localhost:8080`

2. **Frontend:**

   ```bash
   cd frontend
   npx elm-land server
   ```

   The frontend will be available at `http://localhost:1234`

   > **Tip:** The frontend uses Elm-Bulma for styling. Visual components (forms, buttons, notifications) are implemented with Bulma classes and Elm-Bulma helpers, ensuring responsiveness and a clean look.

### Testing the API

```bash
curl -X POST http://localhost:8080/syllabify \
   -H "Content-Type: application/json" \
   -d '{"text": "tecnologia aero-espacial"}'
```

### Using the web interface

Open `http://localhost:1234` and use the form to enter words or sentences. The result is shown with syllable separation, using Bulma tags for visual highlight. Error and loading notifications are displayed with Bulma colors and layout.

### Using the CLI

```bash
cd backend
cabal run syllable-exe -- "tecnologia aero-espacial"
```

## Usage examples

| Word          | Syllables          |
| ------------- | ------------------ |
| tecnologia    | tec-no-lo-gi-a     |
| aero-espacial | a-e-ro-es-pa-cial  |
| hiato         | hi-a-to            |
| computador    | com-pu-ta-dor      |
| silabificação | si-la-bi-fi-ca-ção |
| automação     | au-to-ma-ção       |

## Development

### Backend

```bash
cd backend
cabal build    # Build
cabal test     # Run tests
cabal run      # Run application
```

### Frontend

```bash
cd frontend
npx elm-land server    # Development server
npx elm-land build     # Production build
```

#### Visual development

- The frontend uses Elm-Bulma (surprisetalk/elm-bulma) for visual components.
- To create new components, use Bulma helpers or Bulma classes directly:

```elm
Html.div [ class "notification is-info" ] [ Html.text "Mensagem" ]
Html.button [ class "button is-primary" ] [ Html.text "Enviar" ]
Html.textarea [ class "textarea" ] []
```

- Notifications, buttons and forms follow the Bulma pattern for responsiveness and accessibility.
- To customize, see the [Bulma documentation](https://bulma.io/documentation/) and [Elm-Bulma](https://package.elm-lang.org/packages/surprisetalk/elm-bulma/latest/).

## Syllabification algorithm

The algorithm implements Portuguese phonetic rules including:

- **Open/closed syllable**: based on vowel position
- **Consonant clusters**: rules for consonant groups
- **Hiatus and diphthongs**: special handling for vowel sequences
- **Compound words**: correct splitting at hyphens
- **Special cases**: hiatus before NH, complex consonant clusters, phonetic exceptions

## Project structure

```
syllable/
├── backend/           # Haskell API
│   ├── src/Syllable/  # Source code
│   ├── test/          # Tests
│   └── syllable.cabal # Cabal configuration
│   └── dist-newstyle/build/x86_64-linux/ghc-9.10.1/syllable-0.1.0.0/doc/html/syllable/index.html # Haddock
├── frontend/          # Elm interface
│   ├── src/           # Elm code
│   ├── elm-land.json  # Elm Land configuration
│   └── elm.json       # Elm dependencies
└── .github/           # Documentation
```

## Documentation

- [Backend Haddock documentation (Haskell)](docs/haddock/index.html)

## Contributing

1. Fork the project
2. Create a branch for your feature (`git checkout -b feature/new-feature`)
3. Commit your changes (`git commit -am 'Add new feature'`)
4. Push to the branch (`git push origin feature/new-feature`)
5. Open a Pull Request

### Frontend contribution tips

- Use Bulma components to keep the visual pattern
- Test responsiveness and accessibility
- Document new components and pages
- Follow the Elm Land pattern for routes and pages

## License

This project is under the MIT license. See the `LICENSE` file for details.
