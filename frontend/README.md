# Frontend - Syllable Splitter
>
> Built with [Elm Land](https://elm.land) 🌈

## Local development

```bash
# Requires Node.js v18+ (https://nodejs.org)
npx elm-land server
```

The frontend runs at `http://localhost:1234`.

**Note:** Make sure the Haskell backend is also running:

```bash
cd ../backend
cabal run syllable-exe -- api
```

The backend runs at `http://localhost:8080` and the frontend proxies `/api` requests to it.

## Features

- Web interface for syllable splitting
- Multi-line text support
- Clear display of results with syllables separated by hyphens
- Network and API error handling

## Deploying to production

Elm Land projects are most commonly deployed as static websites.

Please visit [the "Deployment" guide](https://elm.land/guide/deploying) to learn more
about deploying your app for free using Netlify or Vercel.
