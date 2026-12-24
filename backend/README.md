# Syllable

A Haskell library for splitting Portuguese words into syllables using phonetic rules.

## Project status ✅

- ✅ Automatic syllable splitting implemented
- ✅ Complete REST API with Servant
- ✅ Working command-line interface
- ✅ Compound words with hyphens handled
- ✅ Punctuation ignored in input
- ✅ 100% Haddock documentation coverage
- ✅ Automated tests passing
- ✅ Clean build without compiler warnings
- ✅ Professional, well-documented code

## Features

- Automatically splits syllables in Brazilian Portuguese
- Supports accented and nasalized vowels
- Handles perfect consonant clusters (pr, br, tr, etc.)
- Exception system for irregular words
- Handles compound words with hyphens
- Ignores punctuation in input
- Command-line interface and REST API

## How to use

### As a library

```haskell
import Syllable.Core

case syllabify "palavra" of
    Right syllables -> print syllables
    Left error -> putStrLn $ "Erro: " ++ error
```

### As an executable

```bash
# Syllabify words
cabal run syllable-exe -- tecnologia "aero-espacial"

# Start the REST API
cabal run syllable-exe -- api
```

### As a REST backend

**Endpoint:** `POST /syllabify`

**Request:**

```json
{
  "text": "tecnologia aero-espacial, por exemplo!"
}
```

**Response:**

```json
{
  "results": [
    {
      "word": "tecnologia",
      "syllables": ["tec", "no", "lo", "gi", "a"]
    },
    {
      "word": "aero-espacial",
      "syllables": ["a", "e", "ro", "es", "pa", "ci", "al"]
    },
    {
      "word": "por",
      "syllables": ["por"]
    },
    {
      "word": "exemplo",
      "syllables": ["e", "xem", "plo"]
    }
  ]
}
```

The API ignores punctuation and processes every word in the text.

## Project structure

- `src/Syllable/Core.hs` - Main syllabification logic
- `src/Syllable/API.hs` - REST API with Servant
- `app/Main.hs` - CLI and backend startup
- `test/Spec.hs` - Automated tests

## Building and running

```bash
cabal build
cabal test
cabal run syllable-exe -- "exemplo"
cabal run syllable-exe -- api
```

## Syllabification rules implemented

1. **Maximal Onset Principle**: intervocalic consonants prefer the onset of the following syllable
2. **Cluster Preservation**: valid consonant groups (pr, br, cl, etc.) are kept together
3. **Hyphen handling**: compound words are syllabified correctly
4. **Special hiatus**: orthographic diphthongs before "nh" are treated as hiatus

## Dependencies

- Haskell with Cabal
- Servant for the REST API
- Hspec for tests
