# md2html

A Markdown to HTML converter written in Haskell. Built from scratch without any parsing libraries.

> **Note:** This project is under active development and not intended for production use.

## Features

- **Block elements:** headers, paragraphs, unordered lists, ordered lists, blockquotes (including nested), fenced code blocks
- **Inline elements:** bold, italic, inline code, links, images
- **Directory processing:** recursively converts `.md` files while preserving folder structure

## Usage

```bash
md2html -i <input-dir> -o <output-dir>
```

This finds all `.md` files in the input directory, converts them to `.html`, and writes them to the output directory with the same folder structure.

## Building

Requires [Stack](https://docs.haskellstack.org/).

```bash
stack build
```

## Testing

```bash
stack test
```

## Project structure

```
src/
  Parser.hs      -- Block type, block and inline parsing
  Renderer.hs    -- HTML rendering
app/
  Main.hs        -- CLI, file discovery, I/O
test/
  Spec.hs        -- HSpec tests
```

## License

AGPL-3.0 - see [LICENSE.md](LICENSE.md) for details.
