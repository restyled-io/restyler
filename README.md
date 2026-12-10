# Restyler

The restyling process, as a CLI.

## Installation

### GitHub Actions

Use [restyled-io/actions/setup][setup-action].

[setup-action]: https://github.com/restyled-io/actions/tree/main/setup

### Binary

1. Choose a [release][releases]
1. Download and extract the appropriate `.tar.gz` asset
1. Move the extracted `restyle` onto `$PATH`

[releases]: https://github.com/restyled-io/restyler/releases

### DotSlash

1. Choose a [release][releases]
1. Download the `restyle` [DotSlash][] asset
1. Make it executable and move it onto `$PATH`

[dotslash]: https://dotslash-cli.com/

### From Source

1. Have a [Haskell Stack][stack] tool-chain
1. Clone the repository
1. Run `stack build --copy-bins`

[stack]: https://docs.haskellstack.org/en/stable/

## Usage

See [`restyle(1)`][restyle.1] and [`restyled.yaml(5)`][restyled.yaml.5].

[restyle.1]: https://restyled-io.github.io/restyler/man-pages/restyle.1
[restyled.yaml.5]: https://restyled-io.github.io/restyler/man-pages/restyled.yaml.5

### GitHub Actions

See https://github.com/restyled-io/actions#readme.

## Development

Requires [stack](https://docs.haskellstack.org/en/stable/README/).

```console
stack setup
stack build --fast --pedantic --test --file-watch
```

## LICENSE

This project is licensed AGPLv3. See [COPYING](./COPYING).

---

[CHANGELOG](./CHANGELOG.md)
