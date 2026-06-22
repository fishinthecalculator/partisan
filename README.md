# partisan

## Building from source

### Guix

To build with Guix you just need the `guix` command available on your system, then you can run:

```bash
guix build -f guix.scm
```

### Autotools

To use autotools you need at least the following dependencies:

- autoconf
- automake
- guile
- guile-arguments
- guile-fibers
- guile-json
- guile-parted
- make
- pkg-config

then you can run:

```bash
autoreconf -vif
./configure
make
```

## Guix channel

This repository is also a Guix channel, add it to your channel list to have access to the `partisan.git` package built from the latest commit of the `main` branch:

```scheme
(channel
  (name 'partisan)
  (url "https://codeberg.org/fishinthecalculator/partisan.git")
  (branch "main")
  ;; Enable signature verification:
  (introduction
    (make-channel-introduction
     "2a4fd1cac3dc14be08aaa1c81ef6e1baa027a856"
     (openpgp-fingerprint
      "50E1 7BE0 D210 C883 D675  3150 4A3D 07EF D05C 4045"))))
```

## Contributing

All contributions are welcome. If you have commit access, once you clone this repository, please remember to setup the authentication hook with

``` shell
guix git authenticate 2a4fd1cac3dc14be08aaa1c81ef6e1baa027a856 "50E1 7BE0 D210 C883 D675  3150 4A3D 07EF D05C 4045"
```

next runs can simply be:

``` shell
guix git authenticate
```

### Running the test suite

``` shell
make check
```

### Building the manual

``` shell
# Build the HTML manual
make html
```

## Licence

Unless otherwise stated all the files in this repository are to be considered under the GPL 3.0 terms.
