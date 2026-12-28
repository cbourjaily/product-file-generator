# Product File Generator

A desktop application, written in Common Lisp, for building AbeBooks product files. Book records are entered through a graphical form, checked against the AbeBooks data specification, collected into a pending list, and exported as a single CSV product file ready for upload.

![Product File Generator](screenshot.png)

## Features

- **Record form** with all 28 AbeBooks fields, each with a "?" button explaining its character limit, accepted terms, and default behavior.
- **Validation** of required fields, maximum lengths, prices, years, and quantities, with a readable error report. Problems can be fixed, or overridden to add the record as is.
- **Automatic defaults** for empty fields, following AbeBooks behavior (quantity 1, product type "book"), and price formatting to two decimals with the $1.00 minimum applied.
- **Unique listing IDs**, generated for every record and stored so an ID is never issued twice.
- **Pending records** are saved after every change and restored on the next launch, so nothing is lost if the program closes before a file is generated.
- **CSV export** of all pending records into one timestamped product file, with the AbeBooks column headers in the required order.
- **Configurable output folder**, remembered between sessions, with an option to restore the default.

## Requirements

- [SBCL](https://www.sbcl.org/)
- [Quicklisp](https://www.quicklisp.org/)
- Tcl/Tk (the `wish` program), which LTK uses to draw the interface

On Debian/Ubuntu:

```
sudo apt install sbcl tk
```

The Lisp libraries ([LTK](http://www.peter-herth.de/ltk/), parse-float, and cl-csv) are downloaded by Quicklisp automatically the first time the program runs.

## Running

```
sbcl --non-interactive --load product-file-generator.lisp
```

The first launch takes longer while the libraries download and the code compiles.

To work on it from Emacs/SLIME, comment out the `(product-file-gui)` call at the bottom of `product-file-generator.lisp`, compile the file with `C-c C-k`, and start the program from the REPL:

```lisp
(in-package :product-file-generator)
(product-file-gui)
```

## Usage

1. **Add Records** opens the record form. Fill in the fields (title, price, description, binding, and condition are required) and click **Add Record**.
2. Repeat for as many records as needed. Each one is added to the pending list.
3. **Generate Product File** writes every pending record to a CSV file and clears the list.
4. **Edit File Path** changes where product files are saved.

## Files

| Location | Contents |
|---|---|
| `~/Documents/record-generator/` | Generated product files (default; configurable) |
| `~/.config/record-generator/saved-path.txt` | The chosen output folder |
| `~/.local/share/record-generator/db/ids.db` | Every listing ID issued |
| `~/.local/share/record-generator/db/pending-records.db` | Records waiting to be exported |

## Project Structure

| File | Purpose |
|---|---|
| `product-file-generator.lisp` | Main window, product file generation, program entry point |
| `record-generator.lisp` | Record form, validation, error reports, storage, ID generation |
| `data.lisp` | Record struct, field definitions, help text, validation rules, AbeBooks headers |

## Specification

Field names, limits, and accepted values follow the [AbeBooks required data structure](https://support.abebooks.com/selling/s/article/required-data-structure?language=en_US).

## Author

Christopher Vote
