<img src="www/img/logo_family_tree_lite_texture.jpg" align="right" width="75" alt="Family Tree Lite logo">

# Family Tree Lite

An interactive family tree viewer built with [Shiny](https://shiny.posit.co/). Upload a CSV with one row per person (and, optionally, a folder of photos) and the app draws the whole family as a clickable tree: people are colored by family branch, couples are joined, and children hang from their parents.

> The interface is available in **English** and **Brazilian Portuguese**: the **EN | PT** button in the top bar switches every label, chart, card and message, and the browser remembers the choice for the next visit. English is the default.

## Live app

The app is publicly available at **https://flaviaerius.shinyapps.io/family_tree_lite/**.

Nothing is stored on the server: the CSV and photos you upload live only in your browser session and are discarded when you close the app (see [Privacy](#privacy)).

## Features

- **Full-family overview** — every person as a circle, laid out by generation, colored by branch (`nucleus`), with partners and parent–child links drawn.
- **Loading data** — the CSV, the photo folder and the built-in example are all loaded from the start-up modal, which **Load data** (Carregar dados) in the top bar reopens at any time.
- **Search** — find a person by name; the sidebar shows their card (full name, birthday, photo, parents, partner).
- **Birthdays of the month** — a card pinned to the top of the sidebar lists the month's birthdays (family members and their current partners with a `birth_date`; ex-partners are left out, deceased people are shown in grey), with generation and nucleus; the arrows move to previous and next months, clicking a name opens their card, and × closes it.
- **Focused tree** — click a person's card to open a zoomed view with just that person, their parents, partner and children.
- **Click to explore** — clicking a circle in the overview fills the sidebar card, the same as searching.
- **Family analytics** — the **Analytics** (Análises) tab summarizes the family: number of people, generations and nuclei, mean age of living people, the youngest and oldest age in each nucleus (one dot per person inside a box in the nucleus color) (and age at death when `death_date` is filled in), % of women and men, people per generation and per nucleus, how many generations each nucleus spans, and the female/male ratio overall and per nucleus — grouped into a **Gender** and a **Generation** section. Only family members are counted — the founders (oldest generation) and their descendants; partners who married in and placeholders are left out.
- **Kinship** — the **Kinship** (Parentesco) tab takes two people (type part of a name and pick the full name) and says how they are related, both ways. In English it follows English naming: "mother", "great-aunt", "great-great-grandmother", "first cousin once removed", "half-sister", "stepmother", "mother-in-law", "brother-in-law"; relatives by marriage with no name of their own read as a possessive chain ("wife's nephew's wife"). In Portuguese it uses Brazilian everyday naming: "primo de primeiro grau", "tia-avó", "tataravó", "padrasto", "sogra", "cunhado", and a parent's first cousin is a "tio de segundo grau", a first cousin's child a "sobrinho de segundo grau". It also shows the common ancestors, the degree under the Civil Code (e.g. "collateral, 4th degree") and the path between the two people in the tree. In-laws and step-relatives come from the current `partner_name`; people who share a child but are not current partners show as ex-partners.
- **Generations from the tree** — the `generation` column is optional: empty cells (or the whole column left out) are computed from `mother_name`/`father_name` — a child is one generation below their mother and father — with partners, and people who had a child together, on the same generation. Generation 1 is the oldest person with a row of their own; a partner's ancestors are placed above the partner. Values already in the CSV are kept, and the load modal lists people whose generation doesn't match the tree.
- **Photos (optional)** — upload a folder of JPG/PNG files; each photo is cropped to a circle automatically. People without a photo show the initial of their name.
- **Missing parents handled** — a parent or partner named in the CSV who has no row of their own gets a placeholder so no branch is left dangling in the drawing. Placeholders are not searchable or clickable.
- **English or Portuguese** — the **EN | PT** button switches the whole app, including the charts and the in-app instructions, without losing the data already loaded. The choice is saved in the browser (`localStorage`). Your own data (names, nucleus names) is shown as written.
- **Built-in example** — the **Use example CSV** (Usar CSV exemplo) button in the start-up modal loads a sample family so you can try the app without preparing any data.

## Using the app

Click **How to use** (Como usar) in the upper right corner at any time to reopen the in-app instructions.

### 1. The input CSV

Comma-separated, UTF-8 encoded (so accents work), with these column names in the first row:

| Column         | Required | Description                                                                                          |
| -------------- | :------: | ---------------------------------------------------------------------------------------------------- |
| `name`         |   yes    | Full name. It is the key: it must be unique, and mother/father/partner are linked through it.        |
| `sex`          |   yes    | `M` or `F`.                                                                                          |
| `generation`   |    no    | Integer: `1` for the oldest generation, `2` for their children, and so on. Empty: computed from the tree (see below). |
| `nucleus`      |   yes    | Name of the family branch. Determines the person's color.                                            |
| `birth_date`   |   yes    | Date of birth, either full (`DD/MM/YYYY`) or just the year (`YYYY`). Full dates feed the birthdays.  |
| `short_name`   |    no    | How the name appears inside the circle. Empty: the first name is used.                               |
| `death_date`   |    no    | Date of death, also `DD/MM/YYYY` or `YYYY`. Empty: the person is considered alive.                   |
| `mother_name`  |    no    | Mother's full name, spelled exactly as in her own `name` cell.                                       |
| `father_name`  |    no    | Father's full name, same rule.                                                                       |
| `partner_name` |    no    | Partner's full name, same rule.                                                                      |
| `image_file`   |    no    | Photo file name including extension (e.g. `maria.jpg`).                                              |

Empty cells can be blank or `NA`.

If siblings share a mother who has no row of her own, write `placeholder_1` in `mother_name` for all of them (and `placeholder_2` for half-siblings with a different unknown mother, and so on).

Example:

```csv
name,sex,generation,nucleus,birth_date,short_name,death_date,mother_name,father_name,partner_name,image_file
Maria Cavalcante,F,1,Fundadores,12/03/1940,Maria,,,,Fulano da Silva,maria.jpg
Fulano da Silva,M,1,Fundadores,1938,Fulano,21/08/2010,,,Maria Cavalcante,fulano.jpg
Ana da Silva,F,2,Ramo Ana,09/07/1965,Ana,,Maria Cavalcante,Fulano da Silva,,ana.png
```

A larger sample lives in [tests/fixtures/family_sample.csv](tests/fixtures/family_sample.csv).

### 2. Photos (optional)

- Formats: JPG or PNG.
- Pick the **whole folder** at once, not file by file.
- File names must match the `image_file` column (case-insensitive).
- Square images with the face centered work best.
- Total upload size is capped at 60 MB (`shiny.maxRequestSize` in [global.R](global.R)).

## Privacy

Uploaded photos are written to a per-session temporary folder, cropped, embedded in the page as base64 images and deleted when the session ends. The CSV is read from the upload and kept in memory for the session only. The app does not persist or publish anything you upload.

## Running locally

### Requirements

- [R](https://cran.r-project.org/) 4.5
- [rv](https://github.com/A2-ai/rv), the R package manager used to pin dependencies ([rproject.toml](rproject.toml) and [rv.lock](rv.lock))

Install `rv`:

```sh
curl -sSL https://raw.githubusercontent.com/A2-ai/rv/refs/heads/main/scripts/install.sh | bash
```

### Setup

```sh
git clone git@github.com:flaviaerius/family_tree_lite.git
cd family_tree_lite

# Install the exact package versions from rv.lock into ./rv/library
rv sync
```

The project's [.Rprofile](.Rprofile) activates the `rv` library automatically, so start R from the project root.

### Run

```sh
R -e "shiny::runApp()"
```

Or, from an R session started in the project root, `shiny::runApp()`. The app opens at `http://127.0.0.1:<port>`. Click **Use example CSV** to see it working right away.

### Tests

The tests must be run from the `tests/` directory, and need a UTF-8 locale because the assertions contain accented characters:

```sh
cd tests
LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8 Rscript -e 'testthat::test_dir(".")'
```

## Running with Docker

The [Dockerfile](Dockerfile) builds on `rocker/r-ver:4.5`, installs `rv`, restores the locked packages and serves the app on port **8080** (the port Cloud Run expects).

```sh
docker build -t family-tree-lite .
docker run --rm -p 8080:8080 family-tree-lite
```

Then open <http://localhost:8080>.

## Deployment

The same image can be deployed to any container platform, including [Google Cloud Run](https://cloud.google.com/run). The repository also contains a `rsconnect/` folder from a previous [shinyapps.io](https://www.shinyapps.io/) deployment (it is git-ignored).

## Project layout

```
app.R                  UI and server
global.R               Libraries and global options (upload size limit)
R/
  load_family_csv.R    CSV parsing and validation
  placeholders.R       Adds rows for parents cited but missing from the CSV
  layout_overview.R    Tree layout for the whole family
  layout_focused.R     Tree layout for a single person
  plot_overview.R      Plotly figure for the overview
  plot_focused.R       Plotly figure for the focused tree
  person_card.R        Sidebar card for the selected person
  kinship.R            Kinship between two people (blood, spouses, in-laws)
  kinship_en.R         English kinship terms (great-aunt, first cousin once removed…)
  kinship_card.R       Result card for the Kinship tab
  generations.R        Generation computed from mother/father/partner links
  uploaded_images.R    Matches uploaded photos to people, per session
  crop_circle.R        Crops photos into circles
  images.R             Base64 image helpers
  help_modal.R         Start-up and "How to use" instructions modals
  i18n.R               English and Portuguese texts, tr() and plural/ordinal helpers
  colors.R, utils_*.R  Palettes and helpers
www/tree_scale.js      Scales labels with the browser zoom
www/i18n.js            EN | PT button: remembers the choice, swaps the fixed UI texts
tests/                 testthat suite and sample CSV
rproject.toml          rv project definition (R version, repositories, packages)
rv.lock                Locked package versions
```

## License

[MIT](LICENSE) © Flávia Eichemberger Rius
