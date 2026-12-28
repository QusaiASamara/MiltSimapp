# MiltSim

**Miltefosine dose optimization and population PK analysis**

MiltSim is an R Shiny application for model-informed dose optimization of
miltefosine in visceral leishmaniasis (VL). It simulates miltefosine exposure in
virtual patient populations under alternative dosing regimens and scores each
regimen against exposure targets, with particular attention to children.

## Features

The interface is a three-step workflow: **Population → Model and regimens → Results**.

- **Virtual populations.** WHO growth-standard children, Eastern African VL
  populations (children, all ages, female), or a covariate file of your own.
- **Population PK models.** Verrest et al. 2023 (VL) and Chu et al. 2024
  (VL and PKDL), both implemented in mrgsolve, or your own model, uploaded
  directly or converted from a NONMEM control stream.
- **Dosing strategies.** Conventional mg/kg, allometric fat-free-mass,
  weight-band, and customised weight-band dosing, with optional loading doses,
  treatment shortening, and a free-form daily schedule.
- **Adherence.** An optional component that derives tablet count from the dose
  and a tablet strength, and draws missed doses from a pill-burden–adherence
  relationship.
- **Target attainment.** Cumulative AUC and time above EC90 against limits taken
  from a reference regimen, or limits you set, summarised overall and by weight.
- **Relapse hazard.** A relative hazard surrogate derived from T>EC90
  (Dorlo et al. 2017, monotherapy PD model).
- **Downloads.** Result tables and simulated datasets as CSV, or the whole run
  as a ZIP with the settings used.

## Requirements

- R 4.1 or later
- A C++ toolchain, which mrgsolve needs to compile models
  (Rtools on Windows, Xcode command line tools on macOS, `build-essential` on Linux)

## Running the app

```sh
git clone https://github.com/QusaiASamara/MiltSimapp.git
cd MiltSimapp
```

Then, from R in that directory:

```r
shiny::runApp()
```

`global.R` loads the packages the app needs and installs any that are missing:
shiny, shinyjs, shinyWidgets, shinycssloaders, shinyAce, bslib, ggplot2, plotly,
dplyr, tidyr, stringr, magrittr, data.table, plyr, mrgsolve, DT, gt, kableExtra,
leaflet, htmltools, cowplot, fontawesome, conflicted, zip, devtools, and
nonmem2mrgsolve from GitHub.

## Citation

If you use MiltSim in your research, please cite the archived release:

> Samara, Q. MiltSimApp: A Shiny application for miltefosine dose optimization.
> Zenodo. https://doi.org/10.5281/zenodo.24486732

## Models and references

- Verrest L, et al. *J Antimicrob Chemother* 2023;78:2702.
- Chu W-Y, et al. *J Infect Dis* 2024;230:e1375.
- Dorlo TPC, et al. *Clin Infect Dis* 2017 (relapse hazard and miltefosine exposure).
- Mazariegos Herrera A, et al. *J Antimicrob Chemother* 2026;81:dkag014.

## Contributing

Issues and pull requests are welcome. Please describe what a change does to the
simulation results, if anything.

## License

MIT. See [LICENSE](LICENSE).
