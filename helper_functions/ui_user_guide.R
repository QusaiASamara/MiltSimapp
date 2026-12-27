# User Guide page
user_guide_ui <- function() {
    div(
      class = "guide-page",
      div(
        class = "guide-hero",
        h2("MiltSim User Guide", class = "mt-0"),
        p(
          "MiltSim provides a reproducible workflow for selecting a simulation population, assigning a population pharmacokinetic (PopPK) model, building one or more miltefosine dosing regimens, and comparing pharmacokinetic target attainment."
        ),
        p(
          class = "mb-0",
          "The recommended workflow is: population, PK model, reference regimen, comparator regimens, simulation, and then target-attainment and PK review."
        )
      ),

      div(
        class = "guide-callout guide-callout-warning",
        h4(icon("exclamation-triangle"), " Reference regimen", class = "mt-0"),
        p(
          class = "mb-0",
          tags$strong("Check which regimen is marked as the reference before you run a comparison."),
          " MiltSim uses the first regimen in the list as the benchmark for the comparison, and takes its treatment schedule to derive the default exposure limits. To change it, choose Set as reference next to another regimen."
        )
      ),

      div(
        class = "guide-section", id = "guide-population",
        h3("1. Select or import a population"),
        p(
          "Open ", tags$strong("Population"), " and select a predefined population or upload a CSV using the supplied template. Covariate ranges can be restricted before the population is loaded. For simulated populations, the seed can be fixed when reproducibility is required."
        ),
        div(
          class = "guide-table-wrap",
          tags$table(
            class = "table table-striped table-bordered table-sm",
            tags$thead(
              tags$tr(
                tags$th("Population"),
                tags$th("How it is generated / source"),
                tags$th("Recommended use")
              )
            ),
            tags$tbody(
              tags$tr(
                tags$td("Pediatric Eastern African Virtual VL Population"),
                tags$td(
                  "WHO/CDC growth-chart LMS distributions are adjusted to Eastern African VL anthropometry. The underlying VL demographic data were contributed by MSF (South Sudan and Ethiopia) and DNDi (Ethiopia, Kenya, Sudan and Uganda), as described by Mazariegos Herrera et al."
                ),
                tags$td("Pediatric VL simulations intended to represent the Eastern African target population.")
              ),
              tags$tr(
                tags$td("WHO Virtual Population"),
                tags$td(
                  "Generated from age- and sex-specific growth-chart LMS parameters with correlated weight and height. The in-silico population construction follows the approach of Wasmann et al. (2021), using WHO child growth standards and the corresponding adolescent growth-chart extension used in the application."
                ),
                tags$td("General pediatric simulations or comparison with the VL-adjusted population.")
              ),
              tags$tr(
                tags$td("Eastern African Virtual VL Population"),
                tags$td(
                  "Preloaded project population derived from the pooled Eastern African VL demographic source used in this work: MSF (South Sudan and Ethiopia) and DNDi (Ethiopia, Kenya, Sudan and Uganda)."
                ),
                tags$td("Analyses extending beyond the pediatric population.")
              ),
              tags$tr(
                tags$td("Female Eastern African Virtual VL Population"),
                tags$td(
                  "Preloaded female project population derived from the same pooled Eastern African VL demographic source."
                ),
                tags$td("Analyses for which a female-specific population is required.")
              ),
              tags$tr(
                tags$td("Imported population"),
                tags$td("User-provided age, sex, height and weight data using the MiltSim CSV template."),
                tags$td("External or study-specific populations.")
              )
            )
          )
        ),
        p(
          tags$strong("WHO-population generation reference: "),
          tags$a(
            "Wasmann RE et al. Constructing a representative in-silico population for paediatric simulations: Application to HIV-positive African children. Br J Clin Pharmacol. 2021;87:2847-2854.",
            href = "https://pmc.ncbi.nlm.nih.gov/articles/PMC8359354/",
            target = "_blank", rel = "noopener noreferrer"
          )
        ),
        p(
          tags$strong("Eastern African pediatric VL demographic source: "),
          tags$a(
            "Mazariegos Herrera A et al. Weight-band-based simplification of oral allometric miltefosine dosing in paediatric patients with visceral leishmaniasis. J Antimicrob Chemother. 2026;81:dkag014.",
            href = "https://pmc.ncbi.nlm.nih.gov/articles/PMC12828427/",
            target = "_blank", rel = "noopener noreferrer"
          )
        )
      ),

      div(
        class = "guide-section", id = "guide-model",
        h3("2. Select a pharmacokinetic model"),
        p(
          "In ", tags$strong("Model and regimens"), ", select a built-in PopPK model or upload a compatible NONMEM/mrgsolve model. The simulation settings allow interindividual variability (IIV), residual unexplained variability (RUV), simulation duration and output step size to be configured."
        ),
        tags$ul(
          tags$li(
            tags$strong("L. Verrest (2023): "),
            "Eastern African VL miltefosine/paromomycin PopPK model. ",
            tags$a("Source", href = "https://doi.org/10.1093/jac/dkad286", target = "_blank", rel = "noopener noreferrer")
          ),
          tags$li(
            tags$strong("Chu, W.-Y. (2024): "),
            "disease-specific PopPK model incorporating PKDL/VL differences. ",
            tags$a("Source", href = "https://doi.org/10.1093/infdis/jiae413", target = "_blank", rel = "noopener noreferrer")
          ),
          tags$li(
            tags$strong("Upload Own Model: "),
            "use the model upload/configuration workflow when evaluating an external model."
          )
        )
      ),

      div(
        class = "guide-section", id = "guide-regimens",
        h3("3. Build the reference regimen and comparator regimens"),
        p(
          "Select ", tags$strong("Add regimen"), " and define the regimen name, analysis type, dosing strategy, treatment schedule and, when relevant, a loading dose and missed doses from pill burden. The first regimen you save becomes the reference, and you can change it later with Set as reference."
        ),
        fluidRow(
          column(
            4,
            div(
              class = "guide-step",
              h5("Regular comparison"),
              p("Use for direct PK comparison of complete dosing regimens against the reference exposure limits.")
            )
          ),
          column(
            4,
            div(
              class = "guide-step",
              h5("Missed doses"),
                p(
                  "Switch on ", tags$strong("Let pill burden cause missed doses"), " to include adherence with either analysis type. For a candidate formulation, enter the proposed ", tags$strong("tablet strength (mg)"), ", for example 30 mg. Leave it empty to count tablets with the 50 mg and 10 mg strengths available today. With the switch off, every scheduled dose is taken."
                )
            )
          ),
          column(
            4,
            div(
              class = "guide-step",
              h5("Treatment shortening"),
              p("Use the loading-dose controls to define the initial higher-dose period and the subsequent maintenance schedule when evaluating shortened treatment strategies.")
            )
          )
        )
      ),

      div(
        class = "guide-section", id = "guide-strategies",
        h3("4. Dosing strategies"),
        tags$h4("Allometric FFM-based"),
        p(
          "This strategy individualizes the daily miltefosine dose using sex, body weight and height through fat-free mass (FFM). It is the recommended reference strategy for the project analyses. In MiltSim, patients below 30 kg receive an FFM-scaled dose; patients from 30 to <45 kg receive 100 mg/day and patients >=45 kg receive 150 mg/day."
        ),
        div(
          class = "guide-equation",
          HTML("Dose<sub>&lt;30 kg</sub> = round<sub>10 mg</sub>[150 &times; (FFM/53)<sup>0.75</sup>] mg/day")
        ),
        p(
          "The app calculates this algorithm directly. Dorlo et al. originally presented the same FFM-based clinical dosing concept as Table 4. The pediatric portion relevant to the <30 kg calculation is reproduced below for orientation; the full published table should be consulted when a clinical lookup table is required."
        ),
        tags$details(
          class = "guide-details",
          tags$summary("Dorlo et al. (2012), Table 4 - pediatric portion"),
          div(
            class = "guide-table-wrap",
            tags$table(
              class = "table table-bordered table-sm text-center",
              tags$caption(
                style = "caption-side: top;",
                "Total daily allometric miltefosine dose (mg) by body weight, sex and indicated height (cm). Blank cells were not tabulated in the source."
              ),
              tags$thead(
                tags$tr(
                  tags$th("Sex"), tags$th("Weight (kg)"),
                  tags$th("60"), tags$th("70"), tags$th("80"), tags$th("90"), tags$th("100"),
                  tags$th("110"), tags$th("120"), tags$th("130"), tags$th("140"), tags$th("150")
                )
              ),
              tags$tbody(
                tags$tr(tags$td("Male"), tags$td("9"),  tags$td("30"), tags$td("40"), tags$td("40"), tags$td("40"), tags$td("40"), tags$td("-"),  tags$td("-"),  tags$td("-"),  tags$td("-"),  tags$td("-")),
                tags$tr(tags$td("Male"), tags$td("12"), tags$td("40"), tags$td("40"), tags$td("40"), tags$td("50"), tags$td("50"), tags$td("50"), tags$td("-"),  tags$td("-"),  tags$td("-"),  tags$td("-")),
                tags$tr(tags$td("Male"), tags$td("15"), tags$td("-"),  tags$td("40"), tags$td("50"), tags$td("50"), tags$td("60"), tags$td("60"), tags$td("60"), tags$td("-"),  tags$td("-"),  tags$td("-")),
                tags$tr(tags$td("Male"), tags$td("20"), tags$td("-"),  tags$td("-"),  tags$td("50"), tags$td("60"), tags$td("60"), tags$td("70"), tags$td("70"), tags$td("70"), tags$td("-"),  tags$td("-")),
                tags$tr(tags$td("Male"), tags$td("25"), tags$td("-"),  tags$td("-"),  tags$td("-"),  tags$td("60"), tags$td("70"), tags$td("70"), tags$td("80"), tags$td("80"), tags$td("80"), tags$td("-")),
                tags$tr(tags$td("Female"), tags$td("9"),  tags$td("30"), tags$td("30"), tags$td("30"), tags$td("30"), tags$td("30"), tags$td("-"),  tags$td("-"),  tags$td("-"),  tags$td("-"),  tags$td("-")),
                tags$tr(tags$td("Female"), tags$td("12"), tags$td("30"), tags$td("30"), tags$td("40"), tags$td("40"), tags$td("40"), tags$td("40"), tags$td("-"),  tags$td("-"),  tags$td("-"),  tags$td("-")),
                tags$tr(tags$td("Female"), tags$td("15"), tags$td("-"),  tags$td("40"), tags$td("40"), tags$td("40"), tags$td("50"), tags$td("50"), tags$td("50"), tags$td("-"),  tags$td("-"),  tags$td("-")),
                tags$tr(tags$td("Female"), tags$td("20"), tags$td("-"),  tags$td("-"),  tags$td("50"), tags$td("50"), tags$td("50"), tags$td("60"), tags$td("60"), tags$td("60"), tags$td("-"),  tags$td("-")),
                tags$tr(tags$td("Female"), tags$td("25"), tags$td("-"),  tags$td("-"),  tags$td("-"),  tags$td("60"), tags$td("60"), tags$td("60"), tags$td("70"), tags$td("70"), tags$td("70"), tags$td("-"))
              )
            )
          ),
          p(
            tags$a(
              "Open the complete published Table 4 and source article",
              href = "https://pmc.ncbi.nlm.nih.gov/articles/PMC3393397/",
              target = "_blank", rel = "noopener noreferrer"
            )
          ),
          p(
            class = "small text-muted",
            "The published table is shown as the dosing reference. Administration frequency in MiltSim is defined by the regimen schedule; the project manuscript used once-daily reference dosing."
          )
        ),

        tags$h4("Allometric WB-based", class = "mt-4"),
        p(
          "This strategy replaces the complex FFM lookup with harmonized pediatric weight bands while aiming to preserve FFM-based exposure. MiltSim implements the unified daily dose from Mazariegos Herrera et al. (2026)."
        ),
        div(
          class = "guide-table-wrap",
          tags$table(
            class = "table table-striped table-bordered table-sm text-center",
            tags$caption(
              style = "caption-side: top;",
              "Table 1. Selected allometric weight-band doses (Mazariegos Herrera et al., 2026)."
            ),
            tags$thead(
              tags$tr(
                tags$th("Weight band (kg)"),
                tags$th("14-day selected dose (mg)"),
                tags$th("28-day selected dose (mg)"),
                tags$th("Final unified daily dose (mg)")
              )
            ),
            tags$tbody(
              tags$tr(tags$td("<6"), tags$td("20"), tags$td("20"), tags$td("20")),
              tags$tr(tags$td("6.00-9.99"), tags$td("30"), tags$td("30"), tags$td("30")),
              tags$tr(tags$td("10.00-14.99"), tags$td("40"), tags$td("50"), tags$td("50")),
              tags$tr(tags$td("15.00-19.99"), tags$td("60"), tags$td("60"), tags$td("60")),
              tags$tr(tags$td("20.00-24.99"), tags$td("70"), tags$td("70"), tags$td("70")),
              tags$tr(tags$td("25.00-29.99"), tags$td("80"), tags$td("80"), tags$td("80"))
            )
          )
        ),
        p(
          tags$a(
            "Open Mazariegos Herrera et al. (2026), Table 1",
            href = "https://pmc.ncbi.nlm.nih.gov/articles/PMC12828427/",
            target = "_blank", rel = "noopener noreferrer"
          )
        ),

        tags$h4("Conventional (mg/kg)", class = "mt-4"),
        p(
          "For patients below 30 kg, MiltSim applies the conventional 2.5 mg/kg/day dose rounded to the nearest 10 mg. Patients from 30 to <45 kg receive 100 mg/day and patients >=45 kg receive 150 mg/day. This option is useful as a conventional dosing comparator."
        ),

        tags$h4("Allometric Customized WB-based", class = "mt-4"),
        p(
          "Use this strategy to test user-defined weight bands and candidate doses. Specify the weight-band boundaries, the number of candidate doses per band and the candidate dose values. MiltSim simulates each candidate, counts upper- and lower-target violations, and identifies the dose with the lowest total number of target violations within the weight band."
        )
      ),

      div(
        class = "guide-section", id = "guide-targets",
        h3("5. How exposure targets are defined"),
        p(
          "If ", tags$strong("Use custom exposure limits"), " is not selected, the first saved reference regimen defines the limits. The upper exposure target is the 95th percentile of AUC from treatment initiation to the end of treatment (AUC0-EOT), and the lower efficacy target is the 5th percentile of time above EC90 (T>EC90). The intracellular EC90 used in the project is 10.6 microgram/mL."
        ),
        div(
          class = "guide-equation",
          HTML("Upper target: U<sub>AUC</sub> = Q<sub>0.95</sub>(AUC<sub>0-EOT, reference</sub>)")
        ),
        div(
          class = "guide-equation",
          HTML("Lower target: L<sub>T&gt;EC90</sub> = Q<sub>0.05</sub>(T&gt;EC90<sub>reference</sub>)")
        ),
        p(
          class = "small text-muted",
          "In the manuscript target-development analysis, the reference simulation was repeated 100 times and the median target across replicates was retained to reduce seed-dependent variability. In the interactive app, the default limits are derived from the first saved reference simulation in the active run."
        ),
        p(
          "Select custom limits only when the comparison is intended to use prespecified external targets rather than limits derived from the reference simulation."
        )
      ),

      div(
        class = "guide-section", id = "guide-selection",
        h3("6. Dose selection and PK target attainment"),
        p(
          "For every simulated individual, MiltSim evaluates two exposure violations: AUC0-EOT above the upper target and T>EC90 below the lower target. For a candidate dose in a weight band, let n", tags$sub("upper"), " be the number of subjects above the AUC target, n", tags$sub("lower"), " the number of subjects below the T>EC90 target and n", tags$sub("total"), " the total subjects evaluated."
        ),
        div(
          class = "guide-equation",
          HTML("Score<sub>WB</sub> = (n<sub>upper</sub> + n<sub>lower</sub>) / n<sub>total</sub>")
        ),
        p(
          "Candidate doses are ranked by the combined target-violation score. The preferred dose is the dose that minimizes the total target violations across the relevant weight band(s), giving equal importance to avoiding excessive AUC and insufficient T>EC90."
        ),
        p(
          "The app also reports target-specific attainment directly as the percentage of simulated individuals without an upper- or lower-target violation:"
        ),
        div(
          class = "guide-equation",
          HTML("TA<sub>AUC</sub>(%) = 100 &times; [1 - (&Sigma;n<sub>upper</sub> / &Sigma;n<sub>total</sub>)]")
        ),
        div(
          class = "guide-equation",
          HTML("TA<sub>T&gt;EC90</sub>(%) = 100 &times; [1 - (&Sigma;n<sub>lower</sub> / &Sigma;n<sub>total</sub>)]")
        )
      ),

      div(
        class = "guide-section", id = "guide-adherence",
        h3("7. Adherence and pill burden"),
        p(
          "The adherence component turns pill burden into missed doses. For a proposed scored single-strength formulation S (mg), the number of units required for a daily dose D is D/S. When no strength is given, MiltSim counts units with the 50 mg and 10 mg strengths available today, which is also what the reference simulation uses."
        ),
        div(
          class = "guide-equation",
          HTML("Candidate units/day: N<sub>candidate</sub> = D/S")
        ),
        div(
          class = "guide-equation",
          HTML("Reference units/day: N<sub>reference</sub> = floor(D/50) + (D mod 50)/10")
        ),
        tags$h4("How missed doses are simulated", class = "mt-4"),
        p(
          "This is the adherence analysis of the manuscript and Supplementary Results S3. The probability that individual i takes a scheduled dose is modeled with an inverse-logistic relationship:"
        ),
        div(
          class = "guide-equation",
          HTML("P(ADH<sub>i</sub>) = logit<sup>-1</sup>(&theta;<sub>0</sub> + &theta;<sub>1</sub>N<sub>i</sub>) = 1 / {1 + exp[-(&theta;<sub>0</sub> + &theta;<sub>1</sub>N<sub>i</sub>)]}")
        ),
        div(
          class = "guide-equation",
          HTML("&theta;<sub>0</sub> = 3.53; &theta;<sub>1</sub> = -0.34")
        ),
        div(
          class = "guide-equation",
          HTML("DoseTaken<sub>i,t</sub> ~ Bernoulli[P(ADH<sub>i</sub>)] &isin; {0,1}")
        ),
        p(
          "A value of 1 denotes a taken scheduled dose and 0 a missed dose. Missed doses are drawn for each individual from the seed of the run, so a run can be repeated, and they are removed from the simulated dosing history before the PopPK model is run. AUC0-EOT and T>EC90 are then calculated from the adherence-adjusted exposure and go through the same target-violation framework."
        )
      ),

      div(
        class = "guide-section", id = "guide-interpret",
        h3("8. Run the simulation and interpret the output"),
        tags$ol(
          tags$li("Confirm that the intended population has been loaded and that the desired PK model and variability settings are active."),
          tags$li("Confirm that the intended regimen is marked as the reference and that its treatment duration and dose schedule are correct."),
          tags$li("Add comparator regimen(s), including any custom weight bands, candidate doses, loading dose, or missed doses and proposed tablet strength."),
          tags$li("Leave custom exposure limits disabled to derive the 95th-percentile AUC and 5th-percentile T>EC90 targets from the reference, or enter prespecified limits if required."),
          tags$li("Select ", tags$strong("Run simulation"), ". The Results page opens when the run is complete."),
          tags$li("Review target attainment, weight-stratified exposure, PK profiles, proposed doses, and PK summary statistics. A regimen should not be selected solely from a population-level score if an individual weight band shows clinically important under- or overexposure."),
          tags$li("Use ", tags$strong("Download"), " on the Results page to save the result tables, the simulated datasets and the settings of the run.")
        )
      ),

      div(
        class = "guide-section", id = "guide-references",
        h3("References"),
        tags$ol(
          class = "guide-reference-list",
          tags$li(
            tags$a("Wasmann RE, Svensson EM, Walker AS, Clements MN, Denti P. Constructing a representative in-silico population for paediatric simulations: Application to HIV-positive African children. Br J Clin Pharmacol. 2021;87:2847-2854.", href = "https://doi.org/10.1111/bcp.14694", target = "_blank", rel = "noopener noreferrer")
          ),
          tags$li(
            tags$a("World Health Organization. WHO Child Growth Standards: Length/Height-for-Age, Weight-for-Age, Weight-for-Length, Weight-for-Height and BMI-for-Age: Methods and Development. 2006.", href = "https://www.who.int/publications/i/item/924154693X", target = "_blank", rel = "noopener noreferrer")
          ),
          tags$li(
            tags$a("Dorlo TPC, Huitema ADR, Beijnen JH, de Vries PJ. Optimal Dosing of Miltefosine in Children and Adults with Visceral Leishmaniasis. Antimicrob Agents Chemother. 2012;56:3864-3872.", href = "https://pmc.ncbi.nlm.nih.gov/articles/PMC3393397/", target = "_blank", rel = "noopener noreferrer")
          ),
          tags$li(
            tags$a("Mazariegos Herrera A, Karlsson MO, Svensson EM, Dorlo TPC. Weight-band-based simplification of oral allometric miltefosine dosing in paediatric patients with visceral leishmaniasis. J Antimicrob Chemother. 2026;81:dkag014.", href = "https://pmc.ncbi.nlm.nih.gov/articles/PMC12828427/", target = "_blank", rel = "noopener noreferrer")
          ),
          tags$li(
            tags$a("Verrest L, Roseboom IC, Wasunna M, et al. Population pharmacokinetics of a combination of miltefosine and paromomycin in Eastern African children and adults with visceral leishmaniasis. J Antimicrob Chemother. 2023;78:2702-2714.", href = "https://doi.org/10.1093/jac/dkad286", target = "_blank", rel = "noopener noreferrer")
          ),
          tags$li(
            tags$a("Chu W-Y, Verrest L, Younis BM, et al. Disease-Specific Differences in Pharmacokinetics of Paromomycin and Miltefosine Between Post-Kala-Azar Dermal Leishmaniasis and Visceral Leishmaniasis Patients in Eastern Africa. J Infect Dis. 2024;230:e1375-e1384.", href = "https://doi.org/10.1093/infdis/jiae413", target = "_blank", rel = "noopener noreferrer")
          ),
          tags$li(
            tags$a("Nachega JB, Parienti J-J, Uthman OA, et al. Lower Pill Burden and Once-Daily Antiretroviral Treatment Regimens for HIV Infection: A Meta-Analysis of Randomized Controlled Trials. Clin Infect Dis. 2014;58:1297-1307.", href = "https://doi.org/10.1093/cid/ciu046", target = "_blank", rel = "noopener noreferrer")
          )
        )
      )
    )
}
