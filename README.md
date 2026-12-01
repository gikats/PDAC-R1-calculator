# Preoperative prediction of R1 resection in Pancreatic Ductal Adenocarcinoma

> **Demonstration build.** The regression coefficients currently in `app/app.R`
> are arbitrary placeholders used to test deployment. The application does not
> yet produce valid risk estimates.

An online calculator that estimates the probability of an R1 resection from
variables available **before** surgery. Developed alongside a retrospective
cohort study (2021–2025).

**Live calculator:** <!-- add the URL once Pages is live -->

---

## What it does

The user enters preoperative variables only — tumour size on CT, CA 19-9,
vascular contact vessel by vessel, and neoadjuvant therapy — and the estimated
probability of R1 updates immediately.

The NCCN resectability category is **derived automatically** from the vessel
findings rather than entered directly. Venous and arterial criteria are applied
separately, because the same contact angle means different things depending on
the vessel: smooth venous contact of 180° or less remains resectable, whereas
any SMA contact is already borderline.

The model itself uses the derived three-level category, which keeps the number
of degrees of freedom appropriate for the cohort size.

Immunohistochemical markers are deliberately excluded. They are postoperative by
nature and belong to a separate clinicopathological model.

---

## Repository structure

```
.
├── app/
│   ├── app.R              # the Shiny application
│   └── www/               # optional header image
├── R/
│   └── 01_validation.R    # model fitting, bootstrapped C-index, calibration
├── .github/workflows/
│   └── deploy.yml         # builds and publishes on every push to main
├── build.R                # optional local build of the static site
├── .gitignore
├── LICENSE
└── README.md
```

---

## Deployment

The site is built and published automatically by GitHub Actions on every push to
`main`. **No local R installation is required.**

One-time setup: **Settings → Pages → Source → GitHub Actions**.

The workflow compiles the app with `shinylive`, so R runs inside the visitor's
browser via WebAssembly. There is no server, and nothing the user types is
transmitted anywhere.

### Running locally (optional)

If R is installed:

```r
install.packages("shiny")
shiny::runApp("app")     # interactive
source("build.R")        # build the static site into docs/
```

---

## Entering the real coefficients

Everything that needs to change lives in **BLOCK 1** at the top of `app/app.R`.

1. Fit the final multivariable model.
2. Copy the `B` column of the *Variables in the Equation* table.
3. `Constant` → `INTERCEPT`; one `B_` constant per predictor.
4. Resectability status has three levels, so it contributes **two**
   coefficients (reference: resectable).
5. Update `CUTOFF` (Youden index), `AUC_TXT` and `N_TXT`.
6. Set `DEMO_MODE <- FALSE` to remove the warning banner.
7. Verify against the predicted probabilities from the statistical software for
   a few known cases before publishing.

If the number of resected locally advanced cases is small, consider collapsing
borderline and locally advanced into a single binary term; `B_LA` will otherwise
be unstable with a very wide confidence interval.

---

## Reporting

Reported in accordance with STROBE (observational studies) and TRIPOD
(prediction model development and validation).

---

## Copyright, terms of use and privacy

*Last updated: 1 December 2026*

### Copyright

© 2026 Ioannis Katsaros, MD, MSc, PhD. All rights reserved. The text, the
schematic illustration, the prediction model and the design of this application
are the intellectual property of the author (Greek Law 2121/1993; Directive
2001/29/EC). You may use the calculator for personal education and for
individual clinical reference. Reproduction, republication, adaptation or
commercial use of any part requires the prior written permission of the author.
Short excerpts may be quoted with full citation of the source.

The selection, arrangement and labelling of the variables, the derivation logic
and the application as a whole are also protected as a compilation and database
(Greek Law 2121/1993, art. 2 and art. 45A; Directive 96/9/EC). The author
reserves the rights to text and data mining, including use for training
artificial intelligence models (Directive (EU) 2019/790, art. 4(3)).

The source code is released separately under the MIT Licence and may be reused
with attribution. That licence covers the code only, not the illustration, the
model coefficients or the text of this section.

### Independent project

This is an independent, non-commercial research tool by the author. It is not an
official publication of, and is not endorsed by, any university, hospital,
professional society or medical-device company. The views expressed are the
author's own. It carries no advertising and is not sponsored.

### Terms of use

By using this calculator you confirm that you are a qualified healthcare
professional, a researcher or a student in a health discipline, that you are 18
or over, and that you accept these terms.

You may not present the output as a validated clinical decision support system,
embed the calculator in a clinical information system, resell access to it, or
modify it in a way that implies the author's endorsement. Automated bulk
querying is not permitted.

### Illustration

The anatomical schematic is an original work made for this application. It is a
simplified diagram, not a radiological or anatomical reference, and it is not a
copy or adaptation of a figure from any other publication. Anatomical
relationships were checked against the standard literature, which is cited as a
source and not reproduced. The illustration is the author's own original work.
It is **not** covered by the MIT Licence and may not be reused without his
written permission.

### Medical disclaimer

This tool is **not a medical device**. It has not been certified or approved by
any regulatory body for clinical use.

The output is a statistical estimate, not a diagnosis and not a treatment
recommendation. It does not replace clinical judgement, multidisciplinary team
discussion, supervised training, guidelines or institutional protocols. Using
this calculator does not create a doctor–patient relationship of any kind.
Decisions about an individual patient remain the responsibility of the treating
clinician, who accepts them. The author accepts no liability for decisions based
on the content of this application.

### Limits of the model

The model was developed on a retrospective single-centre cohort and has not been
externally validated. Its predictions may not transfer to other populations,
other imaging protocols or other pathology reporting practices.

Accuracy depends on how the input values were obtained. Measurements of tumour
size and of vascular contact are known to vary between radiologists, and that
variation is not reflected in the displayed probability.

### Use of artificial intelligence

Parts of the code and the schematic illustration were produced with the help of
AI tools, working from the cited literature and under the author's direction.
Every element was reviewed by the author, who is responsible for the content.

### Sources and third-party material

Resectability categories follow the criteria published in the NCCN Clinical
Practice Guidelines in Oncology for Pancreatic Adenocarcinoma. These criteria
are summarised in the author's own words and applied in adapted form for
research purposes; the original guideline remains the authoritative source and
belongs to its publisher. The National Comprehensive Cancer Network has not
reviewed, endorsed or approved this tool and is not affiliated with it. NCCN is
a trademark of its owner and is used here descriptively.

### Privacy

**No personal data are collected.** The application needs no account. It runs
entirely inside the visitor's browser: values typed into it are processed
locally and are never sent to a server, stored or shared. There is no
advertising and there are no tracking cookies.

The hosting provider may log technical access data, such as IP address and
browser type, for security. Web fonts are loaded from Google Fonts, which may
process the same technical information.

Because nothing is transmitted, no patient data leave the device on which the
calculator is used.

### Data availability

**No patient data are included in this repository.** This is a retrospective
study conducted under a waiver of informed consent; individual-level data cannot
be shared publicly. De-identified data may be available from the author on
reasonable request, subject to approval by the institutional ethics committee.

### Availability and liability

The calculator is provided "as is", without warranty of any kind. The author
does not guarantee uninterrupted availability and may change, update or withdraw
it at any time. The author accepts no liability for any loss or harm arising
from its use, from reliance on its output, or from any error in the underlying
model or code.

### Governing law

These terms are governed by Greek law. Any dispute falls under the jurisdiction
of the courts of Athens, Greece.

### Contact

For permissions, corrections or questions, use this repository's issue tracker.

### Changes

This section may be updated. Any new version will be posted here with a new
date.

---

## How to cite

> Katsaros I. Preoperative prediction of R1 resection in pancreatic ductal
> adenocarcinoma. Athens; 2026. Available at: <!-- add URL -->
> DOI: <!-- add Zenodo DOI -->
