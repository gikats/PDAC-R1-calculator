# =============================================================
#  Preoperative prediction of R1 resection in Pancreatic
#  Ductal Adenocarcinoma
#
#  Vascular involvement is entered vessel by vessel and the NCCN
#  resectability category is derived automatically. The MODEL uses
#  the derived category, not the raw contact angles.
#
#  app/
#   |-- app.R
#   \-- www/        (optional header image)
# =============================================================

library(shiny)

DEMO_MODE <- TRUE        # FALSE once the real coefficients are in

# =============================================================
#  BLOCK 1 - MODEL COEFFICIENTS
#  Replace with the B values from the "Variables in the Equation"
#  table of the final multivariable model. Values below are
#  PLACEHOLDERS and produce meaningless output.
# =============================================================

INTERCEPT <- -3.20       # Constant
B_SIZE    <-  0.0350     # per mm
B_CA199   <-  0.0009     # per U/mL
B_BR      <-  1.0500     # borderline resectable  (ref: resectable)
B_LA      <-  1.9000     # locally advanced       (ref: resectable)
B_NEOADJ  <- -0.7400     # neoadjuvant therapy

CUTOFF  <- 0.42

HEADER_IMAGE  <- NULL    # e.g. "header.jpg", placed in app/www/

# Shown in the footer so anyone can tell which version they are
# looking at. Bump BOTH whenever the model or the logic changes:
# an installed copy can stay one launch behind.
APP_VERSION <- "v1.0"
APP_UPDATED <- "1 December 2026"

# =============================================================
#  NCCN resectability logic
#  Venous and arterial criteria are deliberately asymmetric:
#  smooth venous contact of 180 degrees or less remains
#  resectable, whereas any SMA contact is already borderline.
# =============================================================

nccn_status <- function(loc, smv, sma, ca, cha) {

  # --- locally advanced ---
  if (smv == "unrec")                 return("LA")
  if (sma == "gt180")                 return("LA")
  if (ca  == "aorta")                 return("LA")
  if (loc == "head" && ca == "gt180") return("LA")
  if (cha == "extend")                return("LA")

  # --- borderline resectable ---
  if (sma == "le180")                 return("BR")
  if (ca %in% c("le180", "gt180"))    return("BR")
  if (cha == "contact")               return("BR")
  if (smv %in% c("gt180", "irreg"))   return("BR")

  "R"
}

risk <- function(size, ca199, status, neoadj) {
  b_s <- switch(status, "R" = 0, "BR" = B_BR, "LA" = B_LA, 0)
  lp <- INTERCEPT + B_SIZE * size + B_CA199 * ca199 + b_s + B_NEOADJ * neoadj
  1 / (1 + exp(-lp))
}

STATUS_LABEL <- c(R  = "Resectable",
                  BR = "Borderline resectable",
                  LA = "Locally advanced")
STATUS_COL   <- c(R = "#2F6B4F", BR = "#B07A24", LA = "#A1382F")

# =============================================================
#  Vessel colour coding
#    Arteries are always red, veins always blue.
#    A single amber highlight marks any vessel the tumour
#    touches; the degree of contact is not graded by colour.
# =============================================================

ART  <- "#C0392B"
VEIN <- "#3A6EA5"

HALO_NONE <- "none"
HALO      <- "#F0A830"

#  Vessel highlight
#    A single amber halo marks any vessel the tumour touches.
# =============================================================

# draws a vessel: the highlight underneath, then the vessel
# itself. Where two vessels cross, the one drawn later is in front.
vessel <- function(d, v, w) {
  halo <- if (v$halo == "none") "" else paste0(
    '<path d="', d, '" stroke="', v$halo, '" stroke-width="', w + 9,
    '" stroke-linecap="round" fill="none" opacity="0.5"/>')
  paste0(halo,
    '<path d="', d, '" stroke="', v$col, '" stroke-width="', w,
    '" stroke-linecap="round" fill="none"/>')
}

v_smv <- function(x) switch(x,
  none  = list(col = VEIN, halo = HALO_NONE),
  le180 = list(col = VEIN, halo = HALO),
  irreg = list(col = VEIN, halo = HALO),
  gt180 = list(col = VEIN, halo = HALO),
  unrec = list(col = VEIN, halo = HALO))

v_sma <- function(x) switch(x,
  none  = list(col = ART, halo = HALO_NONE),
  le180 = list(col = ART, halo = HALO),
  gt180 = list(col = ART, halo = HALO))

v_cha <- function(x) switch(x,
  none    = list(col = ART, halo = HALO_NONE),
  contact = list(col = ART, halo = HALO),
  extend  = list(col = ART, halo = HALO))

v_ca <- function(x) switch(x,
  none  = list(col = ART, halo = HALO_NONE),
  le180 = list(col = ART, halo = HALO),
  gt180 = list(col = ART, halo = HALO),
  aorta = list(col = ART, halo = HALO))

# =============================================================
#  Anatomical schematic
#  Anterior view, patient right on the viewer left.
#  Drawing order encodes depth:
#    IVC and aorta -> portal vein -> arteries -> splenic vein
#    -> the gland -> tumour
# =============================================================

draw_anatomy <- function(loc, size, smv, sma, ca, cha) {

  s_smv <- v_smv(smv); s_sma <- v_sma(sma)
  s_cha <- v_cha(cha); s_ca  <- v_ca(ca)
  ao <- identical(ca, "aorta")
  plain_a <- list(col = ART,  halo = HALO_NONE)   # not assessed
  plain_v <- list(col = VEIN, halo = HALO_NONE)

  r <- 12 + size * 0.55
  if (loc == "head") { tx <- 168; ty <- 160 } else { tx <- 310; ty <- 114 }

  paste0(
  '<svg viewBox="0 0 460 250" width="100%" style="display:block">',

  # ---- lobulated pancreatic parenchyma ----
  '<defs><pattern id="lob" width="12" height="9.5" patternUnits="userSpaceOnUse">',
  '<rect width="12" height="9.5" fill="#F5E6B4"/>',
  '<ellipse cx="6" cy="4.75" rx="4.2" ry="3" fill="#EEDBA0" ',
  'stroke="#D8C27C" stroke-width="0.7"/></pattern></defs>',

  # ---- inferior vena cava, immediately right of the aorta ----
  '<rect x="218" y="12" width="18" height="228" rx="9" fill="', VEIN,
  '" opacity="0.45"/>',

  # ---- aorta: highlighted only when the tumour involves it ----
  if (ao) paste0(
    '<rect x="244" y="8" width="32" height="236" rx="15" fill="', HALO,
    '" opacity="0.5"/>') else "",
  '<rect x="252" y="12" width="16" height="228" rx="8" fill="', ART,
  '" opacity="', if (ao) "1" else "0.45", '"/>',

  # ---- SMV / portal vein: in front of the IVC, immediately to
  #      the patient right of the SMA, then posterior to the
  #      hepatic artery on its way to the porta
  vessel("M224,238 L224,150 Q220,96 138,52", s_smv, 11),

  # ---- SMA: from the front of the aorta, immediately to the
  #      patient left of the SMV
  vessel("M252,104 L244,104 L244,238", s_sma, 9),

  # ---- coeliac trunk and its three branches ----
  vessel("M252,68 L236,64", s_ca, 9),
  vessel("M240,64 Q234,42 246,22", plain_a, 5),     # left gastric
  vessel("M236,64 Q300,50 374,72", plain_a, 7),     # splenic artery
  vessel("M236,64 Q216,58 196,54", s_cha, 8),       # common hepatic

  # ---- CHA divides into PHA and GDA. The GDA leaves at the
  #      upper border of the duodenum and descends in the groove
  #      between head and neck, anterior to the gland
  vessel("M196,54 Q174,44 150,34", s_cha, 7),
  vessel("M196,54 Q196,90 186,124 Q180,150 184,176", plain_a, 6),

  # ---- splenic vein: anterior to the aorta and the SMA on its
  #      way to the confluence, but behind the gland
  vessel("M374,120 Q300,138 230,152", plain_v, 9),

  # ---- pancreas ----
  '<g fill="url(#lob)" opacity="0.78" stroke="#C09F4E" stroke-width="1.8">',
  '<path d="M200,126 Q262,102 322,96 Q364,92 392,84 L396,110
            Q364,120 322,132 Q262,138 204,170 Z"/>',
  '<ellipse cx="168" cy="160" rx="46" ry="38"/>',
  '</g>',

  # ---- tumour ----
  '<circle cx="', tx, '" cy="', ty, '" r="', round(r, 1),
  '" fill="#20283A" opacity="0.85"/>',

  '</svg>')
}

# =============================================================
#  THE MASTHEAD MARK
# =============================================================
#  The drawing is written straight into the page instead of being
#  loaded from mark.svg. shinylive keeps a service-worker cache of
#  the application, and that cache can hand the browser an old copy
#  of a file in www/ long after the file itself has changed. An
#  inline drawing is part of the page, so it can never go stale.
#
#  Do not edit the line below by hand. To change the mark, replace
#  app/www/mark.svg (which the two static pages still use) and paste
#  its contents here in the same single-quoted form.

MARK_SVG <- '<svg class="mark" aria-hidden="true" focusable="false" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 584 280"><path d="M66.8,276.0C59.7,274.8 51.6,270.7 46.1,265.5C41.2,260.9 36.0,252.3 36.0,248.9C36.0,247.7 34.4,246.4 31.5,245.1C29.0,244.0 24.3,240.5 21.1,237.3C14.4,230.6 12.0,224.8 12.0,215.6C12.0,210.8 11.5,208.7 9.6,205.9C3.5,196.9 2.4,184.1 7.0,175.0C8.8,171.4 9.3,168.7 9.4,161.0C9.5,153.0 10.0,150.6 12.3,145.6C15.8,138.1 21.1,130.9 25.3,128.0C28.1,126.1 28.9,124.7 29.9,119.9C31.2,113.2 37.3,103.5 42.8,99.2C44.8,97.6 48.8,95.1 51.5,93.7C55.4,91.8 56.8,90.4 57.8,87.6C58.6,85.5 61.9,81.0 65.2,77.5C75.3,66.7 87.1,60.9 101.9,59.4C108.3,58.8 110.1,58.2 114.9,54.8C123.2,49.0 131.3,46.8 144.0,47.1C152.6,47.3 155.5,46.9 160.0,45.2C166.8,42.5 177.4,42.4 184.5,44.8C189.4,46.5 189.6,46.5 196.0,44.1C204.1,41.2 218.4,40.2 226.1,42.0C229.1,42.7 234.3,44.5 237.7,46.0C243.1,48.5 244.4,48.7 248.2,47.8C254.0,46.5 266.5,47.4 271.5,49.6C274.5,50.9 277.8,51.2 284.6,51.1C290.5,50.9 295.1,51.4 298.0,52.4C302.0,53.8 302.6,53.7 306.1,51.9C316.1,46.8 333.5,45.7 344.1,49.5C348.6,51.0 348.9,51.0 356.6,48.4C367.4,44.8 378.1,44.2 387.9,46.8L395.3,48.7L400.6,46.0C408.5,41.8 418.3,40.4 428.6,41.8L437.0,43.1L441.5,40.0C449.9,34.2 463.1,31.1 472.1,32.8C476.0,33.5 477.0,33.4 479.1,31.7C483.5,28.2 490.7,25.1 497.0,24.1C500.5,23.5 503.7,23.3 504.2,23.6C504.7,23.9 506.6,22.8 508.6,21.1C513.9,16.4 519.5,13.9 526.9,13.1C531.6,12.6 534.6,11.6 537.4,9.7C546.1,3.7 560.0,2.4 568.6,6.8C586.1,15.7 583.7,40.3 564.0,54.1C560.7,56.5 558.0,59.1 558.0,59.9C558.0,63.0 553.2,71.6 549.5,75.2C547.4,77.2 544.0,79.8 541.8,80.9C538.9,82.3 537.2,84.1 535.4,87.9C532.3,94.1 525.4,100.4 519.2,102.5C516.6,103.4 513.8,104.6 513.0,105.1C506.8,108.8 501.3,111.1 497.4,111.7C493.4,112.2 492.7,112.7 490.8,116.3C486.0,125.7 471.0,136.0 459.8,137.5C456.0,138.0 453.5,139.1 451.0,141.3C445.0,146.5 437.5,149.3 428.0,149.8C420.8,150.2 419.0,150.6 416.6,152.7C406.9,160.8 390.2,164.7 377.2,161.9C372.3,160.9 372.1,160.9 366.9,164.9C360.2,170.0 349.6,174.5 340.6,176.1C330.4,177.8 315.0,176.8 306.9,173.8L300.3,171.4L297.4,173.7C291.1,178.7 277.9,181.0 269.2,178.7C263.9,177.3 263.7,177.3 258.2,180.1C247.5,185.6 234.6,186.3 222.0,182.0L215.8,179.9L212.4,182.5C207.7,186.1 201.5,188.6 195.5,189.5C192.8,189.9 189.6,191.0 188.5,192.0C184.8,195.3 177.9,198.3 172.2,198.9C167.1,199.4 166.6,199.7 165.9,202.4C165.4,204.0 163.7,207.0 162.1,209.1C159.2,212.6 159.1,213.1 160.0,217.8C161.2,224.1 159.4,233.0 155.7,239.3C152.2,245.2 144.6,251.3 138.7,252.9C135.2,253.9 134.0,254.8 133.5,256.7C132.5,260.7 124.4,268.6 118.7,271.0C112.1,273.9 101.9,274.7 96.5,272.7C92.8,271.4 92.2,271.5 87.5,273.6C81.7,276.2 73.5,277.1 66.8,276.0ZM85.2,266.4C87.0,265.5 89.2,264.1 90.0,263.4C91.4,262.3 92.2,262.4 95.9,264.2C107.8,270.1 125.8,262.5 127.7,250.6C128.1,247.8 128.7,247.0 130.4,247.0C143.4,247.0 155.7,230.8 152.4,218.2C151.8,216.3 151.1,216.0 146.9,216.0C140.6,216.0 140.2,213.6 146.2,211.8C151.5,210.2 157.5,204.3 158.9,199.5C159.6,196.8 159.5,194.9 158.4,191.8C157.6,189.5 157.3,187.3 157.8,186.8C158.2,186.4 160.2,187.1 162.2,188.5C168.9,193.0 179.7,191.0 184.9,184.4C186.8,182.0 187.7,181.7 192.1,181.9C201.0,182.3 210.1,176.6 212.4,169.2C213.4,166.3 215.4,166.4 216.8,169.6C218.6,173.4 226.0,176.3 235.6,176.8C245.4,177.3 253.5,175.3 258.4,171.0C262.4,167.4 262.5,167.4 267.5,170.0C275.6,174.1 289.3,171.7 296.1,164.9C300.3,160.7 301.7,160.2 302.6,162.4C303.5,164.7 312.6,168.0 321.3,169.2C337.0,171.2 354.0,166.3 364.7,156.6L370.0,151.8L375.1,153.5C383.1,156.2 395.9,155.2 404.2,151.3C407.7,149.6 412.2,146.9 414.1,145.2C417.4,142.3 418.0,142.1 423.1,142.7C426.9,143.1 430.5,142.7 434.5,141.5C440.3,139.9 448.1,135.3 449.7,132.6C450.1,131.9 453.4,130.9 457.0,130.3C460.6,129.7 465.8,128.2 468.5,126.9C474.7,124.0 482.9,116.0 485.8,109.9C488.0,105.4 488.2,105.3 493.6,104.6C499.5,103.9 503.8,102.1 508.2,98.5C509.6,97.3 512.7,96.0 514.9,95.6C520.6,94.7 527.3,88.5 529.8,81.7C531.5,77.4 532.3,76.4 535.5,75.3C543.8,72.4 550.0,64.9 550.0,57.7C550.0,54.6 550.6,53.9 555.9,50.6C563.7,45.8 568.7,39.9 570.6,33.1C574.5,19.9 567.7,11.4 553.8,12.3C547.0,12.7 538.5,16.5 537.3,19.6C537.0,20.6 535.1,21.0 531.3,21.0C523.4,21.0 518.6,22.7 513.3,27.4C509.0,31.2 508.2,31.5 502.5,31.6C495.6,31.7 486.4,35.3 481.8,39.6C479.3,42.1 479.0,42.1 473.4,41.0C463.2,38.9 450.9,42.0 443.1,48.6L438.9,52.2L432.5,50.5C422.5,47.8 412.9,48.7 403.4,53.5L395.8,57.2L390.6,55.5C383.7,53.3 371.3,52.4 365.3,53.9C362.7,54.5 357.9,56.2 354.8,57.7L349.1,60.3L343.8,58.0C333.3,53.4 317.9,54.3 307.5,60.0L302.5,62.7L298.5,60.9C292.7,58.3 286.5,57.6 280.6,58.9C275.8,60.0 275.0,59.9 269.6,57.4C263.2,54.5 253.1,53.8 246.7,55.9C243.3,57.0 242.5,56.9 235.8,53.6C222.6,47.2 207.7,46.8 195.5,52.5C189.3,55.5 189.2,55.5 184.9,53.2C182.4,51.9 179.1,51.5 172.0,51.5C163.4,51.5 162.1,51.8 157.7,54.3C155.1,55.8 152.6,56.8 152.1,56.5C151.6,56.2 148.8,55.5 145.9,55.0C136.0,53.1 120.9,57.8 115.3,64.4C112.9,67.2 112.4,67.4 106.6,67.2C89.8,66.5 69.0,78.8 64.3,92.2C62.6,96.8 62.1,97.4 56.4,100.0C44.9,105.2 37.0,115.3 37.0,124.7C37.0,128.6 36.6,129.2 33.1,131.4C28.3,134.4 22.7,141.0 19.9,146.7C17.3,152.0 16.3,161.6 17.9,166.1C18.9,169.0 18.7,169.8 16.6,172.9C13.0,178.1 11.8,181.8 11.8,188.1C11.7,194.6 14.3,201.0 18.9,205.4C21.5,207.9 21.7,208.5 20.8,211.2C18.4,218.0 22.6,229.3 29.5,234.5C31.3,236.0 35.0,238.0 37.7,239.0C42.2,240.7 42.5,241.0 43.1,245.2C44.7,255.9 53.7,264.9 65.7,268.0C70.9,269.3 81.2,268.4 85.2,266.4ZM51.0,231.9C50.4,222.3 50.5,206.2 51.1,202.5C51.6,199.8 53.7,194.1 55.7,190.0C59.0,183.6 59.5,181.6 59.5,176.0C59.4,171.3 58.8,168.3 57.2,165.2C53.3,157.8 51.7,149.8 52.9,143.4C54.0,137.4 58.8,127.9 61.0,127.2C62.4,126.7 62.4,126.9 58.9,136.5C56.0,144.7 56.6,152.2 61.0,161.5C62.8,165.4 64.5,170.6 64.8,173.2C65.0,175.9 65.4,178.0 65.6,178.0C66.7,178.0 81.1,167.2 84.8,163.6C94.3,154.6 96.2,147.7 93.0,134.4C90.5,124.3 90.8,118.6 94.0,111.3C96.6,105.4 100.1,100.8 104.6,97.4C109.6,93.6 109.9,95.1 105.2,100.7C96.7,110.8 94.3,121.1 97.9,132.8C99.0,136.7 100.0,141.4 100.0,143.4L100.0,147.1L105.2,143.1C111.1,138.8 118.4,134.9 124.5,133.0C132.5,130.5 137.9,122.6 138.0,113.4C138.0,104.2 143.5,92.0 147.6,92.0C148.6,92.0 148.2,93.5 145.9,97.6C143.1,102.4 142.7,104.2 142.5,111.9C142.3,117.0 141.5,122.2 140.6,124.5C139.7,126.5 139.0,128.4 139.0,128.5C139.0,128.6 141.1,128.3 143.8,127.8C167.2,123.0 184.6,113.0 188.1,102.1C191.4,92.0 197.0,84.9 204.6,81.2C208.7,79.3 210.5,80.5 207.0,82.9C199.1,88.1 196.0,92.3 193.3,101.4C192.5,104.2 191.0,107.8 190.0,109.5L188.1,112.5L194.7,112.2C198.3,112.0 205.6,112.6 210.8,113.5C222.6,115.7 232.0,115.1 241.8,111.7C250.5,108.7 253.6,106.2 258.8,98.3C263.3,91.5 270.2,86.2 275.5,85.3C279.9,84.6 280.0,85.5 275.8,87.6C271.1,89.9 265.2,95.8 262.8,100.5C261.7,102.7 260.1,105.2 259.3,106.1C258.0,107.6 258.5,107.8 264.7,108.5C268.4,108.9 275.3,110.1 280.0,111.2C290.4,113.7 300.7,113.2 309.5,110.0C317.3,107.1 321.5,103.8 325.0,98.1C329.5,90.8 331.9,88.2 336.3,85.6C345.7,80.2 348.2,81.6 339.6,87.3C336.0,89.7 333.2,92.6 331.4,95.7C330.0,98.3 327.9,101.7 326.8,103.2L324.9,106.0L329.9,106.0C332.6,106.0 338.5,106.7 343.1,107.6C364.0,111.6 383.8,105.3 390.1,92.7C393.3,86.4 396.7,82.2 400.1,80.4C404.9,78.0 404.7,79.5 399.8,84.8C397.3,87.5 394.9,91.1 394.5,92.8C394.2,94.6 393.4,96.2 392.9,96.5C390.4,98.1 392.9,98.8 402.6,99.2C416.8,99.8 421.9,98.9 432.3,93.5C440.1,89.4 442.3,88.7 450.8,87.9C456.1,87.3 462.3,86.1 464.5,85.1C471.1,82.1 476.9,76.2 480.2,69.4C483.1,63.4 485.5,60.2 486.5,61.1C486.7,61.4 485.8,64.6 484.5,68.3L482.0,75.0L487.8,74.4C497.6,73.4 502.1,71.4 507.7,65.7C510.9,62.5 513.6,58.6 514.7,55.6C517.2,48.8 519.4,48.2 518.5,54.4L517.8,59.1L522.1,57.4C528.5,54.9 532.6,51.5 536.7,45.4C541.8,37.7 544.0,38.2 539.9,46.1C536.3,53.2 530.4,58.8 523.8,61.2C519.6,62.7 516.2,64.9 512.4,68.7C505.5,75.4 500.7,77.9 492.8,78.7C484.5,79.5 479.8,81.2 473.9,85.6C468.2,89.8 459.6,93.0 454.2,93.0C448.6,93.0 440.3,95.5 433.6,99.1C428.5,101.9 428.0,102.4 429.6,103.3C430.7,103.8 433.9,105.8 436.8,107.8C444.5,113.0 441.7,113.8 432.4,109.1L424.5,105.0L408.0,104.9C392.0,104.8 391.2,104.8 385.0,107.5C381.4,109.0 376.4,111.0 373.7,112.0C368.9,113.7 366.8,115.0 368.8,115.0C369.4,115.0 372.7,117.7 376.1,121.0C385.3,129.7 382.4,130.3 371.7,121.9C366.7,117.9 359.0,115.0 353.4,115.0C351.7,115.0 346.7,114.3 342.4,113.4C332.3,111.3 322.0,112.0 312.1,115.4C308.0,116.8 303.5,118.0 302.2,118.0C300.0,118.0 300.5,118.7 306.2,123.9C312.6,129.8 318.2,138.2 316.6,139.7C316.2,140.1 314.9,139.1 313.7,137.5C310.0,132.1 302.2,125.1 297.2,122.6C290.5,119.2 274.6,115.8 262.8,115.3C254.4,114.9 251.9,115.2 244.8,117.3C240.2,118.7 234.8,120.2 232.7,120.7L228.8,121.5L236.9,129.9C241.4,134.5 244.9,138.5 244.6,138.7C243.4,139.9 238.9,137.1 233.0,131.5C229.4,128.1 224.9,124.4 223.0,123.5C214.4,119.1 193.6,117.5 183.5,120.5C180.5,121.3 174.5,123.8 170.1,125.9C165.7,128.0 158.9,130.6 154.9,131.5L147.7,133.3L152.3,135.0C162.0,138.7 173.2,148.8 177.1,157.3C178.9,161.2 177.2,162.1 174.6,158.5C167.4,148.3 156.6,141.0 145.2,138.4C139.0,137.0 136.9,137.0 131.7,138.0C121.8,139.9 111.6,145.5 104.1,153.1C94.8,162.4 86.3,172.0 86.9,172.5C87.1,172.8 88.1,173.0 89.1,173.0C90.1,173.0 93.0,174.9 95.7,177.2C102.3,182.9 107.3,185.0 114.7,185.0C120.9,185.0 123.7,186.4 120.3,187.8C119.3,188.2 115.3,188.5 111.5,188.5C104.0,188.4 100.0,186.9 94.3,182.0C90.3,178.5 84.7,176.6 80.4,177.3C73.1,178.5 62.7,188.8 59.5,198.1C58.1,201.9 58.2,202.6 60.1,206.9C64.1,216.1 72.0,222.0 81.4,222.9C84.7,223.2 87.5,223.9 87.5,224.5C87.5,225.1 84.6,225.6 81.1,225.8C73.3,226.2 65.8,223.0 60.7,216.9C58.8,214.8 57.1,213.0 56.8,213.0C56.6,213.0 56.3,215.1 56.1,217.8C55.8,224.0 54.3,229.5 52.5,231.0C51.7,231.7 51.0,232.1 51.0,231.9Z" fill="#E8D9B8"/></svg>'

# =============================================================
#  UI
# =============================================================

ui <- fluidPage(
  title = "PDAC R1 - Katsaros",

  tags$head(
    tags$title("PDAC R1 - Katsaros"),
    tags$link(rel = "icon", type = "image/svg+xml", href = "favicon.svg"),
    tags$link(rel = "alternate icon", href = "favicon.ico"),
    tags$link(rel = "apple-touch-icon", href = "apple-touch-icon.png"),
    tags$link(rel = "manifest", href = "manifest.webmanifest"),
    tags$meta(name = "theme-color", content = "#20283A"),
    tags$meta(name = "apple-mobile-web-app-capable", content = "yes"),
    tags$meta(name = "apple-mobile-web-app-status-bar-style",
              content = "black-translucent"),
    tags$meta(name = "apple-mobile-web-app-title", content = "PDAC R1"),
    # R runs inside this page, so anything that tears the page down
    # ends the session and every server-rendered output goes blank.
    # Evidence and the legal page open in this same tab, so coming
    # back here has to start a fresh session. Two cases are covered:
    #   1. the browser restores the page from its back-forward cache
    #      (the back button) - pageshow fires with persisted = true;
    #   2. the page is live but Shiny has lost its connection.
    # A timestamp in sessionStorage stops a reload loop if the
    # session dies immediately for some other reason.
    tags$script(HTML(
      "(function () {",
      "  var KEY = 'pdacr1-reloaded-at';",
      "  function reloadOnce() {",
      "    var now = Date.now(), last = 0;",
      "    try { last = parseInt(sessionStorage.getItem(KEY), 10) || 0; }",
      "    catch (err) { last = 0; }",
      "    if (now - last < 12000) { return; }",
      "    try { sessionStorage.setItem(KEY, String(now)); }",
      "    catch (err) {}",
      "    window.location.reload();",
      "  }",
      "  window.addEventListener('pageshow', function (e) {",
      "    if (e.persisted) { reloadOnce(); }",
      "  });",
      "  window.addEventListener('load', function () {",
      "    if (!window.jQuery) { return; }",
      "    var live = false;",
      "    jQuery(document).on('shiny:connected', function () {",
      "      live = true;",
      "    });",
      "    jQuery(document).on('shiny:disconnected', function () {",
      "      if (live) { reloadOnce(); }",
      "    });",
      "  });",
      "})();")),
    tags$link(rel = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=Source+Serif+4:opsz,wght@8..60,600&family=Inter:wght@400;500;600&display=swap"),
    tags$style(HTML("
      :root {
        --ink:#20283A; --body:#4B5366; --muted:#7D8597;
        --line:#DFD8CE; --paper:#FFFFFF; --wash:#F2EFEA;
        --brass:#E8D9B8; --brass-dim:#A8B0C2;
        --safe:#2F6B4F; --alert:#A1382F; --accent:#B07A24;
        --warn-bg:#FBF4E6; --warn-line:#D8B45F; --warn-ink:#6B5313;
      }
      body { font-family:'Inter',sans-serif; color:var(--ink);
             background:var(--wash); }
      .wrap { max-width:1120px; margin:0 auto; padding:0 16px 44px; }

      .demo-banner { background:var(--warn-bg); border:1px solid var(--warn-line);
        border-radius:3px; padding:12px 18px; margin-top:22px;
        font-size:13px; color:var(--warn-ink); line-height:1.55; }

      .hero { margin-top:16px; }
      .hero img { width:100%; height:170px; object-fit:cover;
                  border-radius:3px 8px 0 0; display:block; }
      .hero-bar { background:var(--ink); color:#fff; padding:20px 26px;
                  border-radius:0 0 3px 3px;
                  display:flex; align-items:center; gap:22px; }
      /* The mark is an inline svg of 584 x 280, so 112 x 54 keeps the
         ratio. Both numbers are stated: without a height, Bootstrap
         stretches the drawing to fill the flex row. */
      .hero-bar .mark { width:112px; height:54px; flex:0 0 112px;
                        max-width:112px; min-width:112px;
                        align-self:center; display:block;
                        overflow:visible; }
      .mast-text { min-width:0; flex:1 1 auto; }
      .hero-bar.solo { border-radius:3px; }
      .hero-bar h1 { font-family:'Source Serif 4',Georgia,serif;
                     font-size:25px; font-weight:600; margin:0;
                     line-height:1.25; }
      .byline { margin:10px 0 0; font-size:13px; color:var(--brass-dim); }
      .byline a { color:var(--brass); text-decoration:none;
                  border-bottom:1px solid rgba(232,217,184,0.45); }
      .byline a:hover { color:#fff; border-bottom-color:#fff; }
      .pages { margin:16px 0 0; font-size:12.5px; padding-top:13px;
               border-top:1px solid rgba(232,217,184,0.22); }
      .pages a { color:var(--brass); text-decoration:none; }
      .pages a:hover { text-decoration:underline; }
      .pages .here { color:#fff; font-weight:600; }
      .pages .sep { color:var(--brass-dim); margin:0 9px; }

      .card { background:var(--paper); border:1px solid var(--line);
              border-radius:3px; padding:22px 24px; margin-top:16px; }
      .eyebrow { font-size:11px; font-weight:600; letter-spacing:.09em;
                 text-transform:uppercase; color:var(--muted);
                 margin:0 0 18px; padding-bottom:9px;
                 border-bottom:1px solid var(--line); }
      .subhead { font-size:11px; font-weight:600; letter-spacing:.06em;
                 text-transform:uppercase; color:var(--muted);
                 margin:22px 0 10px; }

      label { font-size:13px; font-weight:500; color:var(--body); }
      .irs-bar, .irs-bar-edge { background:var(--accent) !important;
                                border-color:var(--accent) !important; }
      .irs-single { background:var(--ink) !important; }
      .irs-line { background:#E4DED4 !important; }
      .form-control, .selectize-input { border-radius:2px !important;
                                        border-color:var(--line) !important; }

      .status-chip { display:inline-block; padding:5px 13px; border-radius:14px;
                     font-size:11.5px; font-weight:600; letter-spacing:.05em;
                     text-transform:uppercase; color:#fff; }

      .pct { font-family:'Source Serif 4',Georgia,serif; font-size:56px;
             font-weight:600; line-height:1; letter-spacing:-.02em; }
      .verdict { font-size:11.5px; font-weight:600; letter-spacing:.1em;
                 text-transform:uppercase; margin-top:8px; }
      .track { position:relative; height:8px; background:#E4DED4;
               border-radius:4px; margin:18px 0 0; }
      .fill  { height:100%; border-radius:4px;
               transition:width 240ms ease, background 240ms ease; }
      .marker{ position:absolute; top:-5px; width:2px; height:18px;
               background:var(--ink); opacity:.6; }
      .marker span { position:absolute; top:21px; left:50%;
                     transform:translateX(-50%); white-space:nowrap;
                     font-size:9.5px; font-weight:600; color:var(--muted); }
      .scale { display:flex; justify-content:space-between; font-size:9.5px;
               color:var(--muted); margin-top:20px; }


      .sitefoot { margin-top:26px; padding-top:18px;
                  border-top:1px solid var(--line); text-align:center; }
      .copyline { font-size:12px; color:var(--ink); font-weight:500; }
      .sitefoot a { font-size:11.5px; color:var(--accent);
                    text-decoration:none; }
      .sitefoot a:hover { text-decoration:underline; }
      .sitefoot > div { margin-top:7px; }
      .version { font-size:11px; color:var(--muted); }
      .sitefoot .sep { color:var(--muted); margin:0 8px; font-size:11.5px; }

      /* ---------- phones ---------- */
      @media (max-width: 700px) {
        .wrap { padding:0 12px 32px; }
        .hero-bar { padding:16px 18px; gap:14px; }
        .hero-bar .mark { width:68px; height:33px; flex:0 0 68px;
                          max-width:68px; min-width:68px; }
        .hero-bar h1 { font-size:19px; }
        .byline { font-size:12px; margin-top:8px; }
        .card { padding:16px 16px; margin-top:12px; }
        .eyebrow { margin-bottom:14px; }

        .pct { font-size:44px; }

        /* easier to hit with a thumb */
        .form-control, .selectize-input {
          min-height:44px; font-size:15px; }
        .irs { height:52px; }
        .irs-handle { width:26px !important; height:26px !important;
                      top:22px !important; }
        .checkbox label { padding:6px 0; }

        .track { height:10px; }
        .shiny-plot-output { height:220px !important; }
      }
    "))
  ),

  div(class = "wrap",

    if (DEMO_MODE) div(class = "demo-banner",
      tags$strong("Demonstration build \u2014 not a validated tool. "),
      "The regression coefficients are arbitrary placeholders used to test ",
      "deployment. Any probability shown is meaningless and must not be used ",
      "for clinical or research purposes."
    ),

    div(class = "hero",
      if (!is.null(HEADER_IMAGE)) tags$img(src = HEADER_IMAGE, alt = ""),
      div(class = if (is.null(HEADER_IMAGE)) "hero-bar solo" else "hero-bar",
        HTML(MARK_SVG),
        div(class = "mast-text",
        h1("Preoperative prediction of R1 resection in Pancreatic Ductal Adenocarcinoma."),
        tags$p(class = "byline", "by ",
          tags$a(href = "https://www.linkedin.com/in/gikats/",
                 target = "_blank", rel = "noopener",
                 "Ioannis Katsaros MD, MSc, PhD")),
        tags$nav(class = "pages",
          tags$span(class = "here", "Calculator"),
          tags$span(class = "sep", "\u00b7"),
          # same tab. Coming back reloads the app (see the script in
          # head above), so the R session is always a live one.
          tags$a(href = "evidence.html", "Evidence"))
        )
      )
    ),

    fluidRow(
      # ---------------- inputs ----------------
      column(6,
        div(class = "card",
          p(class = "eyebrow", "Tumour and laboratory"),

          selectInput("loc", "Location",
                      choices = c("Head / uncinate process" = "head",
                                  "Body / tail" = "body")),
          sliderInput("size", "Size on CT (mm)",
                      min = 5, max = 60, value = 28, step = 1, ticks = FALSE),
          sliderInput("ca199", "CA 19-9 (U/mL)",
                      min = 0, max = 2000, value = 180, step = 10, ticks = FALSE),
          checkboxInput("neoadj", "Neoadjuvant therapy", value = FALSE),

          p(class = "subhead", "Venous involvement"),
          selectInput("smv", "SMV / portal vein",
            choices = c("No contact" = "none",
                        "\u2264180\u00b0, smooth contour" = "le180",
                        "\u2264180\u00b0 with contour irregularity or thrombus" = "irreg",
                        ">180\u00b0, reconstructible" = "gt180",
                        "Unreconstructible / occluded" = "unrec")),

          p(class = "subhead", "Arterial involvement"),
          selectInput("sma", "Superior mesenteric artery",
            choices = c("No contact" = "none",
                        "\u2264180\u00b0" = "le180",
                        ">180\u00b0" = "gt180")),
          selectInput("ca", "Coeliac axis",
            choices = c("No contact" = "none",
                        "\u2264180\u00b0" = "le180",
                        ">180\u00b0, aorta not involved, GDA intact" = "gt180",
                        "With aortic involvement" = "aorta")),
          selectInput("cha", "Common hepatic artery",
            choices = c("No contact" = "none",
                        "Contact, no extension to CA or bifurcation" = "contact",
                        "Extension to CA or hepatic artery bifurcation" = "extend"))
        )
      ),

      # ---------------- results ----------------
      column(6,
        div(class = "card",
          p(class = "eyebrow", "Probability of R1"),
          uiOutput("readout")
        ),
        div(class = "card",
          p(class = "eyebrow", "Tumour\u2013vessel relationship"),
          uiOutput("anatomy")
        ),
        div(class = "card",
          p(class = "eyebrow", "NCCN resectability status"),
          uiOutput("status")
        )
      )
    ),

    # ---------------- full-width chart ----------------
    div(class = "card",
      p(class = "eyebrow", "Risk across tumour size"),
      plotOutput("curve", height = "330px")
    ),

    # ---------------- footer ----------------
    tags$footer(class = "sitefoot",
      tags$div(class = "copyline",
        "\u00a9 2026 Ioannis Katsaros. All rights reserved."),
      tags$div(
        tags$a(href = "legal.html",
               "Copyright, terms of use and privacy")
      ),
      tags$div(class = "version",
               "Model ", APP_VERSION, " \u00b7 updated ", APP_UPDATED)
    )
  )
)

# =============================================================
#  SERVER
# =============================================================

server <- function(input, output) {

  status <- reactive(
    nccn_status(input$loc, input$smv, input$sma, input$ca, input$cha)
  )

  p_now <- reactive(
    risk(input$size, input$ca199, status(), as.numeric(input$neoadj))
  )

  output$readout <- renderUI({
    p <- p_now(); high <- p >= CUTOFF
    col <- if (high) "var(--alert)" else "var(--safe)"
    tagList(
      div(class = "pct", style = paste0("color:", col, ";"),
          sprintf("%.0f%%", p * 100)),
      div(class = "verdict", style = paste0("color:", col, ";"),
          if (high) "High risk" else "Low risk"),
      div(class = "track",
        div(class = "fill",
            style = sprintf("width:%.1f%%;background:%s;", p * 100, col)),
        div(class = "marker", style = sprintf("left:%.1f%%;", CUTOFF * 100),
            tags$span(sprintf("cut-off %.0f%%", CUTOFF * 100)))),
      div(class = "scale", tags$span("0%"), tags$span("50%"), tags$span("100%"))
    )
  })

  output$anatomy <- renderUI({
    HTML(draw_anatomy(input$loc, input$size,
                      input$smv, input$sma, input$ca, input$cha))
  })

  output$status <- renderUI({
    s <- status()
    div(class = "status-chip",
        style = paste0("background:", STATUS_COL[[s]], ";"),
        STATUS_LABEL[[s]])
  })

  output$curve <- renderPlot({
    sizes <- seq(5, 60, by = 1)
    cur   <- status()
    p     <- p_now()

    ps <- vapply(sizes, function(s)
      risk(s, input$ca199, cur, as.numeric(input$neoadj)), numeric(1))

    par(mar = c(4.2, 5, 1.2, 1.6), family = "sans", las = 1)
    plot(sizes, ps, type = "n", ylim = c(0, 1),
         xlab = "", ylab = "", axes = FALSE)
    abline(h = seq(0, 1, 0.2), col = "#EDE8E0", lwd = 1)
    abline(h = CUTOFF, lty = 2, lwd = 1.4, col = "#BDB4A6")
    lines(sizes, ps, lwd = 3, col = "#20283A")
    points(input$size, p, pch = 21, cex = 2.1, lwd = 2.4,
           bg = if (p >= CUTOFF) "#A1382F" else "#2F6B4F", col = "white")
    axis(1, at = seq(5, 60, 5), cex.axis = 0.9, col = "#D5CEC3",
         col.axis = "#7D8597", tck = -0.018)
    axis(2, at = seq(0, 1, 0.2), labels = paste0(seq(0, 100, 20), "%"),
         cex.axis = 0.9, col = "#D5CEC3", col.axis = "#7D8597", tck = -0.018)
    mtext("Tumour size (mm)", side = 1, line = 2.7, cex = 0.9, col = "#7D8597")
    mtext("Probability of R1", side = 2, line = 3.6, cex = 0.9,
          col = "#7D8597", las = 0)
  })

}

shinyApp(ui, server)
