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

# =============================================================
#  OUTLINE OF THE GLAND
# =============================================================
#  Traced from the author's own 3D rendering of the pancreas and
#  fitted to this drawing's 460 x 250 coordinate space, so that the
#  head sits at (168,160) and the tail ends near x = 384. The shape
#  stays translucent: the vessels behind it must remain visible.
#
#  Do not edit by hand.

PANCREAS_D <- 'M173.0,215.8 C175.3,215.7 177.1,215.2 180.2,213.8 C180.8,213.6 182.2,213.2 183.3,213.0 C184.4,212.7 186.0,212.3 186.7,212.0 C187.4,211.8 189.0,211.3 190.1,211.0 C194.3,209.9 196.4,208.4 198.6,205.2 C199.7,203.6 200.0,203.2 200.9,202.5 C203.5,200.6 204.5,199.6 205.9,197.2 C206.9,195.3 207.5,194.7 209.3,193.7 C211.3,192.5 212.9,191.2 214.2,189.6 C214.9,188.9 216.0,187.8 216.8,187.2 C221.2,183.6 222.9,180.0 222.1,175.6 C221.6,172.5 221.9,172.0 224.7,171.4 C225.4,171.3 226.6,170.9 227.4,170.7 C229.4,170.0 230.1,169.9 232.0,170.1 C235.9,170.4 239.3,169.4 242.6,167.2 C245.4,165.3 248.7,164.1 254.2,163.0 C257.5,162.3 258.5,162.0 260.2,161.2 C262.1,160.3 263.9,159.2 265.7,157.8 C267.0,156.8 268.4,156.1 270.4,155.5 C271.8,155.1 272.4,154.7 276.2,152.1 C277.6,151.1 278.5,150.7 281.3,150.0 C284.1,149.3 285.3,148.9 287.6,147.8 C289.1,147.2 290.1,146.9 291.6,146.6 C294.5,146.0 297.1,145.2 299.1,144.3 C301.5,143.3 301.9,143.2 304.2,143.0 C306.2,142.9 310.3,142.1 314.3,141.1 C317.3,140.3 321.2,139.6 323.4,139.3 C326.3,139.0 329.5,138.5 331.2,138.1 C331.9,138.0 333.3,137.7 334.2,137.7 C336.0,137.5 338.0,137.1 339.1,136.6 C344.0,134.6 346.2,133.4 349.4,130.7 C351.3,129.1 352.3,128.6 354.5,127.7 C356.8,126.8 358.0,126.2 359.5,125.2 C360.8,124.2 361.5,123.8 363.0,123.3 C365.6,122.3 367.5,121.0 370.2,118.4 C371.5,117.1 372.7,116.2 373.8,115.4 C379.9,111.5 385.1,103.0 384.5,97.7 C383.8,90.3 376.2,86.6 367.8,89.6 C367.0,89.9 365.8,90.4 365.2,90.6 C364.6,90.8 363.1,91.2 361.8,91.4 C360.6,91.7 358.9,92.1 358.1,92.4 C357.2,92.6 356.0,93.0 355.2,93.2 C352.7,93.9 348.3,95.9 345.2,97.9 C342.1,99.9 339.4,100.9 335.0,101.6 C333.6,101.8 331.7,102.2 330.9,102.3 C330.0,102.5 328.5,102.7 326.6,102.8 C323.4,102.9 320.9,103.2 318.6,103.7 C317.8,103.9 316.6,104.1 315.9,104.1 C314.8,104.2 309.5,104.9 306.7,105.3 C306.0,105.4 304.7,105.7 303.8,105.9 C302.4,106.2 301.5,106.3 298.3,106.4 C292.3,106.6 288.8,107.0 286.1,107.8 C284.8,108.1 284.4,108.2 281.2,108.2 C272.2,108.4 266.9,109.4 261.4,112.2 C258.5,113.6 257.8,113.9 254.1,115.3 C249.9,116.8 248.1,117.1 242.4,117.2 L237.9,117.3 L235.6,116.7 C229.6,115.2 222.1,115.5 217.0,117.5 C208.2,120.8 203.5,120.4 196.8,116.0 C194.7,114.5 193.1,113.7 190.6,112.8 C189.6,112.5 187.9,111.8 186.8,111.3 C183.6,109.7 179.8,108.7 176.4,108.3 C175.5,108.2 174.4,108.0 173.9,107.9 C169.4,106.6 169.8,106.7 164.9,106.5 C159.1,106.3 157.6,106.5 154.5,107.3 C153.4,107.6 152.1,107.9 150.8,108.0 C148.2,108.2 146.3,108.7 144.0,109.7 C143.0,110.1 141.1,110.9 139.8,111.4 C135.1,113.1 133.0,114.4 130.4,117.3 C128.9,118.9 127.3,120.5 125.4,122.4 C123.3,124.3 122.0,126.2 121.1,128.6 C120.5,130.2 120.0,131.1 119.1,132.3 C117.0,135.0 116.1,136.8 115.0,139.8 C114.7,140.8 114.0,142.3 113.6,143.2 C111.9,146.5 111.3,149.4 111.2,153.5 C111.1,155.1 111.0,156.6 110.9,157.3 C110.2,160.4 110.4,163.5 111.3,167.0 C111.6,168.0 111.9,169.6 112.0,170.5 C112.7,176.9 116.2,182.9 122.5,188.5 C124.5,190.2 125.0,190.8 126.5,193.2 C128.4,196.2 132.5,199.9 135.8,201.6 C137.3,202.4 137.8,202.7 139.4,204.2 C141.9,206.7 143.5,207.7 146.9,209.0 C148.0,209.4 149.2,210.1 150.4,210.9 C154.2,213.5 157.1,214.5 161.9,214.9 C162.9,214.9 164.8,215.2 166.0,215.5 C168.5,216.0 169.5,216.0 173.0,215.8 Z'

draw_anatomy <- function(loc, size, smv, sma, ca, cha) {

  s_smv <- v_smv(smv); s_sma <- v_sma(sma)
  s_cha <- v_cha(cha); s_ca  <- v_ca(ca)
  ao <- identical(ca, "aorta")
  plain_a <- list(col = ART,  halo = HALO_NONE)   # not assessed
  plain_v <- list(col = VEIN, halo = HALO_NONE)

  r <- 12 + size * 0.55
  # seats measured on the outline below: the deepest point of the head,
  # and a well-covered point about two thirds along the body
  if (loc == "head") { tx <- 168; ty <- 160 } else { tx <- 290; ty <- 126 }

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
  '<path d="', PANCREAS_D, '"/>',
  '</g>',

  # ---- tumour ----
  '<circle cx="', tx, '" cy="', ty, '" r="', round(r, 1),
  '" fill="#20283A" opacity="0.85"/>',

  '</svg>')
}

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
                  border-radius:0 0 3px 3px; }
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
        .hero-bar { padding:16px 18px; }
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
