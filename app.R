# ============================================================================
# Transformée de Fourier — Outil pédagogique interactif
# app.R — interface et serveur (le moteur est dans global.R)
# Version 3 : décembre 2026
# ============================================================================

source("global.R", local = FALSE, encoding = "UTF-8")

# ============================================================================
# CSS global
# ============================================================================
css_global <- "
  .card-header  { font-weight:600; background:#f0f4f8; }
  .concept-box  { background:#eef4fb; border-left:4px solid #2980b9;
                  padding:12px 16px; border-radius:4px; margin-bottom:12px; }
  .formula-box  { background:#fafafa; border:1px solid #ddd;
                  padding:10px 16px; border-radius:4px;
                  font-family:'Georgia',serif; font-size:1.05em;
                  text-align:center; margin:10px 0; }
  .thm-box      { background:#f9f0ff; border-left:4px solid #8e44ad;
                  padding:10px 14px; border-radius:4px; margin-bottom:10px; }
  .warn-box     { background:#fff8e1; border-left:4px solid #f0a500;
                  padding:10px 14px; border-radius:4px; margin-bottom:10px; }

  /* Icônes d'aide — bleu=survol (tooltip), violet=clic (popover) */
  .info-tt  { color:#2980b9; cursor:help;    font-size:.95em; }
  .info-pop { color:#8e44ad; cursor:pointer; font-size:.95em; }
  /* Texte agrandi : aides et petites notes restent lisibles */
  .help-block, .form-text { font-size:.95rem !important; color:#444 !important; }
  .nav-link { font-size:1.02rem; }
  .gibbs-box { background:#fdf2e9; border-left:4px solid #e67e22;
               padding:10px 14px; border-radius:4px; margin:8px 0; }
"

# ============================================================================
# UI
# ============================================================================
ui <- page_fluid(
  theme = bs_theme(version = 5, bootswatch = "flatly",
                   primary = "#1a3a5c", secondary = "#2980b9",
                   font_scale = 1.1),
  tags$head(tags$style(HTML(css_global))),
  # Afficher / masquer le panneau de gauche (piloté par le serveur selon l'onglet)
  tags$head(tags$script(HTML("
    $(document).on('shiny:connected', function() {
      Shiny.addCustomMessageHandler('hideShowSidebar', function(show) {
        var sidebar = $('#main-sidebar');
        var main    = $('#main-content');
        if (show) {
          sidebar.show();
          main.removeClass('col-sm-12').addClass('col-sm-9');
        } else {
          sidebar.hide();
          main.removeClass('col-sm-9').addClass('col-sm-12');
        }
      });
    });
  "))),
  withMathJax(),
  tags$head(tags$script(type = "text/x-mathjax-config",
    HTML("MathJax.Hub.Config({tex2jax:{inlineMath:[['$','$'],['\\\\(','\\\\)']]}});")
  )),

  titlePanel(
    div(style = "display:flex; align-items:center; gap:12px;",
        icon("wave-square", style = "color:#2980b9; font-size:1.6em;"),
        h3("Transformée de Fourier — Outil pédagogique interactif",
           style = "margin:0; color:#1a3a5c;"))
  ), p(),

  sidebarLayout(
    # ════════════════════════════════════════════════════════════════════════
    # SIDEBAR
    # ════════════════════════════════════════════════════════════════════════
    sidebarPanel(id = "main-sidebar", width = 3,
      h5(strong("📂 Exemples prédéfinis")),
      selectInput("preset", NULL, choices = names(presets)),
      helpText(textOutput("preset_desc", inline = TRUE)),
      actionBttn("load_preset", "Charger", style = "unite",
                 color = "primary", size = "sm", icon = icon("upload")),
      tooltip(
        trigger = icon("circle-info", style = "color:#2980b9; cursor:pointer; font-size:1em;"),
        "Charge un signal préconfiguré avec tous ses paramètres. Idéal pour commencer — modifiez ensuite librement."
      ),
      hr(),

      h5(strong("⚙ Signal")),
      div(style = "display:flex; align-items:center; gap:5px;",
        tags$label("Forme :"),
        tooltip(
          trigger = icon("circle-info", class = "info-tt"),
          "Somme de sinusoïdes (composantes ci-dessous), ou forme périodique non sinusoïdale (onde carrée, dent de scie) dont la fréquence fondamentale, l'amplitude et la phase sont celles de la composante C1."
        )
      ),
      selectInput("forme", NULL, choices = formes_signal, selected = "sinus"),
      fluidRow(
        column(6,
          div(style = "display:flex; align-items:center; gap:5px;",
            tags$label("Points :"),
            tooltip(
              trigger = icon("circle-info", class = "info-tt"),
              "Nombre d'observations simulées. Préférez les puissances de 2 (128, 256, 512, 1024…) pour une FFT optimale."
            )
          ),
          numericInput("n_pts", NULL, value = 512, min = 128, max = 2048, step = 128)
        ),
        column(6,
          div(style = "display:flex; align-items:center; gap:5px;",
            tags$label("Composantes :"),
            tooltip(
              trigger = icon("circle-info", class = "info-tt"),
              "Nombre de sinusoïdes qui forment le signal. Chaque composante a sa propre amplitude, fréquence et phase."
            )
          ),
          numericInput("n_comp", NULL, value = 2, min = 1, max = 6, step = 1)
        )
      ),
      div(style = "display:flex; align-items:center; gap:5px;",
        tags$label("Bruit (0–1) :"),
        tooltip(
          trigger = icon("circle-info", class = "info-tt"),
          "Amplitude du bruit aléatoire en proportion du signal. 0 = signal pur · 0.1 = léger · 0.3 = modéré · > 0.5 = signal fortement bruité."
        )
      ),
      numericInput("bruit", NULL, value = 0.03, min = 0, max = 1, step = 0.01),
      div(style = "display:flex; align-items:center; gap:5px;",
        tags$label("Graine (0 = au hasard) :"),
        tooltip(
          trigger = icon("circle-info", class = "info-tt"),
          "Fixe le tirage du bruit. Avec la même graine, vous obtenez exactement les mêmes résultats que le manuel (graine 2026). 0 = nouveau tirage à chaque modification."
        )
      ),
      numericInput("graine", NULL, value = 2026, min = 0, max = 99999, step = 1),
      div(style = "display:flex; align-items:center; gap:5px;",
        checkboxInput("aligner", "Aligner les fréquences sur la grille FFT", FALSE),
        tooltip(
          trigger = icon("circle-info", class = "info-tt"),
          "Arrondit chaque fréquence au multiple de 1/N le plus proche : chaque sinusoïde accomplit alors un nombre entier de cycles et la fuite spectrale disparaît. Voir Analyse spectrale → Fuite spectrale."
        )
      ),
      uiOutput("comp_ui")
    ),

    # ════════════════════════════════════════════════════════════════════════
    # MAIN PANEL
    # ════════════════════════════════════════════════════════════════════════
    mainPanel(id = "main-content", width = 9,
      navset_card_tab(id = "onglet",

        # ══════════════════════════════════════════════════════════════════
        # DÉMARRAGE : Introduction + Concepts (sans sidebar)
        # ══════════════════════════════════════════════════════════════════
        nav_panel("📖 Démarrage",
          navset_tab(

            nav_panel("Introduction",
              fluidRow(
                column(10, offset = 1,
                  div(style = "text-align:center; padding:20px 0 10px 0;",
                    h2(strong("Transformée de Fourier"), style = "color:#1a3a5c;"),
                    h4("Outil pédagogique interactif — Maîtrise / Doctorat / Recherche",
                       style = "color:#2980b9; font-weight:400;"),
                    tags$hr(style = "border-color:#2980b9; width:60%;")
                  ),
                  div(class = "concept-box",
                    h4("Tout signal physique — un électrocardiogramme, une onde sismique, ",
                       "un cours boursier, un son — peut être ", strong("décomposé en sinusoïdes pures"),
                       " de fréquences, amplitudes et phases différentes. ",
                       "La Transformée de Fourier (TF) calcule cette décomposition. ",
                       "Cette application vous permet d'en explorer tous les aspects, ",
                       "de l'intuition de base jusqu'aux résultats avancés, de manière interactive.")
                  ), p(),
                  h4(strong("📋 Structure de l'application"), style = "color:#1a3a5c;"), p(),
                  fluidRow(
                    column(6,
                      wellPanel(style = "background:#eef4fb; border:1px solid #2980b9; min-height:120px;",
                        h5(strong("📖 Démarrage → Concepts")),
                        p("Point de départ. Sinusoïde interactive, somme de composantes, ",
                          "formules mathématiques et TF inverse.")
                      ),
                      wellPanel(style = "background:#eef4fb; border:1px solid #2980b9; min-height:120px;",
                        h5(strong("📡 Signal → Construction & Reconstruction")),
                        p("Composantes individuelles et leur somme — sinusoïdes, onde carrée ou dent de scie. ",
                          "Reconstruction progressive par puissance décroissante avec ACF du résidu : ",
                          "le résidu est-il du bruit blanc ?")
                      ),
                      wellPanel(style = "background:#eef4fb; border:1px solid #2980b9; min-height:120px;",
                        h5(strong("📊 Analyse spectrale")),
                        p("FFT, spectres d'amplitude, puissance et phase, détection de pics. ",
                          strong("Fuite spectrale"), " (fenêtres, bourrage de zéros), ",
                          strong("repliement"), " (échantillonnage et Nyquist), et ",
                          strong("stationnarité"), " : tests ADF/KPSS, ACF, moyenne mobile.")
                      ),
                      wellPanel(style = "background:#eef4fb; border:1px solid #2980b9; min-height:120px;",
                        h5(strong("🎛 Filtrage")),
                        p("Filtre rectangulaire ou à transition douce (phénomène de Gibbs mesuré sur ",
                          "une onde carrée), fenêtrage spectral (4 fenêtres), filtre de Wiener ",
                          "évalué contre le signal pur.")
                      )
                    ),
                    column(6,
                      wellPanel(style = "background:#eef4fb; border:1px solid #2980b9; min-height:120px;",
                        h5(strong("📐 Théorèmes")),
                        p("Cinq propriétés illustrées interactivement : décalage temporel, ",
                          "dualité temps-fréquence, convolution = multiplication, ",
                          "Parseval (conservation de l'énergie), et ", strong("Linéarité"),
                          " (vérification numérique de ℱ{ax+by} = aX+bY).")
                      ),
                      wellPanel(style = "background:#eef4fb; border:1px solid #2980b9; min-height:120px;",
                        h5(strong("🔬 Avancé")),
                        p("Spectrogramme (TFCT), principe d'incertitude de Gabor (Δt·Δf ≥ 1/(4π)), ",
                          "ondelettes, attracteur de Takens, entropie spectrale, ",
                          strong("bruit coloré"), " (β de −2 à +3), et ",
                          strong("mode comparaison"), " de deux signaux.")
                      ),
                      wellPanel(style = "background:#eef4fb; border:1px solid #2980b9; min-height:120px;",
                        h5(strong("📂 Signal réel")),
                        p("Chargez vos propres données : CSV, TXT, WAV ou RDS. ",
                          "Axes automatiquement en Hz si la fréquence d'échantillonnage est fournie. ",
                          "Estimation de la fréquence fondamentale F0, des harmoniques et des formants (enveloppe LPC), ",
                          "filtrage, spectrogramme et ", strong("interprétation complète"),
                          " (statistiques, structure fréquentielle, complexité, recommandations).")
                      )
                    )
                  ), p(),
                  h4(strong("🚀 Démarrage rapide"), style = "color:#1a3a5c;"), p(),
                  wellPanel(style = "background:#f9f0ff; border-left:4px solid #8e44ad;",
                    tags$ol(style = "font-size:1.05em; line-height:2em;",
                      tags$li("Choisissez un ", strong("exemple prédéfini"),
                              " dans le panneau gauche et cliquez ", strong("Charger"), ". ",
                              "Gardez la graine 2026 pour retrouver les résultats du manuel."),
                      tags$li("Visitez ", strong("Démarrage → Concepts"),
                              " pour l'intuition de base avec les sliders interactifs."),
                      tags$li("Explorez ", strong("Signal"), " : composantes, reconstruction progressive ",
                              "et ACF du résidu pour vérifier si le signal est bien capturé."),
                      tags$li("Vérifiez la ", strong("stationnarité"), " sous Analyse spectrale ",
                              "avant d'interpréter le spectre global."),
                      tags$li("Expérimentez avec ", strong("Filtrage"),
                              " : comparez filtre idéal, fenêtré et de Wiener."),
                      tags$li("Approfondissez avec ", strong("Théorèmes"),
                              " (5 propriétés) et ", strong("Avancé"),
                              " (bruit coloré, comparaison, attracteur…)."),
                      tags$li("Chargez vos ", strong("propres données"),
                              " (CSV, WAV…) sous ", strong("Signal réel"),
                              " pour une analyse complète avec interprétation automatique.")
                    )
                  ), p(),
                  div(class = "warn-box",
                    h5(strong("📌 Note technique")),
                    p("Fréquences en ", strong("cycles par point"), " (∈ [0 ; 0,5]). ",
                      "Fréquence de Nyquist = 0,5. ",
                      "Pour convertir en Hz : multiplier par la fréquence d'échantillonnage réelle. ",
                      "Préférez N en puissances de 2 (128, 256, 512, 1024, 2048).")
                  ), p(),
                  h4(strong("📖 Manuel d'accompagnement"), style = "color:#1a3a5c;"),
                  div(class = "concept-box",
                    p("Un ", strong("manuel pédagogique complet"), " accompagne cette application. ",
                      "Il couvre chaque onglet en détail, avec des explications mathématiques, ",
                      "des exemples guidés, des exercices et leur solutionnaire."),
                    fluidRow(
                      column(6,
                        tags$a(href = "https://dcstats.org/FFT/",
                               target = "_blank",
                               class = "btn btn-primary btn-sm",
                               style = "margin:4px;",
                               "📖 Lire le manuel en ligne")
                      ),
                      column(6,
                        tags$a(href = "https://dcstats.org/FFT/ManuelFFT.pdf",
                               target = "_blank",
                               class = "btn btn-outline-primary btn-sm",
                               style = "margin:4px;",
                               "⬇ Télécharger en PDF")
                      )
                    )
                  ), p(),
                  h4(strong("📚 Références"), style = "color:#1a3a5c;"),
                  tags$ul(style = "line-height:2em;",
                    tags$li("Bracewell, R. N. (2000). ",
                            em("The Fourier Transform and Its Applications"), ". McGraw-Hill."),
                    tags$li("Oppenheim & Schafer (2010). ",
                            em("Discrete-Time Signal Processing"), ". Prentice Hall."),
                    tags$li("Mallat, S. (2009). ",
                            em("A Wavelet Tour of Signal Processing"), ". Academic Press."),
                    tags$li("Gabor, D. (1946). Theory of communication. ",
                            em("Journal of the IEE"), ", 93(26), 429–457.")
                  ),
                  p(style = "text-align:right; color:#888; font-size:0.85em;",
                    "Application développée avec R Shiny — version 3, décembre 2026")
                )
              )
            ), # fin Introduction

            nav_panel("🎓 Concepts",
              div(class = "concept-box",
                h4(strong("De la sinusoïde au spectre")),
                p("Tout signal peut être décomposé en une somme de sinusoïdes pures ",
                  "(Fourier, 1822). La TF calcule cette décomposition. ",
                  "La TF inverse la reconstruit exactement.")
              ),
              fluidRow(
                column(6,
                  card(card_header("1. Une sinusoïde et ses paramètres"),
                    div(class = "formula-box",
                        "$$x(t)=A\\sin(2\\pi f t+\\phi)$$"),
                    sliderInput("demo_amp",   "$A$ — Amplitude :", 0.1, 3, 1.0, 0.1),
                    sliderInput("demo_freq",  "$f$ — Fréquence :", 0.01, 0.25, 0.05, 0.01),
                    sliderInput("demo_phase", "$\\phi$ — Phase (rad) :", 0, 2*pi, 0, 0.1),
                    plotOutput("demo_sin", height = "180px")
                  )
                ),
                column(6,
                  card(card_header("2. Somme → signal complexe"),
                    sliderInput("demo_amp2",  "$A_2$ :", 0.1, 3, 0.5, 0.1),
                    sliderInput("demo_freq2", "$f_2$ :", 0.01, 0.25, 0.13, 0.01),
                    plotOutput("demo_sum",    height = "180px"),
                    card_header("3. La TF retrouve $f_1$ et $f_2$"),
                    plotOutput("demo_fft",    height = "160px")
                  )
                )
              ),
              fluidRow(
                column(6,
                  card(card_header("4. Formules"),
                    div(class = "formula-box",
                      "$$X(f)=\\int_{-\\infty}^{+\\infty}x(t)\\,e^{-2\\pi ift}\\,dt$$"),
                    div(class = "formula-box",
                      "$$X_k=\\sum_{n=0}^{N-1}x_n\\,e^{-2\\pi ikn/N}\\quad\\text{(TFD)}$$"),
                    helpText("$|X(f)|$ = amplitude  $\\cdot$  $\\arg X(f)$ = phase  $\\cdot$",
                             "FFT : $O(N\\log N)$ au lieu de $O(N^2)$")
                  )
                ),
                column(6,
                  card(card_header("5. Transformée inverse"),
                    div(class = "formula-box",
                      "$$x(t)=\\int_{-\\infty}^{+\\infty}X(f)\\,e^{+2\\pi ift}\\,df$$"),
                    div(class = "concept-box",
                      "La TF est ", strong("réversible"), " : modifier le spectre puis ",
                      "appliquer la TFI reconstruit un signal modifié. ",
                      "C'est le principe du filtrage (onglet 🎛).")
                  )
                )
              ),
              fluidRow(
                column(6,
                  card(card_header("6. Propriétés fondamentales"),
                    div(class = "thm-box",
                      tags$table(style = "width:100%; font-size:.9em;",
                        tags$tr(
                          tags$td(strong("Linéarité :")),
                          tags$td("$$\\mathcal{F}\\{ax+by\\}=aX+bY$$")
                        ),
                        tags$tr(
                          tags$td(strong("Décalage :")),
                          tags$td("$$\\mathcal{F}\\{x(t-\\tau)\\}=e^{-2\\pi if\\tau}X(f)$$")
                        ),
                        tags$tr(
                          tags$td(strong("Parseval :")),
                          tags$td("$$\\sum|x_n|^2=\\frac{1}{N}\\sum|X_k|^2$$")
                        ),
                        tags$tr(
                          tags$td(strong("Convolution :")),
                          tags$td("$$\\mathcal{F}\\{x*h\\}=X(f)\\cdot H(f)$$")
                        )
                      )
                    ),
                    helpText("Explorez chaque théorème dans l'onglet 📐 Théorèmes.")
                  )
                ),
                column(6,
                  card(card_header("7. Applications"),
                    tags$table(class = "table table-sm table-borderless",
                      style = "font-size:.88em;",
                      tags$tbody(
                        tags$tr(
                          tags$td("🎵"),
                          tags$td(strong("Audio")),
                          tags$td("Compression MP3, égaliseur, détection de notes")
                        ),
                        tags$tr(
                          tags$td("🏥"),
                          tags$td(strong("Médecine")),
                          tags$td("ECG, EEG, IRM, analyse vocale")
                        ),
                        tags$tr(
                          tags$td("📡"),
                          tags$td(strong("Télécoms")),
                          tags$td("WiFi, 5G, modulation de fréquence")
                        ),
                        tags$tr(
                          tags$td("🌍"),
                          tags$td(strong("Géophysique")),
                          tags$td("Séismes, ondes sismiques P et S")
                        ),
                        tags$tr(
                          tags$td("📈"),
                          tags$td(strong("Finance")),
                          tags$td("Cycles économiques, détection de tendances")
                        ),
                        tags$tr(
                          tags$td("🔬"),
                          tags$td(strong("Sciences")),
                          tags$td("Spectroscopie, analyse d'images, optique")
                        )
                      )
                    ),
                    helpText("Chargez vos propres données dans l'onglet 📂 Signal réel.")
                  )
                )
              )
            ) # fin Concepts

          ) # fin navset_tab Démarrage
        ), # fin nav_panel Démarrage

        # ══════════════════════════════════════════════════════════════════
        # SIGNAL : Construction + Reconstruction
        # ══════════════════════════════════════════════════════════════════
        nav_panel("📡 Signal",
          navset_tab(

            nav_panel("📐 Construction",
              div(class = "concept-box",
                "Le signal total est la ", strong("somme de toutes les composantes"),
                " plus le bruit. Observez comment chaque sinusoïde contribue à la forme finale."
              ),
              card(card_header("Composantes individuelles"),
                   plotlyOutput("plot_composantes", height = "300px")),
              card(card_header("Signal total (somme + bruit)"),
                   plotlyOutput("plot_signal_total", height = "220px"))
            ),

            nav_panel("🔁 Reconstruction",
              div(class = "concept-box",
                "La TF trie les composantes par puissance décroissante. ",
                "En les ajoutant une par une, on voit le signal se reconstruire. ",
                "Le théorème de Parseval garantit que l'énergie converge :",
                "$$\\sum_{n}|x_n|^2 = \\frac{1}{N}\\sum_{k}|X_k|^2$$"
              ),
              fluidRow(
                column(12,
                  div(style = "display:flex; align-items:center; gap:6px;",
                    tags$label("Nombre de composantes spectrales incluses :"),
                    popover(
                      trigger = icon("circle-info", class = "info-pop"),
                      title = "Reconstruction progressive",
                      "Les composantes sont triées par puissance décroissante — les plus importantes d'abord.",
                      tags$ul(style = "margin:4px 0 0 0; padding-left:16px;",
                        tags$li("k = 1 : seule la fréquence dominante"),
                        tags$li("Utilisez ▶ pour animer automatiquement"),
                        tags$li("L'erreur (bas droite) converge vers 0"),
                        tags$li("L'énergie (haut droite) converge vers 100 %")
                      )
                    )
                  ),
                  sliderInput("n_recons", NULL,
                              min = 1, max = 50, value = 1, step = 1,
                              width = "100%", animate = animationOptions(interval = 400))
                )
              ),
              fluidRow(
                column(8,
                  card(card_header("Signal original vs reconstruit"),
                       plotlyOutput("plot_recons_signal", height = "280px"))
                ),
                column(4,
                  card(card_header("Convergence de l'énergie (Parseval)"),
                       plotlyOutput("plot_parseval", height = "280px"))
                )
              ),
              fluidRow(
                column(6,
                  card(card_header("Spectre — incluses (rouge) vs exclues (gris)"),
                       plotlyOutput("plot_recons_spec", height = "240px"))
                ),
                column(6,
                  card(card_header("Erreur quadratique de reconstruction"),
                       plotlyOutput("plot_recons_err",  height = "240px"))
                )
              ),
              fluidRow(
                column(8,
                  card(
                    card_header(div(style = "display:flex; align-items:center; gap:6px;",
                      "ACF du résidu — le résidu est-il du bruit blanc?",
                      tooltip(
                        trigger = icon("circle-info", class = "info-tt"),
                        "Si k composantes capturent toute la structure du signal, le résidu doit être du bruit blanc : aucune autocorrélation significative au-delà du lag 0. Les barres hors des bandes rouges indiquent une structure résiduelle non capturée — augmentez k."
                      )
                    )),
                    plotOutput("plot_recons_acf", height = "220px")
                  )
                ),
                column(4,
                  card(card_header("Diagnostic du résidu"),
                       uiOutput("recons_diag"))
                )
              )
            )

          ) # fin navset_tab Signal
        ), # fin nav_panel Signal
        nav_panel("📊 Analyse spectrale",
          div(class = "concept-box",
            "Les pics dans le spectre correspondent aux composantes du signal. ",
            "L'axe x = fréquence, la hauteur = amplitude. ",
            "L'onglet Phase montre l'information de phase, souvent négligée."
          ),
          navset_tab(
            nav_panel("Amplitude & Puissance",
              fluidRow(
                column(6,
                  card(card_header("Spectre d'amplitude $|X(f)|$"),
                       plotlyOutput("plot_amplitude", height = "280px"))
                ),
                column(6,
                  card(card_header("Spectre de puissance $|X(f)|^2$"),
                       plotlyOutput("plot_puissance", height = "280px"))
                )
              ),
              card(card_header("Pics détectés"),
                   DTOutput("tbl_pics"))
            ),
            nav_panel("Phase",
              div(class = "concept-box",
                "Le spectre de phase $\\arg X(f)$ est souvent ignoré, mais il porte ",
                "autant d'information que l'amplitude. ",
                "Un décalage temporel modifie la phase sans toucher à l'amplitude."
              ),
              fluidRow(
                column(6,
                  card(card_header("Spectre de phase $\\arg X(f)$"),
                       plotlyOutput("plot_phase_spec", height = "280px"))
                ),
                column(6,
                  card(card_header("Représentation polaire $X(f)$"),
                       plotlyOutput("plot_polar",      height = "280px"))
                )
              )
            ),

            nav_panel("Fuite spectrale",
              div(class = "concept-box",
                "La FFT suppose que les ", strong("N"), " points forment une période complète. ",
                "Si une sinusoïde n'accomplit pas un nombre entier de cycles (f·N non entier), ",
                "son énergie « fuit » vers les fréquences voisines : un seul pic devient une bosse ",
                "entourée de lobes. C'est pourquoi deux sinusoïdes peuvent exiger une quinzaine de ",
                "composantes pour atteindre 95 % de l'énergie."
              ),
              fluidRow(
                column(4,
                  card(card_header("Réglages"),
                    sliderInput("fuite_f", "Fréquence de la sinusoïde :",
                                min = 0.04, max = 0.07, value = 0.05, step = 0.0005),
                    numericInput("fuite_n", "Nombre de points N :", value = 512,
                                 min = 64, max = 4096, step = 64),
                    selectInput("fuite_win", "Fenêtre :",
                                choices = c("Rectangulaire (aucune)" = "rect", "Hanning" = "hanning",
                                            "Hamming" = "hamming", "Blackman" = "blackman")),
                    sliderInput("fuite_pad", "Bourrage de zéros (facteur) :",
                                min = 1, max = 8, value = 1, step = 1),
                    helpText("Le bourrage de zéros interpole le spectre (courbe plus lisse) ",
                             "mais n'améliore pas la résolution : il ne crée aucune information.")
                  )
                ),
                column(8,
                  card(card_header("Spectre d'amplitude (dB) — points = grille FFT d'origine"),
                       plotOutput("fuite_plot", height = "330px")),
                  card(card_header("Diagnostic"), uiOutput("fuite_diag"))
                )
              )
            ),

            nav_panel("Repliement",
              div(class = "concept-box",
                "Échantillonner, c'est ne garder qu'une valeur par point. Une oscillation de fréquence ",
                "supérieure à la ", strong("fréquence de Nyquist"), " (0,5 cycle/point) ne peut pas être ",
                "représentée : elle se « replie » et apparaît à une fréquence plus basse, ",
                "$f_{\\text{app}} = |f - \\text{arrondi}(f)|$. C'est le ", strong("repliement"),
                " (aliasing), qui explique les roues de voiture qui semblent tourner à l'envers au cinéma."
              ),
              fluidRow(
                column(4,
                  card(card_header("Réglages"),
                    sliderInput("alias_f", "Fréquence vraie (cycles/point) :",
                                min = 0.02, max = 1.5, value = 0.1, step = 0.01),
                    sliderInput("alias_n", "Points affichés :", min = 20, max = 80,
                                value = 40, step = 5),
                    uiOutput("alias_diag")
                  )
                ),
                column(8,
                  card(card_header("Signal continu (gris) et échantillons (points)"),
                       plotOutput("alias_time", height = "250px")),
                  card(card_header("Spectre des échantillons (N = 512)"),
                       plotOutput("alias_spec", height = "220px"))
                )
              )
            ),

            nav_panel("Stationnarité",
              div(class = "thm-box",
                strong("Pourquoi la stationnarité est-elle importante?"), br(),
                "La FFT suppose implicitement que le signal est ", strong("stationnaire"),
                " — c'est-à-dire que ses propriétés statistiques (moyenne, variance, spectre) ",
                "ne changent pas dans le temps. Analyser un signal non-stationnaire par FFT ",
                "donne un spectre ", em("moyen"), " qui peut masquer des changements importants. ",
                "Si le signal n'est pas stationnaire, le ", strong("spectrogramme"),
                " (onglet Avancé) est plus approprié."
              ),
              fluidRow(
                column(6,
                  card(card_header("Test ADF — Augmented Dickey-Fuller"),
                    div(class = "concept-box",
                      "$H_0$ : le signal contient une racine unitaire (non-stationnaire). ",
                      "$H_1$ : le signal est stationnaire. ",
                      "Un p < 0,05 conduit au rejet de $H_0$ → signal stationnaire."
                    ),
                    uiOutput("stat_adf")
                  )
                ),
                column(6,
                  card(card_header("Test KPSS — Kwiatkowski-Phillips-Schmidt-Shin"),
                    div(class = "concept-box",
                      "$H_0$ : le signal est stationnaire. ",
                      "$H_1$ : le signal contient une racine unitaire (non-stationnaire). ",
                      "Un p < 0,05 conduit au rejet de $H_0$ → signal non-stationnaire."
                    ),
                    uiOutput("stat_kpss")
                  )
                )
              ),
              fluidRow(
                column(6,
                  card(card_header("Signal et moyenne mobile (tendance)"),
                       plotlyOutput("stat_trend", height = "260px"))
                ),
                column(6,
                  card(card_header("Autocorrélation (ACF) — détection de structure temporelle"),
                       plotOutput("stat_acf", height = "260px"))
                )
              ),
              card(card_header("🔍 Conclusion et recommandations"),
                   uiOutput("stat_conclusion"))
            )
          )
        ),

        # ══════════════════════════════════════════════════════════════════
        # ANALYSE SPECTRALE
        # ══════════════════════════════════════════════════════════════════
        nav_panel("🎛 Filtrage",
          div(class = "concept-box",
            "Filtrer = multiplier le spectre par un masque puis appliquer la TFI. ",
            "Trois approches : masque rectangulaire (coupure brutale), masque à transition douce, ",
            "et filtre de Wiener (pondération selon le rapport signal/bruit). ",
            "En simulation, le signal pur est connu : chaque filtre est jugé par son écart au signal pur."
          ),
          # ── Contrôles de filtrage (déplacés depuis le sidebar) ──────────
          wellPanel(style = "background:#f0f4f8; border:1px solid #ccc; padding:12px;",
            fluidRow(
              column(3,
                div(style = "display:flex; align-items:center; gap:5px;",
                  h6(strong("Bande à conserver :")),
                  tooltip(
                    trigger = icon("circle-info", class = "info-tt"),
                    "Bornes de la bande de fréquences (cycles/point, ∈ [0, 0.5]). Les fréquences hors de cette plage seront supprimées — ou conservées si coupe-bande."
                  )
                ),
                numericInput("f_low",  "f min :", value = 0.00,
                             min = 0, max = 0.5, step = 0.005),
                numericInput("f_high", "f max :", value = 0.50,
                             min = 0, max = 0.5, step = 0.005)
              ),
              column(3,
                div(style = "display:flex; align-items:center; gap:5px;",
                  h6(strong("Type de filtre :")),
                  popover(
                    trigger = icon("circle-info", class = "info-pop"),
                    title = "Types de filtres",
                    tags$ul(style = "margin:0; padding-left:16px;",
                      tags$li(strong("Passe-bande :"), " conserve [f_min, f_max]"),
                      tags$li(strong("Passe-bas :"),   " conserve [0, f_max]"),
                      tags$li(strong("Passe-haut :"),  " conserve [f_min, 0.5]"),
                      tags$li(strong("Coupe-bande :"), " supprime [f_min, f_max]")
                    )
                  )
                ),
                radioButtons("filtre_type", NULL,
                             choices = c("Passe-bande" = "band", "Passe-bas"  = "low",
                                         "Passe-haut"  = "high","Coupe-bande" = "notch"),
                             selected = "band")
              ),
              column(3,
                div(style = "display:flex; align-items:center; gap:5px;",
                  h6(strong("Transition du masque :")),
                  tooltip(
                    trigger = icon("circle-info", class = "info-tt"),
                    "0 = coupure rectangulaire (filtre « idéal »). Une valeur positive remplace la marche par une transition en cosinus de cette largeur (cycles/point) : les oscillations de Gibbs diminuent."
                  )
                ),
                sliderInput("f_largeur", NULL, min = 0, max = 0.1, value = 0, step = 0.005)
              ),
              column(3,
                div(style = "display:flex; align-items:center; gap:5px;",
                  h6(strong("Mesure de Gibbs :")),
                  tooltip(
                    trigger = icon("circle-info", class = "info-tt"),
                    "Pour l'onde carrée, l'application mesure le dépassement du signal filtré au voisinage des sauts, en % de la hauteur du saut (≈ 9 % pour une coupure brutale). Une somme de sinusoïdes n'a pas de saut : pas de Gibbs."
                  )
                ),
                checkboxInput("show_gibbs", "Marquer le dépassement maximal", TRUE)
              )
            )
          ),
          navset_tab(

            nav_panel("Filtre idéal & Gibbs",
              div(class = "warn-box",
                strong("⚠ Phénomène de Gibbs"), " : supprimer brutalement les hautes fréquences d'un ",
                "signal qui présente un ", strong("saut"), " (onde carrée, dent de scie) crée des ",
                "oscillations près du saut, avec un dépassement d'environ 9 % de sa hauteur, quel que soit N. ",
                "Chargez l'exemple « Onde carrée (Gibbs) », appliquez un passe-bas, puis augmentez la ",
                strong("transition du masque"), " pour atténuer les oscillations."
              ),
              uiOutput("gibbs_mesure"),
              fluidRow(
                column(6,
                  card(card_header("Masque fréquentiel"),
                       plotlyOutput("plot_masque",      height = "240px"))
                ),
                column(6,
                  card(card_header("Signal original vs filtré"),
                       plotlyOutput("plot_reconstruit", height = "240px"))
                )
              ),
              fluidRow(
                column(6,
                  card(card_header("Spectre filtré"),
                       plotlyOutput("plot_spectre_filtre", height = "220px"))
                ),
                column(6,
                  card(card_header("Résidu (signal soustrait)"),
                       plotlyOutput("plot_residu",         height = "220px"))
                )
              ),
              card(card_header("Interprétation"), uiOutput("filtre_interp"))
            ),

            nav_panel("Fenêtrage spectral",
              div(class = "concept-box",
                "Une fenêtre multiplie le ", strong("signal"), " avant la FFT pour réduire la ",
                strong("fuite spectrale"), " (leakage), due à la coupure brutale du signal dans le temps. ",
                "Compromis : élargissement du lobe principal vs atténuation des lobes secondaires. ",
                "Ne pas confondre avec la transition douce du ", strong("masque"),
                " de filtrage, qui atténue Gibbs, dû à la coupure brutale du spectre : ",
                "ce sont deux problèmes duaux."
              ),
              fluidRow(
                column(6,
                  card(card_header("Forme des 4 fenêtres dans le temps"),
                       plotOutput("plot_wins_time", height = "260px"))
                ),
                column(6,
                  card(card_header("Réponse fréquentielle des fenêtres (dB)"),
                       plotOutput("plot_wins_freq", height = "260px"))
                )
              ),
              fluidRow(
                column(12,
                  card(card_header("Effet sur le spectre du signal courant"),
                       plotlyOutput("plot_wins_effect", height = "260px"))
                )
              )
            ),

            nav_panel("Filtre de Wiener",
              div(class = "thm-box",
                strong("Filtre de Wiener"), " : parmi les filtres qui multiplient chaque fréquence ",
                "par un gain, celui qui minimise l'erreur quadratique moyenne par rapport au signal utile.",
                "$$H(f)=\\frac{S(f)}{S(f)+N\\sigma^2}$$",
                "où $S(f)$ est la puissance du signal utile et $N\\sigma^2$ celle du bruit blanc à chaque fréquence. ",
                "Là où le signal domine, $H \\approx 1$ ; là où le bruit domine, $H \\approx 0$. ",
                "Le gain est réel et positif : la phase est préservée."
              ),
              radioButtons("wiener_mode", "Puissance du bruit et du signal :", inline = TRUE,
                           choices = c("Estimées sur le signal observé" = "estime",
                                       "Connues (oracle, borne idéale)" = "oracle")),
              fluidRow(
                column(6,
                  card(card_header("Réponse du filtre de Wiener $H(f)$"),
                       plotlyOutput("plot_wiener_H",   height = "260px"))
                ),
                column(6,
                  card(card_header("Signal filtré (Wiener) vs original"),
                       plotlyOutput("plot_wiener_sig", height = "260px"))
                )
              ),
              fluidRow(
                column(7,
                  card(card_header("Écart RMS au signal pur (plus bas = meilleur)"),
                       plotlyOutput("plot_wiener_cmp", height = "240px"))
                ),
                column(5,
                  card(card_header("Lecture"), uiOutput("wiener_interp"))
                )
              )
            )
          )
        ),

        # ══════════════════════════════════════════════════════════════════
        # 6. THÉORÈMES
        # ══════════════════════════════════════════════════════════════════
        nav_panel("📐 Théorèmes",
          navset_tab(

            nav_panel("Décalage temporel",
              div(class = "thm-box",
                "$$\\mathcal{F}\\{x(t-\\tau)\\} = e^{-2\\pi i f\\tau}\\cdot X(f)$$",
                "Un décalage temporel de $\\tau$ ", strong("n'affecte pas l'amplitude"),
                " du spectre, mais ", strong("fait tourner la phase"), " de $-2\\pi f\\tau$."
              ),
              div(style = "display:flex; align-items:center; gap:6px;",
                tags$label("Décalage τ (en points) :"),
                tooltip(
                  trigger = icon("circle-info", class = "info-tt"),
                  "Décale le signal circulairement de τ points. Le spectre d'amplitude reste identique — un décalage temporel ne change pas les fréquences présentes, seulement leur phase. τ = 0 : signal non décalé."
                )
              ),
              sliderInput("thm_tau", NULL, min = 0, max = 100, value = 0, step = 1),
              fluidRow(
                column(4,
                  card(card_header("Signal décalé"),
                       plotOutput("thm_shift_time", height = "220px"))
                ),
                column(4,
                  card(card_header("Spectre d'amplitude — inchangé"),
                       plotOutput("thm_shift_amp",  height = "220px"))
                ),
                column(4,
                  card(card_header("Spectre de phase — rotation"),
                       plotOutput("thm_shift_phase", height = "220px"))
                )
              )
            ),

            nav_panel("Dualité temps-fréquence",
              div(class = "thm-box",
                "$$\\mathcal{F}\\{x(at)\\} = \\frac{1}{|a|}X\\!\\left(\\frac{f}{a}\\right)$$",
                "Comprimer le signal dans le temps ", strong("dilate"),
                " son spectre, et vice-versa. Impossible d'avoir haute résolution ",
                "simultanément en temps ET en fréquence."
              ),
              div(style = "display:flex; align-items:center; gap:6px;",
                tags$label("Facteur d'échelle a :"),
                tooltip(
                  trigger = icon("circle-info", class = "info-tt"),
                  "Le graphique trace x(at). a > 1 : signal comprimé dans le temps (« joué plus vite ») → spectre dilaté, les fréquences sont multipliées par a. a < 1 : signal étiré → spectre comprimé. a = 1 : référence grise. Si une fréquence f·a dépasse 0,5, elle se replie (voir Analyse spectrale → Repliement)."
                )
              ),
              sliderInput("thm_scale", NULL, min = 0.25, max = 4, value = 1, step = 0.25),
              uiOutput("thm_scale_alias"),
              fluidRow(
                column(6,
                  card(card_header("Signal mis à l'échelle $x(at)$"),
                       plotOutput("thm_scale_time", height = "240px"))
                ),
                column(6,
                  card(card_header("Spectre résultant"),
                       plotOutput("thm_scale_freq", height = "240px"))
                )
              )
            ),

            nav_panel("Convolution = Multiplication",
              div(class = "thm-box",
                "$$\\mathcal{F}\\{x*h\\}=X(f)\\cdot H(f)$$",
                "La convolution temporelle (coûteuse : $O(N^2)$) équivaut à une ",
                "multiplication dans le domaine fréquentiel ($O(N\\log N)$ via FFT). ",
                "C'est pourquoi les filtres s'appliquent dans le domaine de Fourier."
              ),
              fluidRow(
                column(4,
                  card(card_header("Signal $x(t)$"),
                       plotOutput("thm_conv_x",   height = "180px")),
                  card(card_header("Filtre $h(t)$  (fenêtre gaussienne)"),
                       plotOutput("thm_conv_h",   height = "180px"))
                ),
                column(4,
                  card(card_header("Convolution $x*h$ (domaine temporel)"),
                       plotOutput("thm_conv_out", height = "380px"))
                ),
                column(4,
                  card(card_header("Vérification : $\\mathcal{F}^{-1}\\{X\\cdot H\\}$"),
                       plotOutput("thm_conv_fft", height = "180px")),
                  card(card_header("Erreur max entre les deux méthodes"),
                       uiOutput("thm_conv_err"))
                )
              )
            ),

            nav_panel("Parseval",
              div(class = "thm-box",
                "$$\\sum_{n=0}^{N-1}|x_n|^2 = \\frac{1}{N}\\sum_{k=0}^{N-1}|X_k|^2$$",
                "L'énergie totale du signal est conservée par la TF. ",
                "Chaque composante spectrale contribue indépendamment à l'énergie totale."
              ),
              fluidRow(
                column(6,
                  card(card_header("Énergie par composante spectrale"),
                       plotlyOutput("thm_parseval_bar", height = "280px"))
                ),
                column(6,
                  card(card_header("Énergie cumulée — convergence"),
                       plotlyOutput("thm_parseval_cum", height = "280px"))
                )
              ),
              card(card_header("Vérification numérique"),
                   uiOutput("thm_parseval_check"))
            ),

            nav_panel("Linéarité",
              div(class = "thm-box",
                "$$\\mathcal{F}\\{ax(t) + by(t)\\} = a\\,\\mathcal{F}\\{x(t)\\} + b\\,\\mathcal{F}\\{y(t)\\}$$",
                "La TF est une ", strong("transformation linéaire"), " : le spectre d'une combinaison ",
                "linéaire de signaux est la même combinaison linéaire de leurs spectres. ",
                "C'est la propriété fondamentale qui permet la ", strong("superposition"),
                " et justifie l'analyse de Fourier elle-même."
              ),
              fluidRow(
                column(3,
                  card(card_header("Coefficients"),
                    div(style = "display:flex; align-items:center; gap:5px;",
                      tags$label("Coefficient a :"),
                      tooltip(
                        trigger = icon("circle-info", class = "info-tt"),
                        "Multiplie le signal x(t) — le signal simulé courant. Observez que le spectre est simplement mis à l'échelle par |a|."
                      )
                    ),
                    sliderInput("lin_a", NULL, min = -3, max = 3, value = 1, step = 0.25),
                    div(style = "display:flex; align-items:center; gap:5px;",
                      tags$label("Coefficient b :"),
                      tooltip(
                        trigger = icon("circle-info", class = "info-tt"),
                        "Multiplie le signal y(t) — une deuxième sinusoïde de fréquence différente. b négatif inverse le signal."
                      )
                    ),
                    sliderInput("lin_b", NULL, min = -3, max = 3, value = 1, step = 0.25),
                    hr(),
                    div(style = "display:flex; align-items:center; gap:5px;",
                      tags$label("Fréquence de y(t) :"),
                      tooltip(
                        trigger = icon("circle-info", class = "info-tt"),
                        "Choisissez une fréquence distincte de celles du signal courant pour voir clairement deux pics séparés dans le spectre."
                      )
                    ),
                    sliderInput("lin_fy", NULL, min = 0.05, max = 0.45, value = 0.20, step = 0.01),
                    sliderInput("lin_ay", "Amplitude de y(t) :", min = 0.1, max = 3, value = 1, step = 0.1)
                  )
                ),
                column(9,
                  fluidRow(
                    column(6,
                      card(card_header("Signaux x(t) et y(t)"),
                           plotlyOutput("thm_lin_xy",    height = "220px"))
                    ),
                    column(6,
                      card(card_header("Combinaison ax(t) + by(t)"),
                           plotlyOutput("thm_lin_comb",  height = "220px"))
                    )
                  ),
                  fluidRow(
                    column(6,
                      card(card_header("Spectres de x et y séparément"),
                           plotlyOutput("thm_lin_specs",  height = "220px"))
                    ),
                    column(6,
                      card(card_header("Vérification : ℱ{ax+by} = aX(f) + bY(f)"),
                           plotlyOutput("thm_lin_verif",  height = "220px"))
                    )
                  ),
                  card(card_header("Erreur de vérification numérique"),
                       uiOutput("thm_lin_err"))
                )
              )
            )
          )
        ),

        # ══════════════════════════════════════════════════════════════════
        # 7. AVANCÉ
        # ══════════════════════════════════════════════════════════════════
        nav_panel("🔬 Avancé",
          navset_tab(

            nav_panel("Spectrogramme",
              div(class = "concept-box",
                strong("TFCT"), " (Transformée de Fourier à Court Terme) : ",
                "FFT calculée sur des fenêtres glissantes. Montre l'évolution ",
                "des fréquences dans le temps."
              ),
              fluidRow(
                column(4,
                  div(style = "display:flex; align-items:center; gap:5px;",
                    tags$label("Type de fenêtre :"),
                    popover(
                      trigger = icon("circle-info", class = "info-pop"),
                      title = "Fenêtres d'analyse",
                      tags$ul(style = "margin:0; padding-left:16px;",
                        tags$li(strong("Rectangulaire :"), " aucune pondération — Gibbs visible"),
                        tags$li(strong("Hanning/Hamming :"), " bon compromis général"),
                        tags$li(strong("Blackman :"), " lobes secondaires très atténués")
                      )
                    )
                  ),
                  selectInput("win_type", NULL,
                              choices = c("Rectangulaire" = "rect", "Hanning"  = "hanning",
                                          "Hamming"       = "hamming","Blackman" = "blackman"),
                              selected = "hanning")
                ),
                column(4,
                  div(style = "display:flex; align-items:center; gap:5px;",
                    tags$label("Taille de fenêtre :"),
                    tooltip(
                      trigger = icon("circle-info", class = "info-tt"),
                      "Compromis temps/fréquence : petite fenêtre → bonne résolution temporelle, mauvaise fréquentielle. Grande → inverse. Voir Avancé → Principe d'incertitude."
                    )
                  ),
                  numericInput("win_size", NULL,
                               value = 128, min = 32, max = 512, step = 32)
                )
              ),
              card(card_header("Spectrogramme"),
                   plotOutput("plot_spectro", height = "360px"))
            ),

            nav_panel("Principe d'incertitude",
              div(class = "thm-box",
                "$$\\Delta t \\cdot \\Delta f \\geq \\frac{1}{4\\pi}$$",
                strong("Principe de Gabor-Heisenberg"), " : on ne peut pas avoir ",
                "simultanément une haute résolution temporelle ET fréquentielle. ",
                "Augmenter la fenêtre améliore $\\Delta f$ mais dégrade $\\Delta t$."
              ),
              div(style = "display:flex; align-items:center; gap:6px;",
                tags$label("Taille de fenêtre (points) :"),
                tooltip(
                  trigger = icon("circle-info", class = "info-tt"),
                  "Augmentez : Δf diminue (meilleure résolution fréquentielle) mais Δt augmente (résolution temporelle dégradée). Δt et Δf sont des écarts-types (largeurs quadratiques moyennes) de |w(t)|² et |W(f)|² : leur produit ne peut jamais descendre sous 1/(4π) ≈ 0,0796, borne atteinte seulement par la gaussienne."
                )
              ),
              sliderInput("gabor_win", NULL,
                          min = 8, max = 512, value = 64, step = 8),
              fluidRow(
                column(6,
                  card(card_header("Fenêtre temporelle"),
                       plotOutput("gabor_time",   height = "200px")),
                  card(card_header("Résolution fréquentielle"),
                       plotOutput("gabor_freq",   height = "200px"))
                ),
                column(6,
                  card(card_header("Produit $\\Delta t \\cdot \\Delta f$ vs borne $1/(4\\pi)$"),
                       plotOutput("gabor_product", height = "420px"),
                       uiOutput("gabor_text"))
                )
              )
            ),

            nav_panel("Ondelettes",
              div(class = "concept-box",
                "Les ondelettes offrent une résolution temporelle variable selon l'échelle — ",
                "bonne résolution temporelle aux hautes fréquences, bonne résolution ",
                "fréquentielle aux basses fréquences. Avantage sur la TFCT pour les ",
                "signaux non-stationnaires."
              ),
              fluidRow(
                column(4,
                  div(style = "display:flex; align-items:center; gap:5px;",
                    tags$label("Ondelette :"),
                    popover(
                      trigger = icon("circle-info", class = "info-pop"),
                      title = "Familles d'ondelettes",
                      tags$ul(style = "margin:0; padding-left:16px;",
                        tags$li(strong("Haar :"), " discontinue, idéale pour signaux carrés"),
                        tags$li(strong("Daubechies 4/6 :"), " lisse, usage général"),
                        tags$li(strong("LA8 :"), " « least asymmetric » : presque symétrique, phase presque linéaire")
                      )
                    )
                  ),
                  selectInput("wav_type", NULL,
                              choices = c("Haar" = "haar","Daubechies 4" = "d4",
                                          "Daubechies 6" = "d6","LA8" = "la8"),
                              selected = "d4")
                ),
                column(4,
                  div(style = "display:flex; align-items:center; gap:5px;",
                    tags$label("Niveaux :"),
                    tooltip(
                      trigger = icon("circle-info", class = "info-tt"),
                      "Profondeur de décomposition. Niveau 1 = hautes fréquences seulement. Niveau max = structure globale. Maximum possible : log₂(N) − 1."
                    )
                  ),
                  numericInput("wav_lev", NULL, value = 4, min = 1, max = 8)
                )
              ),
              card(card_header("Décomposition en ondelettes"),
                   plotOutput("plot_ondelettes", height = "360px"))
            ),

            nav_panel("Attracteur & Phase",
              div(class = "concept-box",
                "Phase plot avec délai $\\tau$ (théorème de Takens) : ",
                "$(x(t),\\, x(t+\\tau),\\, x(t+2\\tau))$. ",
                "Une sinusoïde → ellipse ; deux sinusoïdes de fréquences incommensurables → tore. ",
                "Un système chaotique → attracteur étrange. Attention : le preset « Signal chaotique » ",
                "est une somme de sinusoïdes (quasi périodique), pas un système chaotique."
              ),
              div(style = "display:flex; align-items:center; gap:6px;",
                tags$label("Délai τ :"),
                popover(
                  trigger = icon("circle-info", class = "info-pop"),
                  title = "Délai de reconstruction (Takens)",
                  "Définit l'espace de reconstruction selon le théorème de Takens.",
                  tags$ul(style = "margin:4px 0 0 0; padding-left:16px;",
                    tags$li("τ = 1 : points consécutifs, corrélation maximale — plot très régulier"),
                    tags$li("τ optimal ≈ premier zéro de l'autocorrélation"),
                    tags$li("Pour une sinusoïde de fréquence f₀ : τ optimal ≈ 1/(4·f₀)")
                  )
                )
              ),
              sliderInput("tau_delay", NULL,
                          min = 1, max = 20, value = 1, step = 1,
                          width = "40%"),
              fluidRow(
                column(6,
                  card(card_header("Phase plot 2D — $(x(t),\\, x(t+\\tau))$"),
                       plotlyOutput("plot_phase2d", height = "300px"))
                ),
                column(6,
                  card(card_header("Attracteur 3D — $(x(t),\\, x(t+\\tau),\\, x(t+2\\tau))$"),
                       plotlyOutput("plot_phase3d", height = "300px"))
                )
              )
            ),

            nav_panel("Entropie spectrale",
              div(class = "thm-box",
                "$$H = -\\sum_k p_k \\log_2 p_k, \\quad p_k = \\frac{|X_k|^2}{\\sum|X_j|^2}$$",
                "L'entropie spectrale mesure la ", strong("complexité"), " du signal. ",
                "Un signal pur dont la fréquence tombe sur la grille FFT a $H \\approx 0$. ",
                "Le maximum $H_{\\max} = \\log_2 M$ ($M$ = nombre de fréquences du demi-spectre) ",
                "correspond à une énergie parfaitement uniforme ; un bruit blanc réel atteint environ 92 % ",
                "de ce maximum, car son spectre observé fluctue. ",
                "Utile pour distinguer signal de bruit et détecter des changements de régime."
              ),
              fluidRow(
                column(8,
                  card(card_header("Densité spectrale normalisée $p_k$"),
                       plotlyOutput("plot_entropy_spec", height = "280px"))
                ),
                column(4,
                  card(card_header("Entropie spectrale"),
                       uiOutput("entropy_gauge"))
                )
              )
            ),

            # ── Bruit coloré ─────────────────────────────────────────────
            nav_panel("Bruit coloré",
              div(class = "thm-box",
                "Les bruits colorés sont caractérisés par une densité spectrale de puissance ",
                "en $S(f) \\propto f^{-\\beta}$. La pente $\\beta$ définit la couleur :",
                tags$ul(style = "margin:.4rem 0 0 1rem;",
                  tags$li("$\\beta = 0$ — ", strong("bruit blanc"), " : toutes les fréquences équiprobables"),
                  tags$li("$\\beta = 1$ — ", strong("bruit rose"), " (1/f) : omniprésent en nature, finance, neurosciences"),
                  tags$li("$\\beta = 2$ — ", strong("bruit rouge"), " (brownien) : intégrale du bruit blanc"),
                  tags$li("$\\beta < 0$ — ", strong("bruit bleu/violet"), " : hautes fréquences dominantes")
                )
              ),
              fluidRow(
                column(4,
                  card(card_header("Paramètres"),
                    div(style = "display:flex; align-items:center; gap:5px;",
                      tags$label("Exposant β :"),
                      tooltip(
                        trigger = icon("circle-info", class = "info-tt"),
                        "β = 0 : bruit blanc. β = 1 : rose. β = 2 : rouge (brownien). β = -1 : bleu. β = -2 : violet. En échelle log-log, la pente du spectre = −β."
                      )
                    ),
                    sliderInput("noise_beta", NULL,
                                min = -2, max = 3, value = 0, step = 0.25),
                    uiOutput("noise_color_badge"),
                    hr(),
                    numericInput("noise_n", "Nombre de points :",
                                 value = 512, min = 128, max = 4096, step = 128),
                    actionBttn("noise_gen", "Générer", style = "unite",
                               color = "primary", size = "sm",
                               icon = icon("random"))
                  )
                ),
                column(8,
                  fluidRow(
                    column(6,
                      card(card_header("Signal temporel"),
                           plotlyOutput("noise_signal", height = "220px"))
                    ),
                    column(6,
                      card(card_header("Spectre de puissance (échelle log-log)"),
                           plotlyOutput("noise_spectrum", height = "220px"))
                    )
                  ),
                  fluidRow(
                    column(6,
                      card(card_header("Comparaison des 5 couleurs"),
                           plotlyOutput("noise_compare", height = "240px"))
                    ),
                    column(6,
                      card(card_header("Pente spectrale estimée vs théorique"),
                           uiOutput("noise_slope"))
                    )
                  ),
                  card(card_header("Pourquoi le spectre observé est-il si irrégulier ?"),
                    fluidRow(
                      column(7, plotOutput("noise_perio", height = "230px")),
                      column(5, helpText(
                        "Divisée par la puissance théorique, chaque ordonnée du périodogramme suit ",
                        "approximativement une loi exponentielle de moyenne 1 (un khi-deux à 2 degrés ",
                        "de liberté, divisé par 2) — quelle que soit la longueur N. Le périodogramme ",
                        "ne se stabilise donc pas quand N augmente : c'est pourquoi le R² de la ",
                        "régression log-log reste modéré et pourquoi on lisse les spectres (méthode de ",
                        "Welch, fenêtres de lissage)."))
                    )
                  )
                )
              )
            ),

            # ── Mode comparaison ─────────────────────────────────────────
            nav_panel("Comparaison",
              div(class = "concept-box",
                "Comparez deux signaux côte à côte — leurs spectres, leurs propriétés ",
                "et leurs différences. Utile pour comparer deux conditions expérimentales, ",
                "deux enregistrements, ou l'avant/après d'un traitement."
              ),
              fluidRow(
                column(6,
                  card(card_header("Signal A — paramètres"),
                    div(style = "display:flex; align-items:center; gap:5px;",
                      tags$label("Fréquence f_A :"),
                      tooltip(
                        trigger = icon("circle-info", class = "info-tt"),
                        "Fréquence dominante du signal A."
                      )
                    ),
                    sliderInput("cmp_fA", NULL,
                                min = 0.01, max = 0.45, value = 0.05, step = 0.01),
                    sliderInput("cmp_aA", "Amplitude A :", min = 0.1, max = 3, value = 1, step = 0.1),
                    sliderInput("cmp_noiseA", "Bruit A :", min = 0, max = 1, value = 0.05, step = 0.01)
                  )
                ),
                column(6,
                  card(card_header("Signal B — paramètres"),
                    div(style = "display:flex; align-items:center; gap:5px;",
                      tags$label("Fréquence f_B :"),
                      tooltip(
                        trigger = icon("circle-info", class = "info-tt"),
                        "Fréquence dominante du signal B."
                      )
                    ),
                    sliderInput("cmp_fB", NULL,
                                min = 0.01, max = 0.45, value = 0.15, step = 0.01),
                    sliderInput("cmp_aB", "Amplitude B :", min = 0.1, max = 3, value = 1, step = 0.1),
                    sliderInput("cmp_noiseB", "Bruit B :", min = 0, max = 1, value = 0.05, step = 0.01)
                  )
                )
              ),
              div(style = "text-align:center; margin-bottom:10px;",
                actionBttn("cmp_gen", "🔄 Régénérer les deux signaux",
                           style = "unite", color = "primary", size = "sm")
              ),
              fluidRow(
                column(6,
                  card(card_header("Signaux temporels A (bleu) et B (rouge)"),
                       plotlyOutput("cmp_time", height = "240px"))
                ),
                column(6,
                  card(card_header("Spectres d'amplitude superposés"),
                       plotlyOutput("cmp_spec", height = "240px"))
                )
              ),
              fluidRow(
                column(6,
                  card(card_header("Différence spectrale |X_A(f)| − |X_B(f)|"),
                       plotlyOutput("cmp_diff", height = "220px"))
                ),
                column(6,
                  card(card_header("Tableau comparatif"),
                       uiOutput("cmp_table"))
                )
              )
            )

          )  # fin navset_tab Avancé
        ),  # fin nav_panel Avancé
        # ══════════════════════════════════════════════════════════════════
        nav_panel("📂 Signal réel",
          navset_tab(

            # ── Chargement ───────────────────────────────────────────────
            nav_panel("Chargement",
              div(class = "concept-box",
                "Chargez un fichier contenant votre signal. ",
                strong("CSV/TXT"), " : une colonne de valeurs numériques. ",
                strong("WAV"), " : fichier audio (voix, musique, vibrations). ",
                strong("RDS"), " : objet R sauvegardé. ",
                "Si vous précisez la fréquence d'échantillonnage, ",
                "les axes s'afficheront en secondes et en Hz."
              ),
              fluidRow(
                column(5,
                  card(card_header("📁 Fichier source"),
                    fileInput("real_file", NULL,
                              accept = c(".csv", ".txt", ".wav", ".rds"),
                              placeholder = "CSV · WAV · TXT · RDS",
                              buttonLabel = "Parcourir…"),
                    div(style = "display:flex; align-items:center; gap:5px;",
                      tags$label("Fréquence d'échantillonnage (Hz) :"),
                      tooltip(
                        trigger = icon("circle-info", class = "info-tt"),
                        "Optionnel. Si fourni, l'axe x s'affiche en secondes et l'axe fréquence en Hz. Pour CSV sans métadonnées : laissez vide pour des fréquences normalisées [0, 0.5]."
                      )
                    ),
                    numericInput("real_fs", NULL,
                                 value = NA, min = 1, max = 192000, step = 1),
                    div(style = "display:flex; align-items:center; gap:5px;",
                      tags$label("Colonne du signal (CSV multi-colonnes) :"),
                      tooltip(
                        trigger = icon("circle-info", class = "info-tt"),
                        "Si votre CSV contient plusieurs colonnes (ex. t, signal, bruit), précisez le numéro ou nom de la colonne à analyser."
                      )
                    ),
                    uiOutput("real_col_ui"),
                    div(style = "display:flex; align-items:center; gap:5px; margin-top:8px;",
                      tags$label("Segment à analyser :"),
                      tooltip(
                        trigger = icon("circle-info", class = "info-tt"),
                        "Pour les longs signaux (audio), sélectionnez un segment. La FFT est optimale sur des puissances de 2 (1024, 2048…)."
                      )
                    ),
                    uiOutput("real_seg_ui")
                  )
                ),
                column(7,
                  card(card_header("👁 Aperçu du signal chargé"),
                    uiOutput("real_info"),
                    plotlyOutput("real_preview", height = "260px")
                  )
                )
              )
            ), # fin Chargement

            # ── Analyse spectrale ────────────────────────────────────────
            nav_panel("Spectre",
              div(class = "concept-box",
                "FFT appliquée au signal réel. Les pics correspondent aux ",
                "fréquences dominantes. L'axe x est en ",
                strong("Hz"), " si la fréquence d'échantillonnage est fournie, ",
                "sinon en fréquences normalisées [0, 0.5]."
              ),
              fluidRow(
                column(6,
                  card(card_header("Spectre d'amplitude"),
                       plotlyOutput("real_amplitude", height = "300px"))
                ),
                column(6,
                  card(card_header("Spectre de puissance"),
                       plotlyOutput("real_puissance", height = "300px"))
                )
              ),
              card(card_header("Pics détectés"),
                   DTOutput("real_pics"))
            ),

            # ── Filtrage ─────────────────────────────────────────────────
            nav_panel("Filtrage",
              div(class = "concept-box",
                "Appliquez un filtre au signal réel. Les bornes s'expriment ",
                "en ", strong("Hz"), " si fs est fourni, sinon en fréquences normalisées."
              ),
              wellPanel(style = "background:#f0f4f8; border:1px solid #ccc; padding:12px;",
                fluidRow(
                  column(3,
                    div(style = "display:flex; align-items:center; gap:5px;",
                      tags$label("Bande à conserver :"),
                      tooltip(
                        trigger = icon("circle-info", class = "info-tt"),
                        "En Hz si fs est fourni, sinon en fréquences normalisées [0, 0.5]."
                      )
                    ),
                    numericInput("real_f_low",  "f min :", value = 0,
                                 min = 0, step = 1),
                    numericInput("real_f_high", "f max :", value = 1000,
                                 min = 0, step = 1)
                  ),
                  column(3,
                    tags$label("Type de filtre :"),
                    radioButtons("real_filtre_type", NULL,
                                 choices = c("Passe-bande" = "band", "Passe-bas"  = "low",
                                             "Passe-haut"  = "high","Coupe-bande" = "notch"),
                                 selected = "low")
                  ),
                  column(3,
                    div(style = "display:flex; align-items:center; gap:5px;",
                      tags$label("Fenêtre :"),
                      tooltip(
                        trigger = icon("circle-info", class = "info-tt"),
                        "Une fenêtre de Hanning réduit la fuite spectrale dans le spectre affiché. Elle n'est pas appliquée au signal reconstruit, qu'elle déformerait (bords écrasés vers 0)."
                      )
                    ),
                    checkboxInput("real_window", "Spectre affiché avec fenêtre de Hanning", FALSE)
                  )
                )
              ),
              fluidRow(
                column(6,
                  card(card_header("Signal original vs filtré"),
                       plotlyOutput("real_filtered_sig", height = "280px"))
                ),
                column(6,
                  card(card_header("Spectre — avant et après filtrage"),
                       plotlyOutput("real_filtered_spec", height = "280px"))
                )
              ),
              card(card_header("Résidu"),
                   plotlyOutput("real_residu", height = "200px"))
            ),

            # ── Spectrogramme ────────────────────────────────────────────
            nav_panel("Spectrogramme",
              div(class = "concept-box",
                "Évolution des fréquences dans le temps — particulièrement ",
                "utile pour les signaux non-stationnaires (parole, séisme, ECG)."
              ),
              fluidRow(
                column(3,
                  selectInput("real_win_type", "Fenêtre :",
                              choices = c("Hanning" = "hanning", "Hamming" = "hamming",
                                          "Blackman" = "blackman", "Rectangulaire" = "rect"),
                              selected = "hanning")
                ),
                column(3,
                  numericInput("real_win_size", "Taille de fenêtre :",
                               value = 256, min = 32, max = 2048, step = 32)
                ),
                column(3,
                  numericInput("real_fmax", "Fréquence max (Hz) :",
                               value = 5000, min = 100, max = 22050, step = 100)
                ),
                column(3,
                  div(style = "margin-top:24px;",
                    checkboxInput("real_fmax_auto", "Auto (Nyquist)", value = FALSE)
                  )
                )
              ),
              card(card_header("Spectrogramme du signal réel"),
                   plotOutput("real_spectro", height = "400px"))
            ),

            # ── Interprétation ───────────────────────────────────────────
            nav_panel("🔍 Interprétation",
              div(class = "concept-box",
                "Analyse automatique du signal — statistiques descriptives, ",
                "structure fréquentielle, identification des composantes, ",
                "complexité et recommandations pour l'analyse."
              ),
              uiOutput("real_interpretation")
            )

          ) # fin navset_tab Signal réel
        ) # fin nav_panel Signal réel

      ) # fin navset_card_tab
    ) # fin mainPanel
  ) # fin sidebarLayout
) # fin page_fluid


# ============================================================================
# SERVER
# ============================================================================
server <- function(input, output, session) {

  # ── Panneau de gauche : masqué sur Démarrage et Signal réel ──────────────
  # On se fie à l'identifiant de l'onglet principal (input$onglet), et non au
  # texte des onglets : plusieurs sous-onglets portent le même nom.
  observeEvent(input$onglet, {
    sans <- input$onglet %in% c("📖 Démarrage", "📂 Signal réel")
    session$sendCustomMessage("hideShowSidebar", !sans)
  }, ignoreNULL = TRUE, ignoreInit = FALSE)

  # ── Preset ────────────────────────────────────────────────────────────────
  output$preset_desc <- renderText({ presets[[input$preset]]$desc })

  # Valeurs par défaut des composantes : mises à jour par les presets, puis
  # utilisées pour (re)construire les champs — évite de perdre les valeurs
  # lorsque le nombre de composantes change.
  comp_defaults <- reactiveVal(list(amp = presets[[1]]$amp, freq = presets[[1]]$freq,
                                    phase = presets[[1]]$phase))
  preset_tick <- reactiveVal(0L)

  observeEvent(input$load_preset, {
    p <- presets[[input$preset]]
    comp_defaults(list(amp = p$amp, freq = p$freq, phase = p$phase))
    updateSelectInput(session, "forme", selected = p$forme)
    updateNumericInput(session, "n_comp", value = p$n)
    updateNumericInput(session, "bruit",  value = p$bruit)
    if (!identical(p$forme, "sinus")) {          # prêt pour observer Gibbs
      updateRadioButtons(session, "filtre_type", selected = "low")
      updateNumericInput(session, "f_low",  value = 0)
      updateNumericInput(session, "f_high", value = 0.1)
    }
    preset_tick(preset_tick() + 1L)
  })

  # ── UI composantes ────────────────────────────────────────────────────────
  output$comp_ui <- renderUI({
    n <- input$n_comp; preset_tick()
    d <- isolate(comp_defaults())
    val <- function(v, i, def) if (length(v) >= i) v[i] else def
    tagList(
      div(style = "display:flex; align-items:center; gap:6px; margin-bottom:4px;",
        tags$small(strong("Paramètres des composantes :"), style = "color:#1a3a5c;"),
        popover(
          trigger = icon("circle-info", class = "info-pop"),
          title = "Paramètres de chaque composante",
          tags$ul(style = "margin:0; padding-left:16px;",
            tags$li(strong("A"), " — Amplitude : hauteur de la sinusoïde."),
            tags$li(strong("f"), " — Fréquence normalisée ∈ ]0 ; 0,5]. ",
                    "0,5 = fréquence de Nyquist (oscillation maximale possible)."),
            tags$li(strong("φ"), " — Phase initiale en radians ",
                    "(décalage de départ de la sinusoïde)."),
            tags$li("Pour une onde carrée ou une dent de scie, seule C1 est utilisée ",
                    "(fréquence fondamentale, amplitude, phase).")
          )
        )
      ),
      lapply(seq_len(n), function(i) {
        tagList(
          tags$small(strong(paste0("C", i, " :")), style = "color:#1a3a5c;"),
          fluidRow(
            column(6, numericInput(paste0("amp",  i), "A :",
                                   value = round(val(d$amp, i, 1/i), 3), min=0, max=5, step=0.05)),
            column(6, numericInput(paste0("freq", i), "f :",
                                   value = round(val(d$freq, i, 0.05*i), 4),
                                   min=0.001, max=0.499, step=0.005))
          ),
          sliderInput(paste0("phase", i), "φ :",
                      value=round(val(d$phase, i, 0), 2), min=0, max=round(2*pi, 2), step=0.01),
          if (i < n) hr(style="margin:4px 0;")
        )
      })
    )
  })

  # ── Paramètres composantes ────────────────────────────────────────────────
  comp_params <- reactive({
    n <- input$n_comp
    list(
      amp   = sapply(seq_len(n), \(i) input[[paste0("amp",   i)]] %||% (1/i)),
      freq  = sapply(seq_len(n), \(i) input[[paste0("freq",  i)]] %||% (0.05*i)),
      phase = sapply(seq_len(n), \(i) input[[paste0("phase", i)]] %||% 0)
    )
  })

  # ── Signal principal ──────────────────────────────────────────────────────
  # Somme de sinusoïdes, onde carrée ou dent de scie ; graine fixe possible.
  # Les bruits colorés sont gérés indépendamment dans l'onglet Bruit coloré.
  sig_data <- reactive({
    p <- comp_params(); req(length(p$amp) == input$n_comp, all(!is.na(p$freq)))
    n <- as.integer(input$n_pts %||% 512); req(n >= 16)
    generate_signal(n, p$amp, p$freq, p$phase, input$bruit %||% 0,
                    forme = input$forme %||% "sinus",
                    graine = input$graine %||% 0, aligner = isTRUE(input$aligner))
  })

  # Fréquences effectivement utilisées (après alignement éventuel)
  freqs_eff <- reactive({ attr(sig_data(), "freq") })

  spectrum_data <- reactive({ compute_spectrum(sig_data()$signal) })

  # ── Couleurs composantes ──────────────────────────────────────────────────
  comp_cols <- c("#2980b9","#e67e22","#27ae60","#8e44ad","#c0392b","#16a085")

  # ═══════════════════════════════════════════════════════════════════════════
  # CONCEPTS — démo interactive
  # ═══════════════════════════════════════════════════════════════════════════
  demo_t <- reactive(seq(0, 255))

  output$demo_sin <- renderPlot({
    y  <- input$demo_amp * sin(2*pi * input$demo_freq * demo_t() + input$demo_phase)
    ggplot(data.frame(t = demo_t(), y = y), aes(t, y)) +
      geom_line(colour = "#2980b9", linewidth = 1) +
      geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
      labs(x = "t", y = "x(t)",
           title = paste0("A=", input$demo_amp, "  f=", input$demo_freq,
                          "  φ=", round(input$demo_phase, 2))) +
      theme_fourier()
  })

  output$demo_sum <- renderPlot({
    t  <- demo_t()
    y1 <- input$demo_amp  * sin(2*pi * input$demo_freq  * t + input$demo_phase)
    y2 <- input$demo_amp2 * sin(2*pi * input$demo_freq2 * t)
    df <- data.frame(t=t, `Sinusoïde 1`=y1, `Sinusoïde 2`=y2, Somme=y1+y2,
                     check.names=FALSE) |>
      pivot_longer(-t, names_to="Courbe", values_to="y") |>
      mutate(Courbe = factor(Courbe, levels=c("Sinusoïde 1","Sinusoïde 2","Somme")))
    ggplot(df, aes(t, y, colour=Courbe)) +
      geom_line(linewidth=0.9) +
      scale_colour_manual(values=c("#2980b9","#e67e22","#c0392b")) +
      labs(x="t", y="x(t)", colour=NULL) + theme_fourier()
  })

  output$demo_fft <- renderPlot({
    t  <- demo_t()
    y  <- input$demo_amp  * sin(2*pi*input$demo_freq *t + input$demo_phase) +
          input$demo_amp2 * sin(2*pi*input$demo_freq2*t)
    sp <- compute_spectrum(y); sp <- sp[sp$freq <= 0.3, ]
    ggplot(sp, aes(freq, amplitude)) +
      geom_area(fill="#2980b9", alpha=0.3) + geom_line(colour="#2980b9") +
      geom_vline(xintercept=c(input$demo_freq, input$demo_freq2),
                 linetype="dashed", colour="#c0392b", linewidth=0.8) +
      labs(x="Fréquence", y="|X(f)|",
           title="Spectre — la TF retrouve f₁ et f₂") + theme_fourier()
  })

  # ═══════════════════════════════════════════════════════════════════════════
  # CONSTRUCTION
  # ═══════════════════════════════════════════════════════════════════════════
  output$plot_composantes <- renderPlotly({
    df <- sig_data(); n <- input$n_comp; p <- comp_params(); fe <- freqs_eff()
    plt <- plot_ly()
    if (!identical(input$forme, "sinus")) {
      lbl <- c(carre = "Onde carrée", scie = "Dent de scie")[input$forme]
      return(plt |> add_trace(x=df$t, y=df$c1, type="scatter", mode="lines",
                              name=paste0(lbl, " (f₀=", round(fe[1],4), ", A=", p$amp[1], ")"),
                              line=list(color=comp_cols[1], width=1.5)) |>
               layout(xaxis=list(title="Temps"), yaxis=list(title="Amplitude"),
                      legend=list(orientation="h")))
    }
    for (i in seq_len(n)) {
      cn <- paste0("c", i)
      if (cn %in% names(df))
        plt <- add_trace(plt, x=df$t, y=df[[cn]], type="scatter", mode="lines",
                         name=paste0("f=",round(fe[i],4)," A=",round(p$amp[i],2)),
                         line=list(color=comp_cols[i], width=1.5))
    }
    plt |> layout(xaxis=list(title="Temps"), yaxis=list(title="Amplitude"),
                  legend=list(orientation="h"), hovermode="x unified")
  })

  output$plot_signal_total <- renderPlotly({
    df <- sig_data()
    plot_ly(x=df$t, y=df$signal, type="scatter", mode="lines",
            name="Signal total", line=list(color="#1a3a5c", width=1.5)) |>
      layout(xaxis=list(title="Temps"), yaxis=list(title="Amplitude"))
  })

  # ═══════════════════════════════════════════════════════════════════════════
  # ANALYSE SPECTRALE
  # ═══════════════════════════════════════════════════════════════════════════
  output$plot_amplitude <- renderPlotly({
    sp <- spectrum_data(); p <- comp_params(); fe <- freqs_eff()
    if (!identical(input$forme, "sinus")) { fe <- fe[1]; p$amp <- p$amp[1] }
    annots <- lapply(seq_along(fe), \(i)
      list(x=fe[i], y=p$amp[i],
           text=paste0("f=",round(fe[i],4)),
           showarrow=TRUE, arrowhead=2, ax=20, ay=-30,
           font=list(color="#c0392b", size=11)))
    plot_ly(x=sp$freq, y=sp$amplitude, type="scatter", mode="lines",
            fill="tozeroy", fillcolor="rgba(41,128,185,0.2)",
            line=list(color="#2980b9")) |>
      layout(title="Spectre d'amplitude |X(f)|",
             xaxis=list(title="Fréquence"), yaxis=list(title="Amplitude"),
             annotations=annots)
  })

  output$plot_puissance <- renderPlotly({
    sp <- spectrum_data()
    plot_ly(x=sp$freq, y=sp$puissance, type="scatter", mode="lines",
            fill="tozeroy", fillcolor="rgba(192,57,43,0.2)",
            line=list(color="#c0392b")) |>
      layout(title="Spectre de puissance |X(f)|²",
             xaxis=list(title="Fréquence"), yaxis=list(title="Puissance"))
  })

  output$plot_phase_spec <- renderPlotly({
    sp <- spectrum_data()
    plot_ly(x=sp$freq, y=sp$phase, type="scatter", mode="lines",
            line=list(color="#8e44ad")) |>
      layout(title="Spectre de phase arg(X(f))",
             xaxis=list(title="Fréquence"),
             yaxis=list(title="Phase (rad)", range=c(-pi, pi)))
  })

  output$plot_polar <- renderPlotly({
    sp <- spectrum_data()
    # Montrer les 30 premières fréquences non nulles
    sp30 <- sp[sp$amplitude > max(sp$amplitude)*0.01, ][seq_len(min(30, nrow(sp))), ]
    plot_ly(type="scatterpolar", mode="markers",
            r=sp30$amplitude, theta=sp30$phase * 180/pi,
            marker=list(color="#2980b9", size=6)) |>
      layout(title="Représentation polaire X(f)",
             polar=list(radialaxis=list(title="Amplitude")))
  })

  output$tbl_pics <- renderDT({
    sp  <- spectrum_data()
    idx <- find_peaks(sp$puissance, seuil=1.5)
    if (length(idx) == 0)
      return(datatable(data.frame(Message="Aucun pic détecté — réduisez le bruit."), rownames=FALSE))
    df <- data.frame(
      Fréquence  = sp$freq[idx],
      Amplitude  = sp$amplitude[idx],
      Puissance  = sp$puissance[idx],
      `% énergie` = 100*sp$energie[idx],
      check.names=FALSE
    ) |> arrange(desc(Puissance))
    df <- cbind(Rang = seq_len(nrow(df)), df)
    datatable(df, rownames=FALSE, class="cell-border stripe compact",
              options=list(dom="tp", pageLength=8, ordering=FALSE,
                           language=list(paginate=list(previous="Préc.", `next`="Suiv.")))) |>
      formatRound(2:4, 4, dec.mark=",") |> formatRound(5, 2, dec.mark=",")
  })

  # ═══════════════════════════════════════════════════════════════════════════
  # RECONSTRUCTION PROGRESSIVE
  # ═══════════════════════════════════════════════════════════════════════════
  # Trier les bins FFT par puissance décroissante
  recons_data <- reactive({
    sig <- sig_data()$signal
    n   <- length(sig)
    fft_raw <- fft(sig)
    # Puissance de chaque bin (moitié positive)
    half    <- seq_len(floor(n/2) + 1)
    power   <- Mod(fft_raw[half])^2
    ord     <- order(power, decreasing=TRUE)

    # Pour chaque k de 1..min(50,n/2), reconstruire en incluant les k top bins
    k_max <- min(50, length(half))

    list(sig=sig, fft_raw=fft_raw, n=n, half=half,
         power=power, ord=ord, k_max=k_max,
         energy_total=sum(abs(sig)^2))
  })

  # Borne du curseur : mise à jour dans un observe (pas dans un reactive)
  observe({
    k_max <- recons_data()$k_max
    updateSliderInput(session, "n_recons", max = k_max,
                      value = min(isolate(input$n_recons) %||% 1, k_max))
  })

  reconstruct_k <- reactive({
    rd  <- recons_data()
    k   <- min(input$n_recons, rd$k_max)
    # Masque : garder uniquement les k bins de plus haute puissance (+ leurs miroirs)
    mask <- rep(0, rd$n)
    top  <- rd$ord[seq_len(k)]
    mask[top] <- 1
    # Miroir
    mirrors <- rd$n - top + 2
    mirrors <- mirrors[mirrors >= 1 & mirrors <= rd$n]
    mask[mirrors] <- 1
    sig_rec <- Re(fft(rd$fft_raw * mask, inverse=TRUE)) / rd$n
    energy_rec <- sum(sig_rec^2)
    list(sig_rec=sig_rec, energy_rec=energy_rec,
         err=sum((rd$sig - sig_rec)^2)/sum(rd$sig^2),
         mask=mask[rd$half])
  })

  output$plot_recons_signal <- renderPlotly({
    rd  <- recons_data(); rc <- reconstruct_k()
    t   <- sig_data()$t
    plot_ly() |>
      add_trace(x=t, y=rd$sig, type="scatter", mode="lines",
                name="Original", line=list(color="rgba(41,128,185,0.3)", width=1)) |>
      add_trace(x=t, y=rc$sig_rec, type="scatter", mode="lines",
                name=paste0("Reconstruit (k=",input$n_recons,")"),
                line=list(color="#c0392b", width=2)) |>
      layout(xaxis=list(title="Temps"), yaxis=list(title="Amplitude"),
             legend=list(orientation="h"), hovermode="x unified")
  })

  output$plot_parseval <- renderPlotly({
    rd  <- recons_data()
    k_max <- rd$k_max
    energies <- numeric(k_max)
    for (k in seq_len(k_max)) {
      mask <- rep(0, rd$n)
      top  <- rd$ord[seq_len(k)]
      mask[top] <- 1
      mirrors <- rd$n - top + 2
      mirrors <- mirrors[mirrors >= 1 & mirrors <= rd$n]
      mask[mirrors] <- 1
      sr <- Re(fft(rd$fft_raw * mask, inverse=TRUE)) / rd$n
      energies[k] <- sum(sr^2) / rd$energy_total * 100
    }
    df <- data.frame(k=seq_len(k_max), pct=energies)
    plot_ly(df, x=~k, y=~pct, type="scatter", mode="lines+markers",
            line=list(color="#27ae60"), marker=list(color="#27ae60", size=4)) |>
      add_trace(x=c(input$n_recons), y=c(energies[input$n_recons]),
                type="scatter", mode="markers",
                marker=list(color="#c0392b", size=10, symbol="star"),
                name="Position actuelle") |>
      layout(xaxis=list(title="k composantes incluses"),
             yaxis=list(title="% énergie totale", range=c(0,105)),
             showlegend=FALSE)
  })

  output$plot_recons_spec <- renderPlotly({
    rd  <- recons_data(); rc <- reconstruct_k()
    sp  <- spectrum_data()
    col <- ifelse(rc$mask > 0, "#c0392b", "rgba(150,150,150,0.4)")
    plot_ly(x=sp$freq, y=sp$amplitude, type="bar",
            marker=list(color=col), showlegend=FALSE) |>
      layout(xaxis=list(title="Fréquence"), yaxis=list(title="Amplitude"),
             bargap=0)
  })

  output$plot_recons_err <- renderPlotly({
    rd  <- recons_data()
    k_max <- rd$k_max
    errs  <- numeric(k_max)
    for (k in seq_len(k_max)) {
      mask <- rep(0, rd$n)
      top  <- rd$ord[seq_len(k)]
      mask[top] <- 1
      mirrors <- rd$n - top + 2
      mirrors  <- mirrors[mirrors >= 1 & mirrors <= rd$n]
      mask[mirrors] <- 1
      sr <- Re(fft(rd$fft_raw * mask, inverse=TRUE)) / rd$n
      errs[k] <- sum((rd$sig - sr)^2) / sum(rd$sig^2)
    }
    df <- data.frame(k=seq_len(k_max), err=errs)
    plot_ly(df, x=~k, y=~err*100, type="scatter", mode="lines",
            line=list(color="#e67e22")) |>
      add_trace(x=c(input$n_recons), y=c(errs[input$n_recons]*100),
                type="scatter", mode="markers",
                marker=list(color="#c0392b", size=10, symbol="star"),
                name=NULL) |>
      layout(xaxis=list(title="k composantes"), yaxis=list(title="Erreur (%)"),
             showlegend=FALSE)
  })

  # ── ACF du résidu de reconstruction ──────────────────────────────────────
  output$plot_recons_acf <- renderPlot({
    rd  <- recons_data(); rc <- reconstruct_k()
    res <- rd$sig - rc$sig_rec
    n   <- length(res)
    lag_max <- min(40L, floor(n / 2))
    acf_obj <- acf(res, lag.max = lag_max, plot = FALSE)
    ci  <- qnorm(0.975) / sqrt(n)
    df  <- data.frame(lag = acf_obj$lag[-1], acf = acf_obj$acf[-1])

    # Colorer selon si dans ou hors IC
    df$hors_ic <- abs(df$acf) > ci

    ggplot(df, aes(x = lag, y = acf, colour = hors_ic)) +
      geom_hline(yintercept = 0, colour = "grey50") +
      geom_hline(yintercept = c(-ci, ci),
                 linetype = "dashed", colour = "#c0392b", linewidth = 0.7) +
      geom_segment(aes(x = lag, xend = lag, y = 0, yend = acf),
                   linewidth = 0.9) +
      geom_point(size = 2) +
      scale_colour_manual(values = c(`FALSE` = "#2980b9", `TRUE` = "#c0392b"),
                          guide  = "none") +
      annotate("text", x = lag_max * 0.8, y = ci + 0.06,
               label = "IC 95 %", colour = "#c0392b", size = 3.2) +
      labs(x = "Lag", y = "Autocorrélation",
           title = paste0("ACF du résidu  (k = ", input$n_recons, ")"),
           subtitle = "Bleu = dans l'IC (bruit) · Rouge = structure résiduelle") +
      theme_fourier()
  })

  output$recons_diag <- renderUI({
    rd  <- recons_data(); rc <- reconstruct_k()
    res <- rd$sig - rc$sig_rec
    n   <- length(res)
    lag_max <- min(40L, floor(n / 2))
    acf_obj <- acf(res, lag.max = lag_max, plot = FALSE)
    ci       <- qnorm(0.975) / sqrt(n)
    acf_vals <- acf_obj$acf[-1]

    # Nombre de lags hors IC (excluant lag 0)
    n_hors   <- sum(abs(acf_vals) > ci)
    pct_hors <- round(100 * n_hors / lag_max, 1)
    # Sous H0 bruit blanc, on attend ~5 % hors IC
    bruit_blanc <- pct_hors <= 10

    # RMS du résidu
    rms  <- round(sqrt(mean(res^2)), 4)
    # Énergie résiduelle
    e_res <- round(100 * sum(res^2) / sum(rd$sig^2), 1)

    col <- if (bruit_blanc) "#27ae60" else "#c0392b"

    tagList(
      div(style = paste0("background:#f8f8f8; border:2px solid ", col,
                         "; border-radius:8px; padding:12px; margin-bottom:8px;"),
        h5(strong(if (bruit_blanc) "✔ Résidu ≈ bruit blanc"
                  else             "✘ Structure résiduelle détectée"),
           style = paste0("color:", col, ";")),
        tags$table(class = "table table-sm table-borderless",
          style = "font-size:.85em; margin:0;",
          tags$tbody(
            tags$tr(tags$td("Lags hors IC :"),
                    tags$td(strong(paste0(n_hors, " / ", lag_max,
                                          "  (", pct_hors, " %)")))),
            tags$tr(tags$td("RMS résidu :"), tags$td(strong(rms))),
            tags$tr(tags$td("Énergie résiduelle :"),
                    tags$td(strong(paste0(e_res, " %"))))
          )
        )
      ),
      helpText(style = "font-size:.82em; color:#666;",
        if (bruit_blanc)
          paste0("Le résidu ne contient pas de structure détectable. ",
                 "k = ", input$n_recons,
                 " composantes capturent l'essentiel du signal.")
        else
          paste0(n_hors, " lags sur ", lag_max, " dépassent l'IC 95 %. ",
                 "Augmentez k pour capturer davantage de structure.")
      )
    )
  })

  # ═══════════════════════════════════════════════════════════════════════════
  # FILTRAGE — Idéal & Gibbs
  # ═══════════════════════════════════════════════════════════════════════════
  filtre_data <- reactive({
    sd   <- sig_data()
    sig  <- sd$signal
    sp   <- spectrum_data()
    flo  <- input$f_low; fhi <- input$f_high; type <- input$filtre_type
    req(!is.null(flo), !is.null(fhi))
    if (flo > fhi) { tmp <- flo; flo <- fhi; fhi <- tmp }
    msk  <- filter_mask(sp$freq, type, flo, fhi, input$f_largeur %||% 0)
    sig_rec <- apply_mask(sig, msk)
    rec_pur <- apply_mask(sd$signal_pur, msk)        # même filtre, sans bruit
    list(freq=sp$freq, masque=msk, sp_orig=sp$amplitude,
         sp_filt=sp$amplitude*msk,
         sig_orig=sig, sig_pur=sd$signal_pur, sig_rec=sig_rec, rec_pur=rec_pur,
         residu=sig-sig_rec, t=sd$t, flo=flo, fhi=fhi)
  })

  # Dépassement de Gibbs : mesuré sur le signal pur filtré (le bruit brouillerait
  # la mesure), en % de la hauteur du saut (écart entre le maximum et le minimum).
  gibbs_info <- reactive({
    forme <- input$forme %||% "sinus"
    if (identical(forme, "sinus")) return(NULL)
    fd <- filtre_data()
    saut <- max(fd$sig_pur) - min(fd$sig_pur); req(saut > 0)
    i  <- which.max(fd$rec_pur)
    list(pct = 100 * (fd$rec_pur[i] - max(fd$sig_pur)) / saut, i = i, forme = forme)
  })

  output$gibbs_mesure <- renderUI({
    g <- gibbs_info()
    if (is.null(g))
      return(D(class = "help-block",
        "Le signal actuel est une somme de sinusoïdes : il n'a pas de saut, donc pas de ",
        "phénomène de Gibbs. Les écarts entre « Original » et « Filtré » viennent simplement ",
        "des composantes (et du bruit) que le filtre retire."))
    if (all(filtre_data()$masque > 0.999))
      return(D(class = "help-block",
        "Le masque conserve toutes les fréquences : rien n'est coupé, donc pas de Gibbs. ",
        "Choisissez « Passe-bas » et abaissez f max (par exemple 0,1)."))
    if (g$forme != "carre")
      return(D(class = "help-block",
        "La dent de scie présente elle aussi des oscillations de Gibbs près de chaque saut, ",
        "mais avec une rampe échantillonnée, leur sommet tombe souvent entre deux points : ",
        "la mesure n'est pas fiable. Utilisez l'exemple « Onde carrée (Gibbs) » pour mesurer le dépassement."))
    lbl <- "l'onde carrée"
    D(class = "gibbs-box",
      strong("Dépassement mesuré : "), paste0(format(round(g$pct, 1), nsmall = 1, decimal.mark = ","), " %"), " de la hauteur du saut de ", lbl,
      " (signal pur filtré). ",
      if ((input$f_largeur %||% 0) == 0)
        "Coupure rectangulaire : on attend environ 9 %, quelle que soit la fréquence de coupure."
      else
        "Transition douce : le dépassement diminue, au prix de bords plus arrondis. Elle n'agit vraiment que si sa largeur couvre plusieurs harmoniques (ici espacées de 2 f₀).")
  })

  output$plot_masque <- renderPlotly({
    fd <- filtre_data()
    plot_ly() |>
      add_trace(x=fd$freq, y=fd$sp_orig, type="scatter", mode="lines",
                name="Spectre", line=list(color="#2980b9")) |>
      add_trace(x=fd$freq, y=fd$masque*max(fd$sp_orig),
                type="scatter", mode="lines", fill="tozeroy",
                fillcolor="rgba(39,174,96,0.25)",
                name="Masque (gain × max)", line=list(color="#27ae60", dash="dash")) |>
      layout(xaxis=list(title="Fréquence"), yaxis=list(title="Amplitude"),
             legend=list(orientation="h"))
  })

  output$plot_reconstruit <- renderPlotly({
    fd <- filtre_data()
    plt <- plot_ly() |>
      add_trace(x=fd$t, y=fd$sig_orig, type="scatter", mode="lines",
                name="Original", line=list(color="#2980b9", width=1, dash="dot")) |>
      add_trace(x=fd$t, y=fd$sig_rec, type="scatter", mode="lines",
                name="Filtré", line=list(color="#c0392b", width=2))
    g <- gibbs_info()
    if (isTRUE(input$show_gibbs) && !is.null(g) && g$forme == "carre") {
      plt <- plt |>
        add_trace(x=fd$t, y=fd$rec_pur, type="scatter", mode="lines",
                  name="Signal pur filtré", line=list(color="#f0a500", width=1.2)) |>
        add_annotations(x=fd$t[g$i], y=fd$rec_pur[g$i],
                        text=paste0("Gibbs : +", format(round(g$pct, 1), nsmall = 1, decimal.mark = ","), " %"), showarrow=TRUE,
                        arrowcolor="#b9770e", font=list(color="#b9770e", size=13))
    }
    plt |> layout(xaxis=list(title="Temps"), yaxis=list(title="Amplitude"),
                  legend=list(orientation="h"), hovermode="x unified")
  })

  output$plot_spectre_filtre <- renderPlotly({
    fd <- filtre_data()
    plot_ly() |>
      add_trace(x=fd$freq, y=fd$sp_orig, type="scatter", mode="lines",
                name="Original", line=list(color="#2980b9", dash="dot")) |>
      add_trace(x=fd$freq, y=fd$sp_filt, type="scatter", mode="lines",
                fill="tozeroy", fillcolor="rgba(192,57,43,0.2)",
                name="Filtré", line=list(color="#c0392b")) |>
      layout(xaxis=list(title="Fréquence"), yaxis=list(title="Amplitude"),
             legend=list(orientation="h"))
  })

  output$plot_residu <- renderPlotly({
    fd  <- filtre_data()
    plot_ly(x=fd$t, y=fd$residu, type="scatter", mode="lines",
            line=list(color="#8e44ad", width=1)) |>
      layout(title=paste0("Résidu = original − filtré  (RMS = ",
                          format(round(rms(fd$residu), 4), decimal.mark=","), ")"),
             xaxis=list(title="Temps"), yaxis=list(title="Amplitude"))
  })

  output$filtre_interp <- renderUI({
    fd   <- filtre_data()
    sp   <- spectrum_data()
    e_suppr <- 100 * sum(sp$energie * (1 - fd$masque^2))   # part d'énergie retirée
    e_suppr <- max(0, min(100, e_suppr))
    err_obs <- rms(fd$sig_orig - fd$sig_pur); err_f <- rms(fd$sig_rec - fd$sig_pur)
    type_lbl <- c(band="passe-bande", low="passe-bas",
                  high="passe-haut", notch="coupe-bande")[input$filtre_type]
    fr <- function(x, d = 3) format(round(x, d), decimal.mark = ",")
    withMathJax(
      P("Filtre ", strong(type_lbl), " [", fr(fd$flo), " ; ", fr(fd$fhi), "]",
        if ((input$f_largeur %||% 0) > 0) paste0(", transition ", fr(input$f_largeur)), "."),
      P("Énergie retirée : ", strong(paste0(fr(e_suppr, 1), " %")), " de l'énergie du signal observé ",
        "(mesure relative, indépendante de l'échelle du signal)."),
      P("Écart RMS au signal pur : ", strong(fr(err_obs)), " avant filtrage, ",
        strong(fr(err_f)), " après. ",
        if (err_f < err_obs) "Le filtre rapproche le signal du signal pur."
        else "Le filtre éloigne le signal du signal pur : il retire des composantes utiles."),
      P("$$x_{\\text{filtré}}(t)=\\mathcal{F}^{-1}\\{M(f)\\cdot X(f)\\}$$")
    )
  })

  # ── Fenêtrage ─────────────────────────────────────────────────────────────
  output$plot_wins_time <- renderPlot({
    n   <- 128
    wins <- list(
      Rectangulaire = win_rect(n), Hanning = win_hanning(n),
      Hamming = win_hamming(n),    Blackman = win_blackman(n)
    )
    df <- map_dfr(names(wins), \(nm)
      data.frame(t=seq_len(n), y=wins[[nm]], Fenêtre=nm))
    ggplot(df, aes(t, y, colour=Fenêtre)) +
      geom_line(linewidth=0.9) +
      scale_colour_manual(values=c("#1a3a5c","#2980b9","#27ae60","#c0392b")) +
      labs(x="Échantillon", y="Amplitude", colour=NULL) + theme_fourier()
  })

  output$plot_wins_freq <- renderPlot({
    n   <- 1024; np <- 4096
    wins <- list(
      Rectangulaire = win_rect(n), Hanning = win_hanning(n),
      Hamming = win_hamming(n),    Blackman = win_blackman(n)
    )
    df <- map_dfr(names(wins), function(nm) {
      w   <- c(wins[[nm]], rep(0, np-n))
      mag <- 20*log10(abs(fft(w)[seq_len(np/2+1)]/n) + 1e-12)
      freq <- seq(0, 0.5, length.out=np/2+1)
      data.frame(freq=freq[freq<=0.1], dB=mag[freq<=0.1], Fenêtre=nm)
    })
    ggplot(df, aes(freq, dB, colour=Fenêtre)) +
      geom_line(linewidth=0.9) +
      scale_colour_manual(values=c("#1a3a5c","#2980b9","#27ae60","#c0392b")) +
      labs(x="Fréquence normalisée", y="Magnitude (dB)", colour=NULL) +
      theme_fourier()
  })

  output$plot_wins_effect <- renderPlotly({
    sig <- sig_data()$signal
    wins <- list(
      Rectangulaire = win_rect(length(sig)), Hanning = win_hanning(length(sig)),
      Hamming = win_hamming(length(sig)),    Blackman = win_blackman(length(sig))
    )
    cols <- c("#1a3a5c","#2980b9","#27ae60","#c0392b")
    plt  <- plot_ly()
    for (i in seq_along(wins)) {
      sp <- compute_spectrum(sig * wins[[i]])
      plt <- add_trace(plt, x=sp$freq, y=sp$amplitude, type="scatter", mode="lines",
                       name=names(wins)[i], line=list(color=cols[i]))
    }
    plt |> layout(xaxis=list(title="Fréquence"), yaxis=list(title="Amplitude"),
                  legend=list(orientation="h"))
  })

  # ── Filtre de Wiener ──────────────────────────────────────────────────────
  # Jugé contre le SIGNAL PUR (connu en simulation), pas contre le signal bruité.
  wiener_data <- reactive({
    sd   <- sig_data()
    sig  <- sd$signal; pur <- sd$signal_pur
    sp   <- spectrum_data()
    w    <- wiener_filter(sig, pur, attr(sd, "sd_bruit"), input$wiener_mode %||% "estime")
    fd   <- filtre_data()
    list(freq=sp$freq, H=w$H, sig=sig, pur=pur, sig_filt=w$filtre,
         sig_ideal=fd$sig_rec, t=sd$t, sigma2=w$sigma2,
         sd_vrai=attr(sd, "sd_bruit"),
         err_aucun=rms(sig - pur), err_ideal=rms(fd$sig_rec - pur),
         err_wiener=rms(w$filtre - pur))
  })

  output$plot_wiener_H <- renderPlotly({
    wd <- wiener_data()
    plot_ly(x=wd$freq, y=wd$H, type="scatter", mode="lines",
            fill="tozeroy", fillcolor="rgba(142,68,173,0.2)",
            line=list(color="#8e44ad")) |>
      layout(title=if (identical(input$wiener_mode, "oracle")) "Gain H(f) — puissances connues"
                   else "Gain H(f) — puissances estimées",
             xaxis=list(title="Fréquence"),
             yaxis=list(title="H(f)", range=c(0,1.05)))
  })

  output$plot_wiener_sig <- renderPlotly({
    wd <- wiener_data()
    plot_ly() |>
      add_trace(x=wd$t, y=wd$sig, type="scatter", mode="lines",
                name="Observé (bruité)", line=list(color="rgba(41,128,185,0.35)", width=1)) |>
      add_trace(x=wd$t, y=wd$pur, type="scatter", mode="lines",
                name="Signal pur", line=list(color="#2c3e50", width=1, dash="dot")) |>
      add_trace(x=wd$t, y=wd$sig_filt, type="scatter", mode="lines",
                name="Wiener", line=list(color="#8e44ad", width=2)) |>
      layout(xaxis=list(title="Temps"), yaxis=list(title="Amplitude"),
             legend=list(orientation="h", y=-0.3))
  })

  output$plot_wiener_cmp <- renderPlotly({
    wd <- wiener_data()
    df <- data.frame(
      Méthode = factor(c("Aucun filtre", "Masque (onglet Filtre idéal)", "Wiener"),
                       levels = c("Aucun filtre", "Masque (onglet Filtre idéal)", "Wiener")),
      RMS     = c(wd$err_aucun, wd$err_ideal, wd$err_wiener),
      col     = c("#95a5a6", "#c0392b", "#8e44ad")
    )
    plot_ly(df, x=~Méthode, y=~RMS, type="bar", marker=list(color=df$col),
            text=~format(round(RMS, 3), decimal.mark=","), textposition="outside") |>
      layout(yaxis=list(title="Écart RMS au signal pur", range=c(0, 1.2*max(df$RMS))),
             xaxis=list(title=""), showlegend=FALSE)
  })

  output$wiener_interp <- renderUI({
    wd <- wiener_data()
    fr <- function(x, d = 3) format(round(x, d), decimal.mark = ",")
    if (wd$sd_vrai <= 0)
      return(P("Aucun bruit n'est ajouté (niveau de bruit = 0) : le filtre de Wiener n'a rien à retirer. ",
               "Augmentez le bruit dans le panneau de gauche."))
    gain <- 100 * (1 - wd$err_wiener / wd$err_aucun)
    tagList(
      P("Écart-type du bruit : ", strong(fr(wd$sd_vrai)), " (vrai)",
        if (!identical(input$wiener_mode, "oracle"))
          tagList(", ", strong(fr(sqrt(wd$sigma2))), " (estimé à partir de la médiane du périodogramme)"),
        "."),
      P("Wiener réduit l'écart au signal pur de ", strong(paste0(fr(gain, 0), " %")), " par rapport ",
        "au signal brut", if (wd$err_wiener < wd$err_ideal) ", et fait mieux que le masque choisi."
        else ". Ici, le masque choisi fait aussi bien ou mieux : il « sait » où sont les composantes."),
      P(class = "help-block",
        "Le mode « oracle » utilise le vrai spectre du signal pur : c'est la meilleure performance ",
        "possible, inaccessible en pratique. Le mode « estimé » n'utilise que le signal observé.")
    )
  })

  # ═══════════════════════════════════════════════════════════════════════════
  # FUITE SPECTRALE ET REPLIEMENT
  # ═══════════════════════════════════════════════════════════════════════════
  fuite_data <- reactive({
    n   <- as.integer(input$fuite_n %||% 512); req(n >= 16, n <= 16384)
    f   <- input$fuite_f; pad <- input$fuite_pad %||% 1
    w   <- win_fn(input$fuite_win %||% "rect", n)
    x   <- sin(2*pi*f*(0:(n-1))) * w
    np  <- n * pad
    X   <- Mod(fft(c(x, rep(0, np - n))))[seq_len(floor(np/2) + 1)]
    db  <- 20 * log10(X / max(X) + 1e-12)
    fq  <- (seq_along(X) - 1) / np
    grid <- fq[seq(1, length(fq), by = pad)]; gdb <- db[seq(1, length(db), by = pad)]
    sp  <- compute_spectrum(sin(2*pi*f*(0:(n-1))))
    list(n = n, f = f, fq = fq, db = db, grid = grid, gdb = gdb, cycles = f * n,
         k95 = k_energie(sp, 0.95), e_max = 100 * max(sp$energie))
  })

  output$fuite_plot <- renderPlot({
    d <- fuite_data(); lim <- c(max(0, d$f - 0.03), min(0.5, d$f + 0.03))
    ok <- d$fq >= lim[1] & d$fq <= lim[2]; okg <- d$grid >= lim[1] & d$grid <= lim[2]
    ggplot() +
      geom_line(data = data.frame(f = d$fq[ok], db = pmax(d$db[ok], -100)), aes(f, db),
                colour = "#2980b9", linewidth = 0.9) +
      geom_point(data = data.frame(f = d$grid[okg], db = pmax(d$gdb[okg], -100)), aes(f, db),
                 colour = "#c0392b", size = 2.2) +
      geom_vline(xintercept = d$f, linetype = "dashed", colour = "grey40") +
      coord_cartesian(ylim = c(-100, 3)) +
      labs(x = "Fréquence (cycles/point)", y = "Amplitude relative (dB)",
           subtitle = "Ligne pointillée : vraie fréquence") +
      theme_fourier()
  })

  output$fuite_diag <- renderUI({
    d  <- fuite_data(); fr <- function(x, k = 2) format(round(x, k), decimal.mark = ",")
    entier <- abs(d$cycles - round(d$cycles)) < 1e-6
    tagList(
      P("La sinusoïde accomplit ", strong(fr(d$cycles)), " cycles sur N = ", d$n, " points : ",
        if (entier) strong("nombre entier → aucune fuite.", style = "color:#27ae60;")
        else strong("nombre non entier → fuite spectrale.", style = "color:#c0392b;")),
      P("Sans fenêtre, la fréquence la plus énergétique porte ", strong(paste0(fr(d$e_max, 1), " %")),
        " de l'énergie, et il faut ", strong(d$k95), " fréquences pour atteindre 95 %."),
      P(class = "help-block",
        "Essayez f = 0,05 avec N = 512 (25,6 cycles), puis N = 640 (32 cycles). ",
        "Comparez ensuite les fenêtres : elles abaissent les lobes éloignés mais élargissent le pic.")
    )
  })

  output$alias_diag <- renderUI({
    f <- input$alias_f; fa <- freq_apparente(f); fr <- function(x) format(round(x, 3), decimal.mark = ",")
    if (f <= 0.5)
      D(class = "help-block", "f = ", fr(f), " ≤ 0,5 : pas de repliement. Les points suivent la courbe.")
    else
      D(class = "warn-box", strong("Repliement : "), "f = ", fr(f), " > 0,5. Les échantillons ",
          "sont identiques à ceux d'une sinusoïde de fréquence ", strong(fr(fa)), ".")
  })

  output$alias_time <- renderPlot({
    f <- input$alias_f; n <- input$alias_n; fa <- freq_apparente(f)
    tt <- seq(0, n - 1, length.out = 40 * n)
    g <- ggplot() +
      geom_line(data = data.frame(t = tt, y = sin(2*pi*f*tt)), aes(t, y), colour = "grey65") +
      geom_point(data = data.frame(t = 0:(n-1), y = sin(2*pi*f*(0:(n-1)))), aes(t, y),
                 colour = "#c0392b", size = 2.3)
    if (f > 0.5) {
      sgn <- if (f - round(f) < 0) -1 else 1     # signe : sinusoïde repliée éventuellement inversée
      g <- g + geom_line(data = data.frame(t = tt, y = sgn * sin(2*pi*fa*tt)), aes(t, y),
                         colour = "#c0392b", linetype = "dashed")
    }
    g + labs(x = "Échantillon", y = "Amplitude",
             subtitle = if (f > 0.5) "Tirets rouges : sinusoïde apparente passant par les mêmes points" else NULL) +
      theme_fourier()
  })

  output$alias_spec <- renderPlot({
    f <- input$alias_f; n <- 512
    sp <- compute_spectrum(sin(2*pi*f*(0:(n-1))))
    ggplot(sp, aes(freq, amplitude)) + geom_line(colour = "#2980b9") +
      geom_vline(xintercept = min(f, 0.5), linetype = "dashed",
                 colour = if (f > 0.5) "grey60" else "#27ae60") +
      labs(x = "Fréquence (cycles/point)", y = "Amplitude",
           subtitle = if (f > 0.5) paste0("Le pic apparaît à ", format(round(freq_apparente(f), 3), decimal.mark = ","),
                                          ", et non à ", format(f, decimal.mark = ","))
                      else "Le pic est à la vraie fréquence") +
      theme_fourier()
  })

  # ═══════════════════════════════════════════════════════════════════════════
  # THÉORÈMES
  # ═══════════════════════════════════════════════════════════════════════════

  # ── Décalage ──────────────────────────────────────────────────────────────
  # Décalage circulaire robuste — gère tau=0 et tau>=n
  shift_sig <- reactive({
    sig <- sig_data()$signal
    tau <- as.integer(input$thm_tau)
    n   <- length(sig)
    if (tau == 0L) return(sig)              # pas de décalage
    tau <- tau %% n                         # garder dans [0, n-1]
    c(sig[(n - tau + 1L):n], sig[1L:(n - tau)])
  })

  output$thm_shift_time <- renderPlot({
    sig   <- sig_data()$signal
    sig_s <- shift_sig()
    t     <- sig_data()$t
    df <- data.frame(t = t, Original = sig, Decale = sig_s) |>
      pivot_longer(-t, names_to = "Signal", values_to = "y") |>
      mutate(Signal = recode(Signal, Decale = paste0("Décalé (τ=", input$thm_tau, ")"))) |>
      mutate(Signal = factor(Signal, levels = c("Original", setdiff(unique(Signal), "Original"))))
    ggplot(df, aes(t, y, colour = Signal)) + geom_line(linewidth = 0.8) +
      scale_colour_manual(values = c("#2980b9", "#c0392b")) +
      labs(x = "t", y = "x(t)", colour = NULL) + theme_fourier()
  })

  output$thm_shift_amp <- renderPlot({
    sp1 <- compute_spectrum(sig_data()$signal)
    sp2 <- compute_spectrum(shift_sig())
    df  <- data.frame(f = sp1$freq, Original = sp1$amplitude,
                      Decale = sp2$amplitude) |>
      pivot_longer(-f, names_to = "Signal", values_to = "amp") |>
      mutate(Signal = recode(Signal, Decale = "Décalé")) |>
      mutate(Signal = factor(Signal, levels = c("Original", setdiff(unique(Signal), "Original"))))
    ggplot(df, aes(f, amp, colour = Signal)) + geom_line(linewidth = 0.8) +
      scale_colour_manual(values = c("#2980b9", "#c0392b")) +
      labs(x = "f", y = "|X(f)|", colour = NULL,
           subtitle = "Amplitude inchangée") + theme_fourier()
  })

  output$thm_shift_phase <- renderPlot({
    sp1 <- compute_spectrum(sig_data()$signal)
    sp2 <- compute_spectrum(shift_sig())
    df  <- data.frame(f = sp1$freq, Original = sp1$phase,
                      Decale = sp2$phase) |>
      pivot_longer(-f, names_to = "Signal", values_to = "ph") |>
      mutate(Signal = recode(Signal, Decale = "Décalé")) |>
      mutate(Signal = factor(Signal, levels = c("Original", setdiff(unique(Signal), "Original"))))
    ggplot(df, aes(f, ph, colour = Signal)) + geom_line(linewidth = 0.8) +
      scale_colour_manual(values = c("#2980b9", "#c0392b")) +
      labs(x = "f", y = "Phase (rad)", colour = NULL,
           subtitle = "Phase modifiée par le décalage") + theme_fourier()
  })

  # ── Dualité ───────────────────────────────────────────────────────────────
  output$thm_scale_alias <- renderUI({
    p <- comp_params(); a <- input$thm_scale; fa <- p$freq * a
    if (all(fa <= 0.5)) return(NULL)
    i <- which(fa > 0.5)
    fr <- function(x) format(round(x, 3), decimal.mark = ",")
    D(class = "warn-box",
      strong("⚠ Repliement : "),
      paste0("f × a = ", fr(fa[i]), " dépasse 0,5 ; la composante apparaît à ",
             fr(freq_apparente(fa[i])), collapse = " ; "),
      ". Le spectre « dilaté » ne peut pas dépasser la fréquence de Nyquist.")
  })

  output$thm_scale_time <- renderPlot({
    p   <- comp_params(); a <- input$thm_scale
    t   <- seq(0, 511)
    sig <- rowSums(mapply(\(A,f,ph) A*sin(2*pi*f*a*t+ph),
                          p$amp, p$freq, p$phase))
    df  <- data.frame(t=t, y=sig[seq_len(512)])
    ggplot(df, aes(t, y)) + geom_line(colour="#2980b9") +
      labs(x="t", y="x(at)", title=paste0("a = ", a)) + theme_fourier()
  })

  output$thm_scale_freq <- renderPlot({
    p   <- comp_params(); a <- input$thm_scale
    n   <- 512L; t <- seq(0L, n - 1L)
    # Signal mis à l'échelle — même n fixe pour les deux
    make_sig <- function(scale) {
      if (length(p$amp) == 1L)
        p$amp * sin(2*pi * p$freq * scale * t + p$phase)
      else
        rowSums(mapply(\(A,f,ph) A * sin(2*pi*f*scale*t + ph),
                       p$amp, p$freq, p$phase))
    }
    sp_a  <- compute_spectrum(make_sig(a))
    sp_1  <- compute_spectrum(make_sig(1))
    # Les deux spectres ont maintenant la même longueur (n=512 fixe)
    df <- data.frame(
      f        = sp_a$freq,
      `a courant` = sp_a$amplitude,
      `a = 1`     = sp_1$amplitude,
      check.names = FALSE
    ) |> pivot_longer(-f, names_to = "Signal", values_to = "amp")
    ggplot(df, aes(f, amp, colour = Signal)) + geom_line(linewidth = 0.8) +
      scale_colour_manual(values = c("a courant" = "#c0392b", "a = 1" = "#aaaaaa")) +
      labs(x = "f", y = "|X(f)|", colour = NULL,
           subtitle = paste0("a = ", a,
                             " — spectre gris : référence a = 1")) +
      theme_fourier()
  })

  # ── Convolution ───────────────────────────────────────────────────────────
  output$thm_conv_x <- renderPlot({
    sig <- sig_data()$signal
    ggplot(data.frame(t=sig_data()$t, y=sig), aes(t,y)) +
      geom_line(colour="#2980b9") + labs(x="t",y="x(t)") + theme_fourier()
  })

  output$thm_conv_h <- renderPlot({
    n    <- length(sig_data()$signal)
    t    <- seq_len(n)
    h    <- exp(-0.5*((t - n/2)/(n/8))^2)  # gaussienne
    h    <- h / sum(h)
    ggplot(data.frame(t=t, y=h), aes(t,y)) +
      geom_line(colour="#27ae60") +
      labs(x="t", y="h(t)", subtitle="Filtre gaussien normalisé") + theme_fourier()
  })

  output$thm_conv_out <- renderPlot({
    sig <- sig_data()$signal; n <- length(sig)
    t   <- seq_len(n)
    h   <- exp(-0.5*((t - n/2)/(n/8))^2); h <- h/sum(h)
    # Convolution temporelle (directe, tronquée)
    conv_t <- convolve(sig, rev(h), type="open")[seq_len(n)]
    ggplot(data.frame(t=sig_data()$t, y=conv_t), aes(t,y)) +
      geom_line(colour="#e67e22") +
      labs(x="t", y="(x*h)(t)", title="Convolution temporelle") + theme_fourier()
  })

  output$thm_conv_fft <- renderPlot({
    sig <- sig_data()$signal; n <- length(sig)
    t   <- seq_len(n)
    h   <- exp(-0.5*((t - n/2)/(n/8))^2); h <- h/sum(h)
    # Via FFT
    np      <- nextn(2*n-1, factors=2)
    conv_f  <- Re(fft(fft(c(sig,rep(0,np-n))) *
                      fft(c(h,  rep(0,np-n))),
                  inverse=TRUE))[seq_len(n)] / np
    ggplot(data.frame(t=sig_data()$t, y=conv_f), aes(t,y)) +
      geom_line(colour="#8e44ad") +
      labs(x="t", y="TFI{X·H}", title="Via FFT") + theme_fourier()
  })

  output$thm_conv_err <- renderUI({
    sig <- sig_data()$signal; n <- length(sig)
    t   <- seq_len(n)
    h   <- exp(-0.5*((t - n/2)/(n/8))^2); h <- h/sum(h)
    conv_t <- convolve(sig, rev(h), type="open")[seq_len(n)]
    np     <- nextn(2*n-1, factors=2)
    conv_f <- Re(fft(fft(c(sig,rep(0,np-n)))*fft(c(h,rep(0,np-n))),
                 inverse=TRUE))[seq_len(n)] / np
    err    <- max(abs(conv_t - conv_f))
    wellPanel(style="background:#e8f4e8; border:1px solid #5a9e5a;",
      h5(strong("Erreur max entre les deux méthodes :")),
      h4(strong(format(err, scientific=TRUE, digits=3)),
         style="color:#27ae60;"),
      p("Cette erreur est due aux arrondis numériques — ",
        "les deux méthodes sont mathématiquement équivalentes.")
    )
  })

  # ── Parseval ──────────────────────────────────────────────────────────────
  output$thm_parseval_bar <- renderPlotly({
    sp   <- spectrum_data(); n <- input$n_pts
    pct  <- 100 * sp$energie
    idx  <- which(pct > 0.1)
    df   <- data.frame(k=idx, freq=round(sp$freq[idx],4), pct=pct[idx])
    plot_ly(df, x=~freq, y=~pct, type="bar",
            marker=list(color="#2980b9"), text=~paste0(round(pct,1),"%"),
            textposition="outside") |>
      layout(xaxis=list(title="Fréquence"), yaxis=list(title="% énergie"),
             showlegend=FALSE)
  })

  output$thm_parseval_cum <- renderPlotly({
    sp  <- spectrum_data()
    cum <- cumsum(sort(sp$energie, decreasing=TRUE)) * 100
    df  <- data.frame(k=seq_along(cum), pct=cum)
    df  <- df[df$k <= 50, ]
    plot_ly(df, x=~k, y=~pct, type="scatter", mode="lines",
            line=list(color="#27ae60")) |>
      add_trace(x=c(1, 50), y=c(95, 95), type="scatter", mode="lines",
                line=list(color="#c0392b", dash="dash"), name="95 %") |>
      layout(xaxis=list(title="k composantes (triées par puissance)"),
             yaxis=list(title="% énergie cumulée", range=c(0,102)),
             showlegend=FALSE)
  })

  output$thm_parseval_check <- renderUI({
    sig <- sig_data()$signal; n <- length(sig)
    E_t <- sum(abs(sig)^2)
    E_f <- sum(Mod(fft(sig))^2) / n
    wellPanel(style="background:#eef4fb; border:1px solid #2980b9;",
      fluidRow(
        column(4, h5("Énergie temporelle $\\sum|x_n|^2$ :"),
               h4(strong(round(E_t, 4)))),
        column(4, h5("Énergie fréquentielle $\\frac{1}{N}\\sum|X_k|^2$ :"),
               h4(strong(round(E_f, 4)))),
        column(4, h5("Erreur relative :"),
               h4(strong(format((E_t-E_f)/E_t, scientific=TRUE, digits=3)),
                  style="color:#27ae60;"))
      )
    )
  })

  # ── Linéarité ─────────────────────────────────────────────────────────────
  # Signaux x(t) = signal courant simulé, y(t) = sinusoïde de fréquence lin_fy
  lin_xy <- reactive({
    x  <- sig_data()$signal
    n  <- length(x)
    t  <- seq(0, n - 1)
    y  <- input$lin_ay * sin(2*pi * input$lin_fy * t)
    a  <- input$lin_a;  b <- input$lin_b
    list(x = x, y = y, n = n, t = t,
         comb      = a * x + b * y,
         sp_x      = compute_spectrum(x),
         sp_y      = compute_spectrum(y),
         sp_comb   = compute_spectrum(a * x + b * y),
         sp_lin    = compute_spectrum(a * x + b * y),  # doit égaler a·X + b·Y
         a = a, b = b)
  })

  output$thm_lin_xy <- renderPlotly({
    d <- lin_xy()
    plot_ly() |>
      add_trace(x = d$t, y = d$x, type = "scatter", mode = "lines",
                name = "x(t)", line = list(color = "#2980b9", width = 1)) |>
      add_trace(x = d$t, y = d$y, type = "scatter", mode = "lines",
                name = "y(t)", line = list(color = "#e67e22", width = 1)) |>
      layout(xaxis = list(title = "Temps"), yaxis = list(title = "Amplitude"),
             legend = list(orientation = "h"), hovermode = "x unified")
  })

  output$thm_lin_comb <- renderPlotly({
    d <- lin_xy()
    lbl <- paste0(d$a, "·x(t) + ", d$b, "·y(t)")
    plot_ly(x = d$t, y = d$comb, type = "scatter", mode = "lines",
            name = lbl, line = list(color = "#8e44ad", width = 1.5)) |>
      layout(xaxis = list(title = "Temps"), yaxis = list(title = "Amplitude"))
  })

  output$thm_lin_specs <- renderPlotly({
    d <- lin_xy()
    plot_ly() |>
      add_trace(x = d$sp_x$freq, y = abs(d$a) * d$sp_x$amplitude,
                type = "scatter", mode = "lines",
                name = paste0("|a|·|X(f)|  (a=", d$a, ")"),
                line = list(color = "#2980b9")) |>
      add_trace(x = d$sp_y$freq, y = abs(d$b) * d$sp_y$amplitude,
                type = "scatter", mode = "lines",
                name = paste0("|b|·|Y(f)|  (b=", d$b, ")"),
                line = list(color = "#e67e22")) |>
      layout(xaxis = list(title = "Fréquence"),
             yaxis = list(title = "Amplitude"),
             legend = list(orientation = "h"))
  })

  output$thm_lin_verif <- renderPlotly({
    d <- lin_xy()
    # Côté gauche : ℱ{ax+by} — spectre de la combinaison
    sp_gauche <- d$sp_comb$amplitude
    # Côté droit : a·X(f) + b·Y(f) — somme pondérée des spectres complexes
    n   <- d$n
    X   <- fft(d$x)[seq_len(floor(n/2)+1)] * 2/n
    Y   <- fft(d$y)[seq_len(floor(n/2)+1)] * 2/n
    sp_droite <- Mod(d$a * X + d$b * Y)
    freq <- d$sp_comb$freq

    plot_ly() |>
      add_trace(x = freq, y = sp_gauche, type = "scatter", mode = "lines",
                name = "ℱ{ax+by}  (gauche)",
                line = list(color = "#8e44ad", width = 2)) |>
      add_trace(x = freq, y = sp_droite, type = "scatter", mode = "lines",
                name = "aX(f)+bY(f)  (droite)",
                line = list(color = "#c0392b", width = 1.5, dash = "dot")) |>
      layout(xaxis = list(title = "Fréquence"),
             yaxis = list(title = "Amplitude"),
             legend = list(orientation = "h"))
  })

  output$thm_lin_err <- renderUI({
    d  <- lin_xy(); n <- d$n
    X  <- fft(d$x)[seq_len(floor(n/2)+1)] * 2/n
    Y  <- fft(d$y)[seq_len(floor(n/2)+1)] * 2/n
    sp_gauche <- d$sp_comb$amplitude
    sp_droite <- Mod(d$a * X + d$b * Y)
    err_max   <- max(abs(sp_gauche - sp_droite))
    err_rel   <- err_max / max(sp_gauche + 1e-12) * 100

    wellPanel(style = "background:#e8f4e8; border:1px solid #5a9e5a;",
      fluidRow(
        column(6,
          h5("Erreur maximale |ℱ{ax+by} − aX − bY| :"),
          h4(strong(format(err_max, scientific = TRUE, digits = 3)),
             style = "color:#27ae60;")
        ),
        column(6,
          h5("Erreur relative :"),
          h4(strong(paste0(round(err_rel, 6), " %")),
             style = "color:#27ae60;")
        )
      ),
      p(style = "font-size:.85em; color:#555; margin:0;",
        "L'erreur est purement numérique (arrondis flottants). ",
        "Les deux membres sont ", strong("mathématiquement identiques"),
        " — la TF est exactement linéaire.")
    )
  })

  # ═══════════════════════════════════════════════════════════════════════════
  # AVANCÉ
  # ═══════════════════════════════════════════════════════════════════════════

  # ── Spectrogramme ─────────────────────────────────────────────────────────
  output$plot_spectro <- renderPlot({
    sig <- sig_data()$signal; wlen <- input$win_size
    if (wlen >= length(sig)) wlen <- 64
    tryCatch({
      sp <- specgram(sig, n=wlen, Fs=1,
                     window=win_fn(input$win_type, wlen),
                     overlap=floor(wlen*0.5))
      S  <- 20*log10(abs(sp$S)+1e-10)
      S  <- (S-min(S))/(max(S)-min(S)+1e-10)
      par(mar=c(4,4,3,1))
      image(x=sp$t, y=sp$f, z=t(S), col=hcl.colors(100,"Viridis"),
            xlab="Temps", ylab="Fréquence", main="Spectrogramme (TFCT)")
      box()
    }, error=\(e) { plot.new(); title("Erreur — réduisez la taille de fenêtre") })
  })

  # ── Principe d'incertitude ────────────?
  # ── Principe d'incertitude ────────────────────────────────────────────────
  gabor_cur <- reactive({ gabor_widths(win_hanning(input$gabor_win)) })

  output$gabor_time <- renderPlot({
    nw  <- input$gabor_win; t <- seq_len(nw); win <- win_hanning(nw)
    g   <- gabor_cur()
    ggplot(data.frame(t=t, y=win), aes(t,y)) +
      geom_area(fill="#2980b9", alpha=0.4) + geom_line(colour="#2980b9") +
      annotate("text", x=nw*0.5, y=0.15,
               label=paste0("Δt = ", format(round(g$dt,1), decimal.mark=","), " points"), size=5) +
      labs(x="Échantillon", y="Amplitude", title="Fenêtre temporelle (Hann)") +
      theme_fourier()
  })

  output$gabor_freq <- renderPlot({
    nw  <- input$gabor_win; np <- 4096; g <- gabor_cur()
    win <- c(win_hanning(nw), rep(0, np-nw))
    mag <- abs(fft(win)[seq_len(np/2+1)]) / nw
    freq <- seq(0, 0.5, length.out=np/2+1)
    lim  <- min(0.5, max(0.02, 6 * g$df))
    df_f <- data.frame(f=freq[freq<=lim], mag=mag[freq<=lim])
    ggplot(df_f, aes(f,mag)) +
      geom_area(fill="#c0392b", alpha=0.3) + geom_line(colour="#c0392b") +
      geom_vline(xintercept=g$df, linetype="dashed", colour="#922b21") +
      annotate("text", x=g$df, y=max(df_f$mag)*0.85, hjust=-0.1,
               label=paste0("Δf = ", format(round(g$df,4), decimal.mark=",")), size=5) +
      labs(x="Fréquence", y="|W(f)|", title="Résolution fréquentielle") +
      theme_fourier()
  })

  output$gabor_product <- renderPlot({
    nws <- seq(8, 512, by=8)
    products <- sapply(nws, function(nw) gabor_widths(win_hanning(nw))$prod)
    df  <- data.frame(nw=nws, prod=products)
    cur <- data.frame(nw=input$gabor_win, prod=gabor_cur()$prod)
    ggplot(df, aes(nw, prod)) +
      geom_line(colour="#8e44ad") +
      geom_point(data=cur, colour="#c0392b", size=4) +
      geom_hline(yintercept=1/(4*pi), linetype="dashed", colour="grey40") +
      annotate("text", x=300, y=1/(4*pi), vjust=-0.6,
               label="1/(4π) — borne inférieure (gaussienne)", size=4.5, colour="grey30") +
      scale_y_continuous(limits=c(0.07, NA), labels=\(x) format(x, decimal.mark=",")) +
      labs(x="Taille de fenêtre (points)", y="Δt · Δf",
           title="Produit temps-fréquence de la fenêtre de Hann",
           subtitle="Il reste constant (≈ 0,082) : allonger la fenêtre échange Δt contre Δf") +
      theme_fourier()
  })

  output$gabor_text <- renderUI({
    g  <- gabor_cur()
    fr <- function(x, d) format(round(x, d), decimal.mark = ",")
    wellPanel(style="background:#f9f0ff; border:1px solid #8e44ad;",
      withMathJax(
        h5(strong("Valeurs actuelles :")),
        p("$\\Delta t$ = ", fr(g$dt, 2), " points"),
        p("$\\Delta f$ = ", fr(g$df, 5), " cycle/point"),
        p("$\\Delta t \\cdot \\Delta f$ = ", strong(fr(g$prod, 4))),
        p("Borne : $\\frac{1}{4\\pi} \\approx$ 0,0796"),
        p(class="help-block",
          "Δt et Δf sont des écarts-types : celui de t pondéré par $w(t)^2$, et celui de f ",
          "pondéré par $|W(f)|^2$ sur tout le spectre (fréquences négatives comprises). ",
          "La fenêtre de Hann est presque optimale : 3 % au-dessus de la borne.")
      )
    )
  })

  # ── Ondelettes ────────────────────────────────────────────────────────────
  output$plot_ondelettes <- renderPlot({
    df <- sig_data(); sig <- df$signal
    lev <- min(input$wav_lev, floor(log2(length(sig)))-1)
    tryCatch({
      wt <- dwt(sig, filter=input$wav_type, n.levels=lev)
      n  <- length(sig)
      wm <- matrix(NA, nrow=lev, ncol=n)
      for (i in seq_len(lev)) {
        co <- rep(wt@W[[i]], each=2^i)
        wm[i, seq_len(min(length(co),n))] <- co[seq_len(min(length(co),n))]
      }
      wm <- (wm-min(wm,na.rm=TRUE))/(max(wm,na.rm=TRUE)-min(wm,na.rm=TRUE)+1e-10)
      layout(matrix(c(1,2),nrow=2), heights=c(1,3))
      par(mar=c(0,4,3,1))
      plot(df$t, sig, type="l", xaxt="n", ylab="Amplitude",
           main=paste0("Ondelette : ", input$wav_type))
      par(mar=c(4,4,0,1))
      image(x=df$t, y=seq_len(lev), z=t(wm), col=hcl.colors(100,"Viridis"),
            xlab="Temps", ylab="Niveau"); box()
    }, error=\(e) { plot.new(); title("Erreur — reduisez les niveaux") })
  })

  # ── Attracteur & Phase ────────────────────────────────────────────────────
  output$plot_phase2d <- renderPlotly({
    sig <- sig_data()$signal; tau <- input$tau_delay; n <- length(sig)
    x <- sig[seq_len(n-tau)]; y <- sig[(1+tau):n]
    plot_ly(x=x, y=y, type="scatter", mode="lines",
            line=list(color="#1a3a5c", width=0.7)) |>
      layout(xaxis=list(title="x(t)"),
             yaxis=list(title=paste0("x(t+tau), tau=",tau)))
  })

  output$plot_phase3d <- renderPlotly({
    sig <- sig_data()$signal; tau <- input$tau_delay; n <- length(sig)
    if (n <= 2*tau+1) return(plot_ly() |> layout(title="Signal trop court pour tau"))
    x <- sig[seq_len(n-2*tau)]
    y <- sig[(1+tau):(n-tau)]
    z <- sig[(1+2*tau):n]
    plot_ly(x=x, y=y, z=z, type="scatter3d", mode="lines",
            line=list(color=seq_along(x), colorscale="Viridis", width=2)) |>
      layout(scene=list(
        xaxis=list(title="x(t)"),
        yaxis=list(title=paste0("x(t+",tau,")")),
        zaxis=list(title=paste0("x(t+",2*tau,")"))))
  })

  # ── Entropie spectrale ────────────────────────────────────────────────────
  output$plot_entropy_spec <- renderPlotly({
    sp <- spectrum_data()
    pk <- sp$energie
    plot_ly(x=sp$freq, y=pk, type="scatter", mode="lines",
            fill="tozeroy", fillcolor="rgba(41,128,185,0.25)",
            line=list(color="#2980b9")) |>
      layout(xaxis=list(title="Fréquence"),
             yaxis=list(title="p<sub>k</sub> = part de l'énergie"))
  })

  output$entropy_gauge <- renderUI({
    sp    <- spectrum_data()
    e     <- entropie_spectrale(sp)
    H <- e$H; H_max <- e$H_max; H_norm <- e$H_norm
    col   <- if (H_norm < 30) "#27ae60" else if (H_norm < 70) "#f0a500" else "#c0392b"
    interpret <- if (H_norm < 20) "Signal pur — très peu de fréquences actives"
                 else if (H_norm < 50) "Signal structuré — quelques fréquences dominantes"
                 else if (H_norm < 80) "Signal complexe — nombreuses fréquences"
                 else "Proche du bruit blanc — très haute complexité"
    fr <- function(x, d) format(round(x, d), decimal.mark = ",")
    withMathJax(
      wellPanel(style=paste0("background:#f8f8f8; border:2px solid ", col, ";"),
        h4(strong("H ="), fr(H,3), " bits"),
        p(strong("H/H_max ="), fr(H_norm,1), " %"),
        div(style=paste0("background:", col, "; height:20px; border-radius:4px; ",
                         "width:", round(H_norm), "%;"), " "),
        p(style=paste0("color:", col, "; font-weight:600;"), interpret),
        hr(),
        p("$H_{\\max} = \\log_2 M = $", fr(H_max,2), " bits (M = ", nrow(sp), " fréquences)"),
        helpText("Bruit blanc → environ 92 % de H_max. Sinusoïde alignée sur la grille → H proche de 0.")
      )
    )
  })

  # ═══════════════════════════════════════════════════════════════════════════
  # BRUIT COLORÉ
  # ═══════════════════════════════════════════════════════════════════════════

  # Générateur de bruit coloré via filtrage spectral
  # Principe : bruit blanc → FFT → pondérer par f^(-β/2) → TFI
  # Compteur de déclenchement — incrémenté par le bouton Générer ET par les presets
  noise_trigger <- reactiveVal(0L)
  observeEvent(input$noise_gen, { noise_trigger(noise_trigger() + 1L) })

  noise_data <- reactive({
    noise_trigger()   # dépendance explicite
    n    <- isolate(as.integer(input$noise_n))
    beta <- isolate(input$noise_beta)
    sig  <- gen_colored_noise(n, beta)
    list(sig = sig, n = n, beta = beta)
  })

  noise_color_name <- reactive({
    b <- input$noise_beta
    if      (b <= -1.5) "Bruit violet (β ≈ −2)"
    else if (b <= -0.5) "Bruit bleu (β ≈ −1)"
    else if (b <   0.5) "Bruit blanc (β ≈ 0)"
    else if (b <   1.5) "Bruit rose (β ≈ 1)"
    else if (b <   2.5) "Bruit rouge / brownien (β ≈ 2)"
    else                 paste0("Bruit β = ", b)
  })

  noise_color_hex <- reactive({
    b <- input$noise_beta
    if      (b <= -1.5) "#8e44ad"
    else if (b <= -0.5) "#2980b9"
    else if (b <   0.5) "#888888"
    else if (b <   1.5) "#e67e22"
    else if (b <   2.5) "#c0392b"
    else                "#1a1a1a"
  })

  output$noise_color_badge <- renderUI({
    div(style = paste0("display:inline-block; background:", noise_color_hex(),
                       "; color:#fff; padding:4px 14px; border-radius:12px; ",
                       "font-weight:600; font-size:.88em; margin-top:6px;"),
        noise_color_name())
  })

  output$noise_signal <- renderPlotly({
    d <- noise_data()
    plot_ly(x = seq_along(d$sig), y = d$sig,
            type = "scatter", mode = "lines",
            line = list(color = noise_color_hex(), width = 0.8)) |>
      layout(xaxis = list(title = "Temps"),
             yaxis = list(title = "Amplitude"),
             title = noise_color_name())
  })

  # Helper : régression log-log robuste sur un spectre
  fit_loglog <- function(sp) {
    idx  <- sp$freq > 0 & sp$puissance > 0 & is.finite(sp$puissance)
    if (sum(idx) < 5) return(NULL)
    lf <- log10(sp$freq[idx])
    lp <- log10(sp$puissance[idx])
    ok <- is.finite(lf) & is.finite(lp)
    if (sum(ok) < 5) return(NULL)
    tryCatch(lm(lp[ok] ~ lf[ok]), error = \(e) NULL)
  }

  output$noise_spectrum <- renderPlotly({
    d   <- noise_data()
    sp  <- compute_spectrum(d$sig)
    idx <- sp$freq > 0 & sp$puissance > 0 & is.finite(sp$puissance)
    f   <- sp$freq[idx]
    p   <- sp$puissance[idx]
    lf  <- log10(f); lp <- log10(p)
    ok  <- is.finite(lf) & is.finite(lp)

    plt <- plot_ly() |>
      add_trace(x = lf[ok], y = lp[ok],
                type = "scatter", mode = "lines",
                name = "Spectre empirique",
                line = list(color = noise_color_hex(), width = 1))

    fit <- fit_loglog(sp)
    if (!is.null(fit)) {
      beta_est <- round(-coef(fit)[2], 2)
      plt <- plt |>
        add_trace(x = lf[ok], y = fitted(fit),
                  type = "scatter", mode = "lines",
                  name = paste0("Régression (pente = ", format(-beta_est, decimal.mark = ","), " = −β̂)"),
                  line = list(color = "#c0392b", dash = "dash", width = 1.5))
      titre <- paste0("β̂ = ", format(beta_est, decimal.mark = ","), "  (théorique : β = ", format(d$beta, decimal.mark = ","), ")")
    } else {
      titre <- paste0("β = ", format(d$beta, decimal.mark = ","), " — régression indisponible")
    }
    plt |> layout(xaxis = list(title = "log₁₀(f)"),
                  yaxis = list(title = "log₁₀(S(f))"),
                  legend = list(orientation = "h", y = -0.35),
                  title  = titre)
  })

  output$noise_compare <- renderPlotly({
    n     <- as.integer(input$noise_n)
    betas <- c(-2, -1, 0, 1, 2)
    noms  <- c("Violet","Bleu","Blanc","Rose","Rouge")
    cols  <- c("#8e44ad","#2980b9","#888888","#e67e22","#c0392b")
    plt   <- plot_ly()
    for (i in seq_along(betas)) {
      sig <- gen_colored_noise(n, betas[i])
      sp  <- compute_spectrum(sig)
      idx <- sp$freq > 0 & sp$puissance > 0 & is.finite(sp$puissance)
      lf  <- log10(sp$freq[idx]); lp <- log10(sp$puissance[idx])
      ok  <- is.finite(lf) & is.finite(lp)
      if (sum(ok) < 3) next
      plt <- add_trace(plt,
                       x = lf[ok], y = lp[ok],
                       type = "scatter", mode = "lines",
                       name = paste0(noms[i], " (β=", betas[i], ")"),
                       line = list(color = cols[i], width = 1.2))
    }
    plt |> layout(xaxis = list(title = "log₁₀(f)"),
                  yaxis = list(title = "log₁₀(S(f))"),
                  legend = list(orientation = "h", y = -0.35),
                  title  = "Spectres des 5 couleurs de bruit")
  })

  output$noise_slope <- renderUI({
    d   <- noise_data()
    sp  <- compute_spectrum(d$sig)
    fit <- fit_loglog(sp)
    if (is.null(fit)) {
      return(wellPanel(style = "border:2px solid #f0a500; background:#fff8e1;",
        p("Régression log-log indisponible pour β = ", d$beta, ". ",
          "Essayez de régénérer le signal ou d'ajuster β.")))
    }
    beta_est <- round(-coef(fit)[2], 3)
    beta_th  <- d$beta
    ecart    <- round(abs(beta_est - beta_th), 3)
    col      <- if (ecart < 0.3) "#27ae60" else if (ecart < 0.7) "#f0a500" else "#c0392b"
    withMathJax(
      wellPanel(style = paste0("border:2px solid ", col, "; background:#f8f8f8;"),
        tags$table(class = "table table-sm table-borderless",
          tags$tbody(
            tags$tr(tags$td("β théorique :"),   tags$td(strong(format(beta_th, decimal.mark = ",")))),
            tags$tr(tags$td("β estimé :"),
                    tags$td(strong(format(beta_est, decimal.mark = ","), style = paste0("color:", col, ";")))),
            tags$tr(tags$td("Écart :"),
                    tags$td(strong(format(ecart, decimal.mark = ","), style = paste0("color:", col, ";")))),
            tags$tr(tags$td("R² :"),
                    tags$td(strong(format(round(summary(fit)$r.squared, 3), decimal.mark = ","))))
          )
        ),
        helpText(style = "font-size:.82em; color:#666;",
          "Pente log-log = −β. Régénérez pour voir la variabilité d'échantillonnage.")
      )
    )
  })

  # Périodogramme normalisé : I_k / (c f_k^-β) ≈ Exp(1)
  output$noise_perio <- renderPlot({
    d  <- noise_data(); sp <- compute_spectrum(d$sig)
    m  <- nrow(sp); idx <- 2:(m - 1)                 # sans DC ni Nyquist
    f  <- sp$freq[idx]; P <- sp$puissance[idx]
    forme <- f^(-d$beta)
    r  <- P / forme; r <- r / mean(r)
    xx <- seq(0, max(6, quantile(r, 0.995)), length.out = 200)
    ggplot(data.frame(r = r), aes(r)) +
      geom_histogram(aes(y = after_stat(density)), bins = 40,
                     fill = "#aed6f1", colour = "white") +
      geom_line(data = data.frame(x = xx, y = dexp(xx)), aes(x, y),
                colour = "#c0392b", linewidth = 1.1) +
      coord_cartesian(xlim = c(0, 6)) +
      labs(x = "Périodogramme / puissance théorique", y = "Densité",
           subtitle = "Courbe rouge : loi exponentielle de moyenne 1",
           caption = paste0(length(r), " fréquences (sans 0 ni Nyquist)")) +
      theme_fourier()
  })

  # ═══════════════════════════════════════════════════════════════════════════
  # MODE COMPARAISON
  # ═══════════════════════════════════════════════════════════════════════════

  cmp_trigger <- reactiveVal(0L)
  observeEvent(input$cmp_gen, { cmp_trigger(cmp_trigger() + 1L) })

  cmp_sigs <- reactive({
    cmp_trigger()
    n  <- isolate(input$n_pts)
    t  <- seq(0, n - 1)
    sA <- isolate(input$cmp_aA) * sin(2*pi * isolate(input$cmp_fA) * t) +
          rnorm(n, 0, isolate(input$cmp_noiseA) * isolate(input$cmp_aA))
    sB <- isolate(input$cmp_aB) * sin(2*pi * isolate(input$cmp_fB) * t) +
          rnorm(n, 0, isolate(input$cmp_noiseB) * isolate(input$cmp_aB))
    list(t = t, sA = sA, sB = sB,
         spA = compute_spectrum(sA),
         spB = compute_spectrum(sB))
  })

  output$cmp_time <- renderPlotly({
    d <- cmp_sigs()
    plot_ly() |>
      add_trace(x = d$t, y = d$sA, type = "scatter", mode = "lines",
                name = "Signal A", line = list(color = "#2980b9", width = 0.9)) |>
      add_trace(x = d$t, y = d$sB, type = "scatter", mode = "lines",
                name = "Signal B", line = list(color = "#c0392b", width = 0.9)) |>
      layout(xaxis = list(title = "Temps"),
             yaxis = list(title = "Amplitude"),
             legend = list(orientation = "h"),
             hovermode = "x unified")
  })

  output$cmp_spec <- renderPlotly({
    d <- cmp_sigs()
    plot_ly() |>
      add_trace(x = d$spA$freq, y = d$spA$amplitude,
                type = "scatter", mode = "lines",
                name = "Spectre A", fill = "tozeroy",
                fillcolor = "rgba(41,128,185,0.15)",
                line = list(color = "#2980b9")) |>
      add_trace(x = d$spB$freq, y = d$spB$amplitude,
                type = "scatter", mode = "lines",
                name = "Spectre B", fill = "tozeroy",
                fillcolor = "rgba(192,57,43,0.15)",
                line = list(color = "#c0392b")) |>
      layout(xaxis = list(title = "Fréquence"),
             yaxis = list(title = "|X(f)|"),
             legend = list(orientation = "h"))
  })

  output$cmp_diff <- renderPlotly({
    d    <- cmp_sigs()
    diff <- d$spA$amplitude - d$spB$amplitude
    col  <- ifelse(diff >= 0, "#2980b9", "#c0392b")
    plot_ly(x = d$spA$freq, y = diff, type = "bar",
            marker = list(color = col)) |>
      layout(xaxis = list(title = "Fréquence"),
             yaxis = list(title = "|X_A| − |X_B|"),
             title = "Bleu = A domine · Rouge = B domine")
  })

  output$cmp_table <- renderUI({
    d    <- cmp_sigs()
    fdom_A <- d$spA$freq[which.max(d$spA$amplitude)]
    fdom_B <- d$spB$freq[which.max(d$spB$amplitude)]
    HA   <- entropie_spectrale(d$spA)$H
    HB   <- entropie_spectrale(d$spB)$H
    rms  <- function(x) round(sqrt(mean(x^2)), 4)
    df <- data.frame(
      Indicateur = c("RMS", "Fréq. dominante",
                     "Amplitude max", "Entropie H (bits)"),
      `Signal A` = c(rms(d$sA), round(fdom_A, 4),
                     round(max(d$spA$amplitude), 4), round(HA, 3)),
      `Signal B` = c(rms(d$sB), round(fdom_B, 4),
                     round(max(d$spB$amplitude), 4), round(HB, 3)),
      check.names = FALSE
    )
    tags$table(class = "table table-sm table-bordered",
      style = "font-size:.88em;",
      tags$thead(tags$tr(
        tags$th("Indicateur"),
        tags$th("Signal A", style = "color:#2980b9;"),
        tags$th("Signal B", style = "color:#c0392b;")
      )),
      tags$tbody(
        lapply(seq_len(nrow(df)), function(i)
          tags$tr(
            tags$td(strong(df$Indicateur[i])),
            tags$td(df[i, 2]),
            tags$td(df[i, 3])
          )
        )
      )
    )
  })

  # ═══════════════════════════════════════════════════════════════════════════
  # STATIONNARITÉ
  # ═══════════════════════════════════════════════════════════════════════════

  # Résultats des tests (calculés une seule fois, réutilisés dans 3 outputs)
  stat_tests <- reactive({
    sig <- sig_data()$signal
    # Décimer si trop long (ADF/KPSS lents sur > 5000 pts)
    n   <- length(sig)
    dec <- max(1L, floor(n / 3000L))
    s   <- sig[seq(1, n, by = dec)]

    adf  <- tryCatch(tseries::adf.test(s),  error = \(e) NULL)
    kpss <- tryCatch(tseries::kpss.test(s), error = \(e) NULL)
    list(adf = adf, kpss = kpss, sig = sig, n = n)
  })

  # Helper : badge coloré selon la décision
  decision_badge <- function(stationnaire, test) {
    if (stationnaire)
      div(style = "display:inline-block; background:#27ae60; color:#fff;
                   padding:4px 12px; border-radius:12px; font-weight:600; font-size:.9em;",
          "✔ Stationnaire")
    else
      div(style = "display:inline-block; background:#c0392b; color:#fff;
                   padding:4px 12px; border-radius:12px; font-weight:600; font-size:.9em;",
          "✘ Non-stationnaire")
  }

  output$stat_adf <- renderUI({
    r <- stat_tests(); req(r$adf)
    t   <- r$adf
    p   <- t$p.value
    sta <- p <= 0.05   # H0 rejetée → stationnaire
    withMathJax(tagList(
      fluidRow(
        column(8,
          tags$table(class = "table table-sm table-borderless",
            tags$tbody(
              tags$tr(tags$td(strong("Statistique ADF :")), tags$td(round(t$statistic, 4))),
              tags$tr(tags$td(strong("Valeur p :")),
                      tags$td(format.pval(p, digits = 3, eps = 0.001))),
              tags$tr(tags$td(strong("Lags utilisés :")),
                      tags$td(t$parameter))
            )
          )
        ),
        column(4, style = "padding-top:12px;",
          decision_badge(sta, "adf")
        )
      ),
      helpText(style = "font-size:.85em; color:#666;",
        if (sta) "p < 0,05 → H₀ rejetée : le signal ne contient pas de racine unitaire."
        else     "p ≥ 0,05 → H₀ non rejetée : présence possible d'une racine unitaire.")
    ))
  })

  output$stat_kpss <- renderUI({
    r <- stat_tests(); req(r$kpss)
    t   <- r$kpss
    p   <- t$p.value
    sta <- p >= 0.05   # H0 non rejetée → stationnaire
    withMathJax(tagList(
      fluidRow(
        column(8,
          tags$table(class = "table table-sm table-borderless",
            tags$tbody(
              tags$tr(tags$td(strong("Statistique KPSS :")), tags$td(round(t$statistic, 4))),
              tags$tr(tags$td(strong("Valeur p :")),
                      tags$td(format.pval(p, digits = 3, eps = 0.001))),
              tags$tr(tags$td(strong("Troncature :")),
                      tags$td(t$parameter))
            )
          )
        ),
        column(4, style = "padding-top:12px;",
          decision_badge(sta, "kpss")
        )
      ),
      helpText(style = "font-size:.85em; color:#666;",
        if (sta) "p ≥ 0,05 → H₀ non rejetée : le signal semble stationnaire."
        else     "p < 0,05 → H₀ rejetée : le signal est probablement non-stationnaire.")
    ))
  })

  output$stat_trend <- renderPlotly({
    sig <- sig_data()$signal
    t   <- seq_along(sig)
    # Moyenne mobile (fenêtre = 10 % du signal)
    w   <- max(3L, floor(length(sig) * 0.10))
    mm  <- stats::filter(sig, rep(1/w, w), sides = 2)
    plot_ly() |>
      add_trace(x = t, y = sig, type = "scatter", mode = "lines",
                name = "Signal", line = list(color = "#2980b9", width = 0.7)) |>
      add_trace(x = t, y = mm, type = "scatter", mode = "lines",
                name = paste0("Moyenne mobile (k=", w, ")"),
                line = list(color = "#c0392b", width = 2)) |>
      layout(xaxis = list(title = "Temps"),
             yaxis = list(title = "Amplitude"),
             legend = list(orientation = "h"),
             hovermode = "x unified")
  })

  output$stat_acf <- renderPlot({
    sig <- sig_data()$signal
    # Décimer si nécessaire
    n   <- length(sig)
    dec <- max(1L, floor(n / 2000L))
    s   <- sig[seq(1, n, by = dec)]
    acf_obj <- acf(s, lag.max = min(50L, floor(length(s)/2)),
                   plot = FALSE)
    df <- data.frame(
      lag = acf_obj$lag[-1],
      acf = acf_obj$acf[-1]
    )
    ci <- qnorm(0.975) / sqrt(length(s))
    ggplot(df, aes(x = lag, y = acf)) +
      geom_hline(yintercept = 0, colour = "grey50") +
      geom_hline(yintercept = c(-ci, ci),
                 linetype = "dashed", colour = "#c0392b", linewidth = 0.7) +
      geom_segment(aes(x = lag, xend = lag, y = 0, yend = acf),
                   colour = "#2980b9", linewidth = 0.8) +
      geom_point(colour = "#2980b9", size = 1.5) +
      annotate("text", x = max(df$lag) * 0.85, y = ci + 0.04,
               label = "IC 95 %", colour = "#c0392b", size = 3.2) +
      labs(x = "Décalage (lag)", y = "Autocorrélation",
           title = "Fonction d'autocorrélation (ACF)",
           subtitle = "Barres hors de l'IC → structure temporelle significative") +
      theme_fourier()
  })

  output$stat_conclusion <- renderUI({
    r    <- stat_tests(); req(r$adf, r$kpss)
    p_adf  <- r$adf$p.value
    p_kpss <- r$kpss$p.value
    sta_adf  <- p_adf  <= 0.05
    sta_kpss <- p_kpss >= 0.05

    # Quatre cas possibles (tableau de concordance/discordance)
    cas <- paste0(if (sta_adf) "A" else "a", if (sta_kpss) "K" else "k")

    msg <- switch(cas,
      "AK" = list(
        col  = "#27ae60",
        icon = "✔",
        titre = "Les deux tests convergent : signal stationnaire",
        texte = paste0(
          "L'ADF rejette H₀ (p = ", format.pval(p_adf, digits=3), ") ",
          "et le KPSS ne rejette pas H₀ (p = ", format.pval(p_kpss, digits=3), "). ",
          "Le signal présente des propriétés statistiques stables dans le temps. ",
          "La FFT est un outil approprié pour son analyse spectrale.")
      ),
      "ak" = list(
        col  = "#c0392b",
        icon = "✘",
        titre = "Les deux tests convergent : signal non-stationnaire",
        texte = paste0(
          "L'ADF ne rejette pas H₀ (p = ", format.pval(p_adf, digits=3), ") ",
          "et le KPSS rejette H₀ (p = ", format.pval(p_kpss, digits=3), "). ",
          "Le signal contient probablement une tendance ou une structure évolutive. ",
          "Le spectre FFT représente une moyenne sur l'ensemble du signal et peut être trompeur. ",
          "Recommandations : (1) examinez le spectrogramme pour voir l'évolution temporelle, ",
          "(2) envisagez de différencier le signal (x[t] − x[t−1]) avant l'analyse FFT, ",
          "(3) utilisez l'analyse par ondelettes qui s'adapte mieux aux signaux non-stationnaires.")
      ),
      "Ak" = list(
        col  = "#f0a500",
        icon = "⚠",
        titre = "Résultats discordants — interprétation prudente requise",
        texte = paste0(
          "L'ADF rejette H₀ (p = ", format.pval(p_adf, digits=3), ") ",
          "mais le KPSS rejette aussi H₀ (p = ", format.pval(p_kpss, digits=3), "). ",
          "Cette discordance survient souvent avec des signaux dont la stationnarité est ",
          "fragile ou localement instable. Le signal pourrait être stationnaire autour d'une ",
          "tendance déterministe. Examinez la moyenne mobile et l'ACF pour trancher.")
      ),
      "aK" = list(
        col  = "#f0a500",
        icon = "⚠",
        titre = "Résultats discordants — puissance des tests insuffisante?",
        texte = paste0(
          "L'ADF ne rejette pas H₀ (p = ", format.pval(p_adf, digits=3), ") ",
          "mais le KPSS ne rejette pas non plus H₀ (p = ", format.pval(p_kpss, digits=3), "). ",
          "Les deux tests semblent incapables de trancher. Cela peut survenir avec un signal court ",
          "ou à la limite de la stationnarité. Augmentez la durée du segment analysé et ",
          "examinez l'ACF et la moyenne mobile pour un diagnostic visuel.")
      )
    )

    div(style = paste0("border-left:4px solid ", msg$col, "; padding:12px 16px; ",
                       "background:", msg$col, "11; border-radius:4px;"),
      h5(strong(msg$icon, " ", msg$titre), style = paste0("color:", msg$col, ";")),
      p(msg$texte, style = "font-size:.93em; margin-top:8px;"),
      if (cas %in% c("ak", "Ak"))
        tagList(
          hr(style = "margin:10px 0;"),
          h6(strong("En résumé pratique :"), style = "color:#555;"),
          tags$ul(style = "font-size:.88em; color:#555;",
            tags$li("FFT globale : ", em("à interpréter avec prudence")),
            tags$li("Spectrogramme : ", strong("recommandé")),
            tags$li("Ondelettes : ", strong("recommandées")),
            tags$li("Différenciation : envisager avant l'analyse")
          )
        )
    )
  })

  # ═══════════════════════════════════════════════════════════════════════════
  # SIGNAL RÉEL
  # ═══════════════════════════════════════════════════════════════════════════

  # ── Lecture du fichier ────────────────────────────────────────────────────
  real_raw <- reactive({
    req(input$real_file)
    path <- input$real_file$datapath
    ext  <- tolower(tools::file_ext(input$real_file$name))

    tryCatch({
      if (ext == "wav") {
        wav  <- tuneR::readWave(path)
        sig  <- as.numeric(wav@left)          # canal gauche
        fs   <- wav@samp.rate
        list(signal = sig, fs = fs, ncol = 1L,
             colnames = "WAV (canal gauche)", source = "wav")

      } else if (ext == "rds") {
        obj <- readRDS(path)
        if (is.numeric(obj)) {
          list(signal = obj, fs = NA, ncol = 1L,
               colnames = "RDS", source = "rds")
        } else if (is.data.frame(obj)) {
          list(signal = NULL, df = obj, fs = NA,
               ncol = ncol(obj), colnames = names(obj), source = "rds_df")
        } else stop("Format RDS non reconnu.")

      } else {  # CSV / TXT
        df <- read.csv(path, header = TRUE, stringsAsFactors = FALSE,
                       na.strings = c("", "NA", "N/A"))
        # Garder seulement les colonnes numériques
        num_cols <- sapply(df, is.numeric)
        df       <- df[, num_cols, drop = FALSE]
        if (ncol(df) == 0) stop("Aucune colonne numérique trouvée.")
        list(signal = NULL, df = df, fs = NA,
             ncol = ncol(df), colnames = names(df), source = "csv")
      }
    }, error = function(e) {
      showNotification(paste("Erreur de lecture :", e$message),
                       type = "error", duration = 6)
      NULL
    })
  })

  # ── UI dynamique : sélection de colonne (CSV multi-colonnes) ─────────────
  output$real_col_ui <- renderUI({
    r <- real_raw(); req(r)
    if (r$source %in% c("csv", "rds_df") && r$ncol > 1) {
      selectInput("real_col", NULL, choices = r$colnames, selected = r$colnames[1])
    } else {
      helpText(style = "color:#888; font-size:.85em;",
               "Colonne unique — pas de sélection nécessaire.")
    }
  })

  # ── UI dynamique : segment (début/fin) ───────────────────────────────────
  output$real_seg_ui <- renderUI({
    sig <- real_signal_full(); req(sig)
    n   <- length(sig)
    fluidRow(
      column(6, numericInput("real_seg_start", "Début (point) :",
                             value = 1L, min = 1L, max = n, step = 1L)),
      column(6, numericInput("real_seg_end",   "Fin (point) :",
                             value = min(n, 8192L), min = 1L, max = n, step = 1L))
    )
  })

  # ── Signal complet (avant segmentation) ──────────────────────────────────
  real_signal_full <- reactive({
    r <- real_raw(); req(r)
    if (r$source == "wav") return(r$signal)
    # CSV / RDS_df
    col <- if (!is.null(input$real_col)) input$real_col else r$colnames[1]
    as.numeric(r$df[[col]])
  })

  # ── Fréquence d'échantillonnage effective ─────────────────────────────────
  real_fs <- reactive({
    r <- real_raw(); req(r)
    # WAV : fs lu dans le fichier, sauf si l'utilisateur l'écrase
    if (r$source == "wav" && (is.na(input$real_fs) || input$real_fs <= 0))
      return(r$fs)
    if (!is.na(input$real_fs) && input$real_fs > 0)
      return(as.numeric(input$real_fs))
    NA_real_
  })

  # ── Signal segmenté (ce qui est analysé) ──────────────────────────────────
  real_signal <- reactive({
    sig <- real_signal_full(); req(sig)
    n   <- length(sig)
    s   <- max(1L, as.integer(input$real_seg_start %||% 1L))
    e   <- min(n,  as.integer(input$real_seg_end   %||% n))
    sig[s:e]
  })

  # ── Labels d'axe selon fs ─────────────────────────────────────────────────
  real_x_label <- reactive({
    fs <- real_fs()
    if (!is.na(fs)) "Temps (s)" else "Échantillon"
  })
  real_x_vals <- reactive({
    sig <- real_signal(); req(sig)
    fs  <- real_fs()
    if (!is.na(fs)) seq(0, (length(sig)-1)/fs, length.out = length(sig))
    else            seq_along(sig)
  })
  real_freq_label <- reactive({
    if (!is.na(real_fs())) "Fréquence (Hz)" else "Fréquence normalisée"
  })
  real_freq_vals <- reactive({
    sig <- real_signal(); req(sig); fs <- real_fs()
    n   <- length(sig)
    fq  <- seq(0, 0.5, length.out = floor(n/2) + 1)
    if (!is.na(fs)) fq * fs else fq
  })

  # ── Spectre du signal réel ────────────────────────────────────────────────
  real_spectrum <- reactive({
    compute_spectrum(real_signal())
  })

  # ── Panneau info ─────────────────────────────────────────────────────────
  output$real_info <- renderUI({
    sig <- real_signal_full()
    if (is.null(sig)) return(helpText("Chargez un fichier pour commencer."))
    fs   <- real_fs()
    n    <- length(sig)
    fr   <- function(x, d) format(round(x, d), decimal.mark = ",")
    dur  <- if (!is.na(fs)) paste0(fr(n/fs, 2), " s") else paste0(n, " points")
    tags$div(style = "color:#444; margin-bottom:8px;",
      tags$b("Points totaux : "), n, "  ·  ",
      tags$b("Durée : "), dur,
      if (!is.na(fs)) tagList("  ·  ", tags$b("fs : "), paste0(fs, " Hz")),
      "  ·  ",
      tags$b("Min / Max : "), fr(min(sig, na.rm=TRUE), 3), " / ",
                              fr(max(sig, na.rm=TRUE), 3)
    )
  })

  # Spectre AFFICHÉ : fenêtre de Hann facultative (amplitudes corrigées du gain
  # moyen de la fenêtre). L'analyse et le filtrage utilisent le spectre brut.
  real_spectrum_aff <- reactive({
    sig <- real_signal(); req(sig)
    if (!isTRUE(input$real_window)) return(real_spectrum())
    w  <- win_hanning(length(sig))
    sp <- compute_spectrum((sig - mean(sig)) * w)
    sp$amplitude <- sp$amplitude / mean(w); sp$puissance <- sp$amplitude^2
    sp
  })

  # ── Voix : F0, harmoniques, formants (si fs connu) ───────────────────────
  real_voix <- reactive({
    sig <- real_signal(); req(sig); fs <- real_fs()
    if (is.na(fs)) return(list(f0 = NA_real_, lpc = NULL))
    list(f0  = estimate_f0(sig, fs),
         lpc = if (fs >= 8000) lpc_formants(sig, fs) else NULL)
  })

  # ── Aperçu temporel ───────────────────────────────────────────────────────
  output$real_preview <- renderPlotly({
    sig <- real_signal_full(); req(sig)
    # Pour l'aperçu, décimer si trop long (> 5000 pts) pour la fluidité
    n   <- length(sig)
    dec <- max(1L, floor(n / 5000L))
    idx <- seq(1L, n, by = dec)
    fs  <- real_fs()
    x   <- if (!is.na(fs)) (idx-1)/fs else idx
    plot_ly(x = x, y = sig[idx], type = "scatter", mode = "lines",
            line = list(color = "#2980b9", width = 0.8)) |>
      layout(xaxis = list(title = real_x_label()),
             yaxis = list(title = "Amplitude"),
             hovermode = "x")
  })

  # ── Spectre d'amplitude ───────────────────────────────────────────────────
  output$real_amplitude <- renderPlotly({
    sp <- real_spectrum_aff(); fq <- real_freq_vals(); v <- real_voix()
    plt <- plot_ly(x = fq, y = sp$amplitude, type = "scatter", mode = "lines",
            fill = "tozeroy", fillcolor = "rgba(41,128,185,0.2)",
            line = list(color = "#2980b9"), name = "Spectre")
    if (!is.null(v$lpc)) {
      env <- v$lpc$env; lin <- 10^(env$db / 20)
      lin <- lin / max(lin) * max(sp$amplitude)
      plt <- plt |> add_trace(x = env$freq, y = lin, type = "scatter", mode = "lines",
                              fill = "none", name = "Enveloppe LPC (formants)",
                              line = list(color = "#e67e22", width = 2.5))
      for (k in seq_along(v$lpc$formants))
        plt <- plt |> add_annotations(x = v$lpc$formants[k], y = max(sp$amplitude),
                                      text = paste0("F", k), showarrow = FALSE,
                                      font = list(color = "#b9770e", size = 14))
    }
    plt |> layout(xaxis = list(title = real_freq_label()),
                  yaxis = list(title = "|X(f)|"),
                  legend = list(orientation = "h", y = -0.3),
                  title = if (isTRUE(input$real_window)) "Spectre d'amplitude (fenêtre de Hann)"
                          else "Spectre d'amplitude")
  })

  # ── Spectre de puissance ──────────────────────────────────────────────────
  output$real_puissance <- renderPlotly({
    sp <- real_spectrum_aff(); fq <- real_freq_vals()
    plot_ly(x = fq, y = sp$puissance, type = "scatter", mode = "lines",
            fill = "tozeroy", fillcolor = "rgba(192,57,43,0.2)",
            line = list(color = "#c0392b")) |>
      layout(xaxis = list(title = real_freq_label()),
             yaxis = list(title = "|X(f)|²"),
             title = "Spectre de puissance")
  })

  # ── Pics du spectre, étiquetés par rapport à F0 ─────────────────────────
  # Les pics d'un son voisé sont les HARMONIQUES k·F0. Les formants ne sont pas
  # des pics isolés : ce sont les bosses de l'enveloppe (estimées par LPC).
  real_formants <- reactive({
    sp  <- real_spectrum()
    fq  <- real_freq_vals()
    fs  <- real_fs()
    idx <- find_peaks(sp$puissance, seuil = 1.5)
    if (length(idx) == 0) return(NULL)
    df <- data.frame(
      idx      = idx,
      freq     = fq[idx],
      amp      = sp$amplitude[idx],
      puissance = sp$puissance[idx],
      pct      = 100 * sp$energie[idx]
    ) |> arrange(freq)
    seuil_hz <- if (!is.na(fs)) 30 else 0.003
    groupes  <- cumsum(c(TRUE, diff(df$freq) > seuil_hz))
    df <- df |>
      mutate(groupe = groupes) |>
      group_by(groupe) |>
      slice_max(puissance, n = 1, with_ties = FALSE) |>
      ungroup() |>
      arrange(desc(puissance)) |>
      head(12) |>
      arrange(freq)
    f0 <- real_voix()$f0
    df$label <- if (!is.na(f0)) {
      k <- round(df$freq / f0)
      ifelse(k >= 1 & abs(df$freq - k * f0) <= 0.04 * k * f0,
             ifelse(k == 1, "Fondamentale (k = 1)", paste0("Harmonique k = ", k)),
             "Pic non harmonique")
    } else "Pic"
    df
  })

  # ── Table des pics avec annotation ───────────────────────────────────────
  output$real_pics <- renderDT({
    df <- real_formants(); v <- real_voix(); fs <- real_fs()
    if (is.null(df))
      return(datatable(data.frame(Message = "Aucun pic détecté."), rownames = FALSE))
    unite <- real_freq_label()
    tab <- data.frame(
      Composante   = df$label,
      Fréquence    = round(df$freq, if (!is.na(fs)) 1 else 4),
      Amplitude    = round(df$amp, 4),
      `% énergie`  = round(df$pct, 2),
      check.names  = FALSE
    )
    if (!is.na(v$f0))
      tab <- rbind(data.frame(Composante = "F0 (autocorrélation)", Fréquence = round(v$f0, 1),
                              Amplitude = NA, `% énergie` = NA, check.names = FALSE), tab)
    if (!is.null(v$lpc) && length(v$lpc$formants))
      tab <- rbind(tab, data.frame(Composante = paste0("Formant F", seq_along(v$lpc$formants),
                                                       " (enveloppe LPC)"),
                                   Fréquence = round(v$lpc$formants, 0),
                                   Amplitude = NA, `% énergie` = NA, check.names = FALSE))
    names(tab)[2] <- unite
    datatable(tab, rownames = FALSE, class = "cell-border stripe compact",
              options = list(dom = "t", pageLength = 30, ordering = FALSE)) |>
      formatRound(2, if (!is.na(fs)) 1 else 4, dec.mark = ",", mark = " ") |>
      formatRound(3, 4, dec.mark = ",", mark = " ") |>
      formatRound(4, 2, dec.mark = ",")
  })

  # ── Interprétation complète ───────────────────────────────────────────────
  output$real_interpretation <- renderUI({
    sig <- real_signal();  req(sig)
    sp  <- real_spectrum()
    fq  <- real_freq_vals()
    fs  <- real_fs()
    fm  <- real_formants()
    n   <- length(sig)
    fr  <- function(x, d = 2) format(round(x, d), decimal.mark = ",", big.mark = " ")

    # ── Statistiques de base ─────────────────────────────────────────────
    moy    <- mean(sig);   med  <- median(sig)
    s_sd   <- sd(sig);     rng  <- diff(range(sig))
    skew   <- (sum((sig - moy)^3)/n) / s_sd^3
    kurt   <- (sum((sig - moy)^4)/n) / s_sd^4 - 3
    dur_s  <- if (!is.na(fs)) n/fs else NA
    ny_hz  <- if (!is.na(fs)) fs/2 else 0.5

    # ── Entropie spectrale ───────────────────────────────────────────────
    ent     <- entropie_spectrale(sp)
    H <- ent$H; H_max <- ent$H_max; H_norm <- ent$H_norm
    v       <- real_voix()
    complexite <- if (H_norm < 20) "très faible (signal quasi-pur)"
                  else if (H_norm < 40) "faible (quelques composantes dominantes)"
                  else if (H_norm < 60) "modérée (signal structuré)"
                  else if (H_norm < 80) "élevée (signal complexe)"
                  else "très élevée (proche du bruit blanc)"

    # ── Énergie et dominance spectrale ──────────────────────────────────
    k_95     <- k_energie(sp, 0.95)
    top_k    <- order(sp$energie, decreasing = TRUE)[seq_len(k_95)]
    f_k95    <- max(fq[top_k])                    # plus haute fréquence parmi ces k_95
    pct_top1 <- round(100 * max(sp$energie), 1)

    # ── Fréquence dominante ──────────────────────────────────────────────
    f_dom <- fq[which.max(sp$amplitude)]
    f_dom_lbl <- if (!is.na(fs)) paste0(fr(f_dom, 1), " Hz")
                 else paste0(fr(f_dom, 4), " (normalisée)")

    # ── DC component (composante continue) ───────────────────────────────
    dc_pct <- round(100 * sp$energie[1], 1)

    # ── Couleur de complexité ────────────────────────────────────────────
    col_H <- if (H_norm < 30) "#27ae60" else if (H_norm < 70) "#f0a500" else "#c0392b"

    withMathJax(
      # ══ Titre ═══════════════════════════════════════════════════════════
      h4(strong("🔍 Rapport d'analyse du signal"), style = "color:#1a3a5c; margin-bottom:16px;"),

      # ══ 1. Caractéristiques générales ═══════════════════════════════════
      card(card_header("1. Caractéristiques générales"),
        fluidRow(
          column(6,
            tags$table(class = "table table-sm table-borderless",
              style = "font-size:.92em;",
              tags$tbody(
                tags$tr(tags$td(strong("Nombre de points :")), tags$td(n)),
                tags$tr(tags$td(strong("Durée :")),
                        tags$td(if (!is.na(fs)) paste0(fr(dur_s, 3), " s (fs = ", fs, " Hz)")
                                else "Non déterminée (fs absent)")),
                tags$tr(tags$td(strong("Fréquence de Nyquist :")),
                        tags$td(if (!is.na(fs)) paste0(ny_hz, " Hz")
                                else "0.5 (normalisée)"))
              )
            )
          ),
          column(6,
            tags$table(class = "table table-sm table-borderless",
              style = "font-size:.92em;",
              tags$tbody(
                tags$tr(tags$td(strong("Moyenne :")),   tags$td(fr(moy, 4))),
                tags$tr(tags$td(strong("Écart-type :")), tags$td(fr(s_sd, 4))),
                tags$tr(tags$td(strong("Asymétrie :")),
                        tags$td(paste0(fr(skew, 3),
                          if (abs(skew) < 0.5) " (distribution symétrique)"
                          else if (skew > 0) " (queue à droite)"
                          else " (queue à gauche)"))),
                tags$tr(tags$td(strong("Kurtosis exc. :")),
                        tags$td(paste0(fr(kurt, 3),
                          if (abs(kurt) < 1) " (proche d'une gaussienne)"
                          else if (kurt > 0) " (queues lourdes — leptokurtique)"
                          else " (queues légères — platykurtique)")))
              )
            )
          )
        ),
        if (abs(moy) > 0.05 * s_sd)
          D(class = "warn-box", style = "margin-top:8px;",
            strong("⚠ Composante continue détectable"), " (DC = ", fr(dc_pct, 1), " % de l'énergie). ",
            "La moyenne du signal est non nulle (", fr(moy, 4), "). ",
            "Cela se manifeste comme un pic à 0 Hz dans le spectre. ",
            "Si ce n'est pas un artefact, envisagez de soustraire la moyenne avant l'analyse."
          )
      ),

      # ══ 2. Structure fréquentielle ═══════════════════════════════════════
      card(card_header("2. Structure fréquentielle"),
        P(strong("Fréquence dominante : "), f_dom_lbl,
          " — concentre ", fr(pct_top1, 1), " % de l'énergie spectrale totale."),
        P(strong("Concentration spectrale : "),
          k_95, " composantes suffisent à expliquer 95 % de l'énergie."),

        if (!is.na(v$f0)) {
          f0 <- v$f0
          reg <- if (f0 < 85) "très grave" else if (f0 < 165) "grave (registre typique d'une voix d'homme)"
                 else if (f0 < 255) "moyenne (registre typique d'une voix de femme)"
                 else if (f0 < 400) "aiguë (voix d'enfant, soprano)" else "très aiguë ou non vocale"
          tagList(
            hr(style = "margin:8px 0;"),
            h6(strong("Son périodique : fondamentale, harmoniques et formants")),
            P(strong("F0 ≈ ", format(round(f0, 1), decimal.mark = ","), " Hz"),
              " (autocorrélation) — hauteur ", reg, ". ",
              "Les pics du spectre sont les ", strong("harmoniques"), " k × F0 ; ",
              "le tableau des pics indique le rang k de chacun."),
            if (!is.null(v$lpc) && length(v$lpc$formants))
              P(strong(paste0("Formants (enveloppe LPC, ordre ", v$lpc$ordre, ") : ")),
                paste0("F", seq_along(v$lpc$formants), " ≈ ",
                       round(v$lpc$formants), " Hz", collapse = " ; "), ". ",
                "Les formants sont les résonances du conduit vocal : ce sont les ",
                strong("bosses de l'enveloppe"), " (courbe orange du spectre d'amplitude), ",
                "pas des pics individuels. F1 et F2 caractérisent surtout la voyelle prononcée.")
          )
        } else if (!is.na(fs)) {
          P(class = "help-block", style = "margin-top:8px;",
            "Aucune périodicité nette entre 60 et 500 Hz : le signal n'a pas de fondamentale vocale ",
            "identifiable (bruit, son non voisé, ou signal non vocal).")
        }
      ),

      # ══ 3. Complexité et entropie ════════════════════════════════════════
      card(card_header("3. Complexité spectrale"),
        fluidRow(
          column(8,
            P(strong("Entropie spectrale H = "), fr(H, 3), " bits ",
              "(", fr(H_norm, 1), " % du maximum théorique de ",
              fr(H_max, 2), " bits)."),
            P("La complexité du signal est ", strong(complexite), "."),
            div(style = paste0("background:#e8e8e8; border-radius:4px; height:14px; width:100%; margin:6px 0;"),
              div(style = paste0("background:", col_H, "; height:14px; border-radius:4px; ",
                                 "width:", round(H_norm), "%;"))
            ),
            P(style = "font-size:.85em; color:#666;",
              "H = 0 : une seule sinusoïde tombant exactement sur la grille FFT. ",
              "H = H_max : énergie parfaitement uniforme ; un bruit blanc réel atteint environ 92 % de H_max.")
          ),
          column(4,
            div(style = paste0("background:#f8f8f8; border:2px solid ", col_H,
                               "; border-radius:8px; padding:12px; text-align:center;"),
              h4(strong(fr(H, 2)), " bits", style = paste0("color:", col_H, ";")),
              P(style = "font-size:.82em; color:#666; margin:0;",
                "H / H_max = ", fr(H_norm, 1), " %")
            )
          )
        )
      ),

      # ══ 4. Recommandations ═══════════════════════════════════════════════
      card(card_header("4. Recommandations pour l'analyse"),
        tags$ul(style = "line-height:2em; font-size:.93em;",
          # DC
          if (dc_pct > 2)
            tags$li(strong("Composante continue élevée (", fr(dc_pct, 1), " %) :"),
                    " Soustrayez la moyenne (", code("sig - mean(sig)"),
                    ") avant l'analyse spectrale pour éviter que le pic DC ne masque les autres composantes."),
          # Stationnarité
          tags$li(strong("Stationnarité :"),
                  " Si le signal varie dans le temps (parole, séisme, ECG), ",
                  "le spectre global peut être trompeur. Utilisez le ",
                  strong("Spectrogramme"), " pour voir l'évolution fréquentielle."),
          # Résolution fréquentielle
          tags$li(strong("Résolution fréquentielle : "),
                  if (!is.na(fs))
                    paste0(fr(fs/n, 2), " Hz/bin pour ce signal. ",
                           "Pour améliorer la résolution, augmentez la durée du segment analysé.")
                  else
                    paste0(fr(1/n, 5), " (normalisé)/bin. Augmentez N pour plus de précision.")),
          # Fenêtrage
          tags$li(strong("Fuite spectrale :"),
                  " Si des pics vous semblent élargis ou entourés de lobes secondaires, ",
                  "cochez ", strong("« Spectre affiché avec fenêtre de Hanning »"),
                  " dans le panneau de filtrage du signal réel."),
          # Reconstruction
          tags$li(strong("Reconstruction :"),
                  " Les ", k_95, " fréquences les plus énergétiques expliquent 95 % de l'énergie. ",
                  "Ce ne sont pas forcément les plus basses : la plus haute d'entre elles est ",
                  strong(if (!is.na(fs)) paste0(fr(f_k95, 1), " Hz") else fr(f_k95, 4)),
                  ". Un passe-bas dont la coupure dépasse cette valeur préserve l'essentiel du signal."),
          # Audio
          if (!is.na(fs) && fs >= 8000)
            tags$li(strong("Signal audio détecté (fs = ", fs, " Hz) :"),
                    " La fréquence de Nyquist est ", ny_hz, " Hz. ",
                    "La plage audible (20–20 000 Hz) est ",
                    if (ny_hz >= 20000) "entièrement couverte."
                    else paste0("couverte jusqu'à ", ny_hz, " Hz."))
        )
      )
    ) # fin withMathJax
  }) # fin renderUI

  # ── Filtrage du signal réel ───────────────────────────────────────────────
  real_filtre_data <- reactive({
    sig  <- real_signal(); req(sig)
    sp   <- real_spectrum(); fq <- real_freq_vals()
    fs   <- real_fs()
    flo  <- as.numeric(input$real_f_low  %||% 0)
    fhi  <- as.numeric(input$real_f_high %||% max(fq))
    type <- input$real_filtre_type %||% "low"

    # Convertir les bornes Hz → fréquences normalisées si fs fourni
    if (!is.na(fs)) { flo <- flo / fs; fhi <- fhi / fs }
    flo <- max(0, min(0.5, flo)); fhi <- max(0, min(0.5, fhi))

    if (flo > fhi) { tmp <- flo; flo <- fhi; fhi <- tmp }
    # Masque correct pour N pair ou impair ; aucune fenêtre appliquée au signal
    # reconstruit (elle écraserait ses bords).
    msk     <- filter_mask(sp$freq, type, flo, fhi)
    sig_rec <- apply_mask(sig, msk)

    list(t = real_x_vals(), sig = sig, sig_rec = sig_rec,
         residu = sig - sig_rec,
         freq = fq, sp_orig = sp$amplitude,
         sp_filt = sp$amplitude * msk)
  })

  output$real_filtered_sig <- renderPlotly({
    fd <- real_filtre_data()
    plot_ly() |>
      add_trace(x = fd$t, y = fd$sig, type = "scatter", mode = "lines",
                name = "Original",
                line = list(color = "#2980b9", width = 1, dash = "dot")) |>
      add_trace(x = fd$t, y = fd$sig_rec, type = "scatter", mode = "lines",
                name = "Filtré",
                line = list(color = "#c0392b", width = 1.5)) |>
      layout(xaxis = list(title = real_x_label()),
             yaxis = list(title = "Amplitude"),
             legend = list(orientation = "h"),
             hovermode = "x unified")
  })

  output$real_filtered_spec <- renderPlotly({
    fd <- real_filtre_data()
    plot_ly() |>
      add_trace(x = fd$freq, y = fd$sp_orig, type = "scatter", mode = "lines",
                name = "Original",
                line = list(color = "#2980b9", dash = "dot")) |>
      add_trace(x = fd$freq, y = fd$sp_filt, type = "scatter", mode = "lines",
                fill = "tozeroy", fillcolor = "rgba(192,57,43,0.2)",
                name = "Filtré", line = list(color = "#c0392b")) |>
      layout(xaxis = list(title = real_freq_label()),
             yaxis = list(title = "Amplitude"),
             legend = list(orientation = "h"))
  })

  output$real_residu <- renderPlotly({
    fd  <- real_filtre_data()
    r   <- format(round(rms(fd$residu), 5), decimal.mark = ",")
    plot_ly(x = fd$t, y = fd$residu, type = "scatter", mode = "lines",
            line = list(color = "#8e44ad", width = 0.8)) |>
      layout(title  = paste0("Résidu = original − filtré  (RMS = ", r, ")"),
             xaxis  = list(title = real_x_label()),
             yaxis  = list(title = "Amplitude"))
  })

  # ── Spectrogramme du signal réel ─────────────────────────────────────────
  output$real_spectro <- renderPlot({
    sig  <- real_signal(); req(sig)
    wlen <- as.integer(input$real_win_size %||% 256L)
    if (wlen >= length(sig)) wlen <- 64L
    fs   <- real_fs()
    Fs   <- if (!is.na(fs)) fs else 1

    tryCatch({
      sp <- specgram(sig, n = wlen, Fs = Fs,
                     window  = win_fn(input$real_win_type %||% "hanning", wlen),
                     overlap = floor(wlen * 0.5))
      S  <- 20 * log10(abs(sp$S) + 1e-10)
      S  <- (S - min(S)) / (max(S) - min(S) + 1e-10)
      x_lbl <- if (!is.na(fs)) "Temps (s)" else "Temps"
      y_lbl <- if (!is.na(fs)) "Fréquence (Hz)" else "Fréquence normalisée"

      # Limite fréquentielle — auto (Nyquist) ou manuelle
      fmax_plot <- if (isTRUE(input$real_fmax_auto) || is.na(fs)) {
        max(sp$f)
      } else {
        min(as.numeric(input$real_fmax %||% 5000), max(sp$f))
      }

      par(mar = c(4, 4, 3, 1))
      image(x = sp$t, y = sp$f, z = t(S),
            col  = hcl.colors(100, "Viridis"),
            xlab = x_lbl, ylab = y_lbl,
            ylim = c(0, fmax_plot),
            main = paste0("Spectrogramme du signal réel (TFCT)",
                          if (!isTRUE(input$real_fmax_auto) && !is.na(fs))
                            paste0(" — 0 à ", round(fmax_plot), " Hz") else ""))
      box()
    }, error = \(e) {
      plot.new()
      title("Erreur — réduisez la taille de fenêtre ou vérifiez le signal")
    })
  })

} # fin server

shinyApp(ui = ui, server = server)
