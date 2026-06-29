#' Bootstrap Theme for mapsf.gui
#'
#' @return A [bslib::bs_theme()].
#' @noRd
bs_theme_mapsfgui <- function() {
  theme <- bslib::bs_theme(
    version = 5L,
    preset = "united", # "flatly", "lumen", "minty", "litera", "yeti", "solar", "pulse", "bootstrap", "cerulean", "zephyr", "materia"
    font_scale = 0.8,
    spacer = "0.75rem",
    "font-size-base" = "0.875rem"
  )

  callout_sass <- "
    // Callout blocks (independent of previous theme code)
    // Uses Bootstrap SASS variables so colors adapt to the active preset
    $callout-variants: (
      'primary': $primary,
      'secondary': $secondary,
      'info': $info,
      'success': $success,
      'warning': $warning,
      'danger': $danger,
      'tip': $teal,
      'note': $indigo,
    );

    .callout {
      padding: 1rem 1rem 1rem 1.25rem;
      margin-bottom: 1rem;
      border-radius: $border-radius;
      border: 1px solid transparent;
      border-left-width: 0.35rem;

      // Callout title (optional)
      .callout-title {
        display: flex;
        align-items: center;
        gap: 0.4rem;
        font-weight: $font-weight-semibold;
        margin-bottom: 0.4rem;
      }

      // Icon inside title
      .callout-icon {
        flex-shrink: 0;
      }

      p:last-child {
        margin-bottom: 0;
      }
    }

    @each $name, $color in $callout-variants {
      .callout-#{$name} {
        background-color: tint-color($color, 90%);
        border-color: tint-color($color, 60%);
        border-left-color: $color;
        color: shade-color($color, 40%);

        .callout-title {
          color: shade-color($color, 20%);
        }

        a {
          color: shade-color($color, 30%);
          text-decoration: underline;
          &:hover { color: shade-color($color, 50%); }
        }
      }
    }

    // Dark mode overrides for callouts
    [data-bs-theme='dark'] {
      $callout-dark-variants: (
        'primary': $primary,
        'secondary': $secondary,
        'info': $info,
        'success': $success,
        'warning': $warning,
        'danger': $danger,
        'tip': $teal,
        'note': $indigo,
      );

      @each $name, $color in $callout-dark-variants {
        .callout-#{$name} {
          background-color: shade-color($color, 75%);
          border-color: shade-color($color, 50%);
          border-left-color: tint-color($color, 20%);
          color: tint-color($color, 70%);

          .callout-title {
            color: tint-color($color, 85%);
          }

          a {
            color: tint-color($color, 60%);
            &:hover { color: tint-color($color, 80%); }
          }
        }
      }
    }

    // Collapsible info callout trigger
    .callout-info-wrapper {
      display: inline-flex;
      align-items: flex-start;
      gap: 0.4rem;
      vertical-align: middle;
    }

    .callout-info-trigger {
      vertical-align: bottom;
      display: inline-flex;
      align-items: center;
      padding: 0;
      background: none;
      border: none;
      cursor: pointer;
      color: $info;
      opacity: 0.75;
      transition: opacity 0.15s;

      &:hover { opacity: 1; }

      .callout-info-trigger-icon {
        font-size: 1.1em;
      }
    }

    // Inside the callout: close button pushed to the right
    .callout-info-collapsible {
      .callout-title {
        justify-content: flex-start;

        .callout-info-close {
          margin-left: auto;
          display: inline-flex;
          align-items: center;
          padding: 0;
          background: none;
          border: none;
          cursor: pointer;
          color: inherit;
          opacity: 0.6;
          transition: opacity 0.15s;

          &:hover { opacity: 1; }
        }
      }
    }
    "

  nuance_denver_theme_sass <- "
    $nuance-bg: #F2F5EE;
    $nuance-surface: #FFFFFF;
    $nuance-fg: #111A12;
    $nuance-muted: #6A7A6C;

    $nuance-primary: #2DB84B;
    $nuance-secondary: #7B35C1;
    $nuance-success: #1E9E4F;
    $nuance-info: #2196C8;
    $nuance-warning: #F5C518;
    $nuance-danger: #E8407A;

    $nuance-border: #111A12;
    $nuance-border-width: 2.5px;
    $nuance-radius: 6px;
    // $nuance-shadow: 3px 3px 0px $nuance-primary;
    $nuance-shadow: 3px 3px 0px $nuance-border;
    $nuance-shadow-color: 3px 3px 0px $nuance-primary;

    $nuance-dark-bg: #161C17;
    $nuance-dark-surface: #1F2A20;
    $nuance-dark-fg: #E8F0E9;
    $nuance-dark-muted: #8A9E8C;
    $nuance-dark-border: #E8F0E9;
    $nuance-dark-shadow: 3px 3px 0px rgba(45, 184, 75, 0.5);

    body {
      font-family: 'Space Grotesk', sans-serif;
      font-size: 0.875rem;
      background-color: $nuance-bg;
      color: $nuance-fg;
      -webkit-font-smoothing: antialiased;
    }

    [data-bs-theme=\"dark\"] body,
    [data-bs-theme=\"dark\"] {
      background-color: $nuance-dark-bg;
      color: $nuance-dark-fg;
    }

    h1, h2, h3, h4, h5, h6,
    .h1, .h2, .h3, .h4, .h5, .h6 {
      font-family: 'Space Mono', monospace;
      font-weight: 500;
      letter-spacing: -0.02em;
    }

    .btn {
      font-family: 'Space Grotesk', sans-serif;
      font-weight: 600;
      border-radius: $nuance-radius;
      border-width: $nuance-border-width;
      border-style: solid;
      box-shadow: $nuance-shadow;
      transition: box-shadow 0.1s ease, transform 0.1s ease;
      text-transform: uppercase;
      font-size: 0.8rem;
      letter-spacing: 0.04em;
      padding: 0.25rem 0.6rem;

      &:hover, &:focus {
        box-shadow: 1px 1px 0px $nuance-primary;
        transform: translate(2px, 2px);
      }

      &:active {
        box-shadow: none;
        transform: translate(3px, 3px);
      }

      &:focus:not(:focus-visible) {
        box-shadow: $nuance-shadow;
        transform: translate(0, 0);
      }
    }

    .btn-primary {
      background-color: $nuance-primary;
      border-color: $nuance-border;
      color: #FFFFFF;
      box-shadow: $nuance-shadow;
      &:hover { background-color: darken($nuance-primary, 8%); border-color: $nuance-border; color: #FFFFFF; }
    }

    .btn-secondary {
      background-color: $nuance-secondary;
      border-color: $nuance-border;
      color: #FFFFFF;
      &:hover { background-color: darken($nuance-secondary, 8%); border-color: $nuance-border; color: #FFFFFF; }
    }

    .btn-outline-primary {
      color: $nuance-primary;
      border-color: $nuance-border;
      background-color: transparent;
      box-shadow: $nuance-shadow;
      &:hover { background-color: $nuance-primary; color: #fff; }
    }

    // Additional colored button in Denver style
    .btn-warning {
      background-color: $nuance-warning;
      border-color: $nuance-border;
      color: $nuance-fg;
      box-shadow: 3px 3px 0px $nuance-border;
      &:hover { background-color: darken($nuance-warning, 8%); border-color: $nuance-border; color: $nuance-fg; }
      &:hover, &:focus { box-shadow: 1px 1px 0px $nuance-border; }
      &:focus:not(:focus-visible) { box-shadow: 3px 3px 0px $nuance-border; transform: translate(0, 0); }
    }

    .btn-danger {
      background-color: $nuance-danger;
      border-color: $nuance-border;
      color: #FFFFFF;
      box-shadow: 3px 3px 0px $nuance-border;
      &:hover { background-color: darken($nuance-danger, 8%); border-color: $nuance-border; color: #FFFFFF; }
      &:hover, &:focus { box-shadow: 1px 1px 0px $nuance-border; }
      &:focus:not(:focus-visible) { box-shadow: 3px 3px 0px $nuance-border; transform: translate(0, 0); }
    }

    [data-bs-theme=\"dark\"] .btn {
      box-shadow: $nuance-dark-shadow;
      &:hover, &:focus { box-shadow: 1px 1px 0px rgba(45, 184, 75, 0.6); }
      &:active { box-shadow: none; }
    }

    .card {
      border: $nuance-border-width solid $nuance-border;
      border-radius: $nuance-radius;
      box-shadow: $nuance-shadow;
      background-color: $nuance-surface;

      .card-header {
        font-family: 'Space Mono', monospace;
        font-weight: 500;
        font-size: 0.85rem;
        text-transform: uppercase;
        letter-spacing: 0.05em;
        border-bottom: $nuance-border-width solid $nuance-border;
        // background-color: $nuance-primary; // Green header... maybe we should change it
        background-color: $nuance-warning;
        color: #FFFFFF;
        padding: 0.5rem 0.75rem;
      }

      .card-footer {
        border-top: $nuance-border-width solid $nuance-border;
        background-color: $nuance-bg;
      }
    }

    [data-bs-theme=\"dark\"] .card {
      border-color: $nuance-dark-border;
      box-shadow: $nuance-dark-shadow;
      background-color: $nuance-dark-surface;

      .card-header {
        border-color: $nuance-dark-border;
        background-color: darken($nuance-primary, 20%);
        color: $nuance-dark-fg;
      }

      .card-footer {
        border-color: $nuance-dark-border;
        background-color: $nuance-dark-bg;
      }
    }

    .navbar {
      border-bottom: $nuance-border-width solid $nuance-border;
      font-family: 'Space Mono', monospace;
      font-size: 0.85rem;
      letter-spacing: 0.03em;
      // background-color: $nuance-primary !important; // Green navbar... maybe we should change it
      background-color: $nuance-warning !important;
      // color: #ffffff;
      // color: var(--bs-body-color);
      color: $nuance-fg;
    }

    .navbar-brand {
      font-weight: 500;
      font-size: 1rem;
      text-transform: uppercase;
      // color: #FFFFFF !important;
      // color: var(--bs-body-color) !important;
      color: $nuance-fg;
    }

    .navbar-nav .nav-link {
      // color: rgba(255, 255, 255, 0.85) !important;
      // color: var(--bs-body-color) !important;
      color: $nuance-fg;
      &:hover {
        // color: #FFFFFF !important;
        // color: var(--bs-body-color);
        color: $nuance-fg;
      }
    }

    [data-bs-theme=\"dark\"] .navbar {
      border-color: $nuance-dark-border;
      // background-color: darken($nuance-warning, 22%) !important;
    }

    .form-control,
    .form-select {
      border: $nuance-border-width solid $nuance-border;
      border-radius: $nuance-radius;
      background-color: $nuance-surface;
      color: $nuance-fg;
      font-family: 'Space Grotesk', sans-serif;
      transition: box-shadow 0.15s ease;

      &:focus {
        border-color: $nuance-primary;
        box-shadow: 2px 2px 0px $nuance-primary;
        outline: none;
      }
    }

    [data-bs-theme=\"dark\"] {
      .form-control,
      .form-select {
        border-color: $nuance-dark-border;
        background-color: $nuance-dark-surface;
        color: $nuance-dark-fg;

        &:focus {
          border-color: $nuance-primary;
          box-shadow: 2px 2px 0px $nuance-primary;
        }
      }

      select.form-select:not([multiple]),
      select.form-control:not([multiple]) {
        background-image: url(\"data:image/svg+xml,%3csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 16 16'%3e%3cpath fill='none' stroke='%23E8F0E9' stroke-linecap='round' stroke-linejoin='round' stroke-width='2' d='m2 5 6 6 6-6'/%3e%3c/svg%3e\");
      }
    }

    .table {
      border: $nuance-border-width solid $nuance-border;
      font-size: 0.875rem;

      th {
        font-family: 'Space Mono', monospace;
        font-size: 0.78rem;
        text-transform: uppercase;
        letter-spacing: 0.06em;
        background-color: $nuance-primary;
        color: #FFFFFF;
        border-bottom: $nuance-border-width solid $nuance-border;
      }

      td {
        border-color: rgba(17, 26, 18, 0.12);
      }
    }

    [data-bs-theme=\"dark\"] .table {
      border-color: $nuance-dark-border;

      th {
        background-color: darken($nuance-primary, 20%);
        border-color: $nuance-dark-border;
        color: $nuance-dark-fg;
      }

      td {
        border-color: rgba(232, 240, 233, 0.12);
        color: $nuance-dark-fg;
      }
    }

    .badge {
      font-family: 'Space Mono', monospace;
      font-size: 0.72rem;
      font-weight: 500;
      text-transform: uppercase;
      letter-spacing: 0.04em;
      border-radius: $nuance-radius;
      border: 1.5px solid $nuance-border;
    }

    .badge.bg-primary   { background-color: $nuance-primary !important; }
    .badge.bg-secondary { background-color: $nuance-secondary !important; }
    .badge.bg-warning   { background-color: $nuance-warning !important; color: $nuance-fg !important; }
    .badge.bg-danger    { background-color: $nuance-danger !important; }

    .alert {
      border: $nuance-border-width solid $nuance-border;
      border-radius: $nuance-radius;
      border-left: 5px solid $nuance-border;
    }

    .alert-primary { background-color: lighten($nuance-primary, 42%); border-left-color: $nuance-primary; color: shade-color($nuance-primary, 40%); }
    .alert-success  { background-color: lighten($nuance-success, 48%); border-left-color: $nuance-success; color: shade-color($nuance-success, 40%); }
    .alert-warning  { background-color: lighten($nuance-warning, 36%); border-left-color: $nuance-warning; color: shade-color($nuance-warning, 55%); }
    .alert-danger   { background-color: lighten($nuance-danger, 30%);  border-left-color: $nuance-danger;  color: shade-color($nuance-danger, 40%); }
    .alert-info     { background-color: lighten($nuance-info, 40%);    border-left-color: $nuance-info;    color: shade-color($nuance-info, 40%); }

    [data-bs-theme='dark'] {
      .alert {
        border-color: rgba(255, 255, 255, 0.15);
      }

      .alert-primary { background-color: shade-color($nuance-primary, 75%); border-left-color: tint-color($nuance-primary, 30%); color: tint-color($nuance-primary, 70%); }
      .alert-success  { background-color: shade-color($nuance-success, 75%); border-left-color: tint-color($nuance-success, 30%); color: tint-color($nuance-success, 70%); }
      .alert-warning  { background-color: shade-color($nuance-warning, 75%); border-left-color: tint-color($nuance-warning, 30%); color: tint-color($nuance-warning, 70%); }
      .alert-danger   { background-color: shade-color($nuance-danger, 75%);  border-left-color: tint-color($nuance-danger, 30%);  color: tint-color($nuance-danger, 70%); }
      .alert-info     { background-color: shade-color($nuance-info, 75%);    border-left-color: tint-color($nuance-info, 30%);    color: tint-color($nuance-info, 70%); }
    }

    .nav-tabs {
      border-bottom: $nuance-border-width solid $nuance-border;

      .nav-link {
        font-family: 'Space Mono', monospace;
        font-size: 0.82rem;
        text-transform: uppercase;
        letter-spacing: 0.04em;
        border-radius: 0;
        border: none;
        color: $nuance-muted;

        &.active {
          border-bottom: 3px solid $nuance-primary;
          color: $nuance-fg;
          font-weight: 500;
          background: transparent;
        }

        &:hover:not(.active) {
          color: $nuance-fg;
          border-bottom: 3px solid $nuance-border;
        }
      }
    }

    [data-bs-theme=\"dark\"] .nav-tabs {
      border-color: $nuance-dark-border;

      .nav-link {
        color: $nuance-dark-muted;
        &.active { color: $nuance-dark-fg; }
        &:hover:not(.active) { color: $nuance-dark-fg; border-color: $nuance-dark-border; }
      }
    }

    .bslib-sidebar-layout > .sidebar {
      border-right: $nuance-border-width solid $nuance-border;
      background-color: $nuance-bg;
    }

    [data-bs-theme=\"dark\"] .bslib-sidebar-layout > .sidebar {
      border-color: $nuance-dark-border;
      background-color: $nuance-dark-bg;
    }

    ::-webkit-scrollbar {
      width: 8px;
      height: 8px;
    }
    ::-webkit-scrollbar-track { background: $nuance-bg; }
    ::-webkit-scrollbar-thumb {
      background: $nuance-primary;
      border-radius: 0;
    }

    [data-bs-theme=\"dark\"] {
      ::-webkit-scrollbar-track { background: $nuance-dark-bg; }
      ::-webkit-scrollbar-thumb { background: darken($nuance-primary, 10%); }
    }

    input[type=\"checkbox\"] {
      width: 16px !important;
      height: 16px !important;
      border: $nuance-border-width solid $nuance-border !important;
      border-radius: 3px !important;
      background-color: $nuance-surface !important;
      transition: background-color 0.15s ease, border-color 0.15s ease !important;

      &:checked {
        background-color: $nuance-primary !important;
        border-color: $nuance-primary !important;
      }

      &:focus {
        outline: none;
        box-shadow: 0 0 0 2px rgba(45, 184, 75, 0.5) !important;
      }
    }
  "

  theme <- bslib::bs_add_rules(
    theme = theme,
    rules = c(
      callout_sass,
      nuance_denver_theme_sass
    )
  )
  return(theme)
}
