create_template <- function(eye_side = "OD", clip, scale_image = 1, inverted = FALSE, show_controls = FALSE) {
  h <- 400 * scale_image
  w <- 400 * scale_image
  center_x <- w / 2
  center_y <- h / 2

  svg <- xml2::xml_new_root(
    "svg",
    xmlns = "http://www.w3.org/2000/svg",
    width = w,
    height = h,
    viewBox = glue::glue("0 0 {w} {h}")
  )

  style <- xml2::xml_add_child(svg, "style")

  xml2::xml_set_text(style, ".grid { fill:none; stroke:black; stroke-width:1 } .border { fill:none; stroke:black; stroke-width:2 } .vessel { fill:none; stroke:#f20d0d; stroke-width:3 } .invert-button { cursor:pointer }")
  transform_attributes <- ifelse(eye_side == "OS",
    glue::glue("translate({w},0) scale(-{scale_image} {scale_image})"),
    glue::glue("scale({scale_image} {scale_image})")
  )

  ora_path <- ora_outline(n = 30, depth = 4)

  defs <- xml2::xml_add_child(svg, "defs")
  clip_def <- xml2::xml_add_child(defs, "clipPath", id = "oraClip")

  transform_clip <- ifelse(eye_side == "OS",
    glue::glue("translate(400,0) scale(-1 1)"),
    glue::glue("scale(1 1)")
  )
  xml2::xml_add_child(
    clip_def,
    "path",
    d = ora_path,
    transform = transform_clip
  )

  xml2::xml_add_child(svg,
    "rect",
    width = "100%",
    height = "100%",
    fill = "white"
  )

  if (show_controls) {
    control <- xml2::xml_add_child(
      svg,
      "g",
      id = "invert-control",
      class = "invert-button",
      onclick = "if (window.Shiny) Shiny.setInputValue('toggle_inverted', Math.random(), {priority: 'event'})"
    )

    xml2::xml_add_child(
      control,
      "rect",
      x = 12,
      y = 12,
      width = 92,
      height = 28,
      rx = 6,
      ry = 6,
      fill = "#f4f4f4",
      stroke = "black",
      `stroke-width` = "1"
    )

    xml2::xml_add_child(
      control,
      "text",
      "180\u00b0 drehen",
      x = 58,
      y = 31,
      fill = "black",
      `font-family` = "sans-serif",
      `font-size` = "12",
      `text-anchor` = "middle"
    )
  }

  if (isTRUE(inverted)) {
    xml2::xml_add_child(
      svg,
      "text",
      "invertiert",
      x = w - 14,
      y = 30,
      fill = "black",
      `font-family` = "sans-serif",
      `font-size` = "18",
      `font-weight` = "bold",
      `text-anchor` = "end"
    )
  }

  canvas_transform <- if (isTRUE(inverted)) {
    glue::glue("rotate(180 {center_x} {center_y})")
  } else {
    NULL
  }

  canvas <- xml2::xml_add_child(svg, "g", id = "fundus-canvas", transform = canvas_transform)

  fundus <- xml2::xml_add_child(canvas, "g", id = "fundus", transform = transform_attributes)


  xml2::xml_add_child(
    fundus,
    "path",
    id = "ora",
    d = ora_path,
    fill = "rgb(229,138,133)",
    stroke = "rgb(166,89,89)",
    `stroke-width` = "3"
  )

  xml2::xml_add_child(
    fundus,
    "circle",
    id = "border",
    cx = "200",
    cy = "200",
    r = "190",
    class = "border"
  )

  xml2::xml_add_child(
    fundus,
    "circle",
    id = "equator",
    cx = "200",
    cy = "200",
    r = "95",
    class = "grid",
    `stroke-dasharray` = "4,2"
  )

  xml2::xml_add_child(
    fundus,
    "circle",
    id = "ora-ring",
    cx = "200",
    cy = "200",
    r = "142",
    class = "grid",
    `stroke-dasharray` = "2,2"
  )

  meridians <- list(
    c(254.6, 168.5, 364.5, 105),
    c(231.5, 145.4, 295, 35.5),
    c(200, 137, 200, 10),
    c(168.5, 145.4, 105, 35.5),
    c(145.4, 168.5, 35.5, 105),
    c(137, 200, 10, 200),
    c(145.4, 231.5, 35.5, 295),
    c(168.5, 254.6, 105, 364.5),
    c(200, 263, 200, 390),
    c(231.5, 254.6, 295, 364.5),
    c(254.6, 231.5, 364.5, 295),
    c(263, 200, 390, 200)
  )

  g_mer <- xml2::xml_add_child(fundus, "g", id = "meridians", class = "grid")

  for (m in meridians) {
    d <- sprintf(
      "M%s,%sL%s,%s",
      m[1], m[2], m[3], m[4]
    )

    xml2::xml_add_child(g_mer, "path", d = d)
  }

  xml2::xml_add_child(
    fundus,
    "circle",
    id = "papilla",
    cx = "245",
    cy = "195",
    r = "9",
    fill = "#fff2cc",
    stroke = "black"
  )

  macula <- xml2::xml_add_child(
    fundus,
    "g",
    id = "macula",
    transform = "translate(111.75 62.64) scale(0.65)"
  )

  xml2::xml_add_child(
    macula,
    "circle",
    cx = "140",
    cy = "200",
    r = "10",
    fill = "#c48763"
  )

  clip_url <- ifelse(clip, "url(#oraClip)", "")

  lesions <- xml2::xml_add_child(canvas,
    "g",
    id = "lesions",
    transform = glue::glue("scale({scale_image} {scale_image})"),
    `clip-path` = clip_url
  )

  xml2::xml_add_child(lesions,
                      "g",
                      id = "detachments",
                      opacity = 0.5
                      )

  xml2::xml_add_child(lesions, "g", id = "bullous")

  vessels <- xml2::xml_add_child(
    fundus,
    "g",
    id = "vessels",
    class = "vessel"
  )

  xml2::xml_add_child(vessels, "path", d = "m 243.456,190.807 c 0,-15.69 -2.90439,-28.11473 -21.7615,-35.86911 -8.603,-0.615 -13.09989,-4.67139 -21.80289,-4.67139 -8.491,0 -22.65354,-0.50484 -30.98454,-2.69384 -0.563,-0.148 -23.74603,2.01954 -23.26003,1.43954")
  xml2::xml_add_child(vessels, "path", d = "m 245.031,191.115 c 0,-6.237 7.65007,-18.44785 10.53007,-24.42785 10.91727,-13.24988 14.66797,-9.84204 36.69793,-11.77915 3.582,0.5 8.424,0.604 11.787,1.714")
  xml2::xml_add_child(vessels, "path", d = "m 245.178,194.673 c 0,9.512 2.01727,28.48496 -3.71873,36.55796 -3.877,5.456 -11.33058,9.64469 -17.23958,11.54169 -15.103,4.847 -30.86315,2.99731 -46.73815,1.66031 -7.43,-0.625 -33.99815,-9.40554 -41.75615,-9.44054")
  xml2::xml_add_child(vessels, "path", d = "m 246.458,195.801 c 0,10.419 -0.843,25.55 3.799,35.237 6.548,13.662 19.226,20.62 33.83,21.868 4.086,0.35 9.002,0.873 12.904,-0.765 2.767,-1.162 4.397,-3.348 6.824,-5.056")

  svg
}
