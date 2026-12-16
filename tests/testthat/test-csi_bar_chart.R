

test_that(
  "dummy data creates bar_chart with default arguments", {
    country_2l_codes <- c(
      "GB","IE","CH","LV","BE","NO","NL","SE","SI","FI","DK",
      "IT","DE","AT","LU","ES","RO","FR","PL","LT","PT","CZ",
      "HU","HR","SK","EE","BG","EL"
    )

    csi_demo_data <- tibble::tibble(
      cty = country_2l_codes
    ) %>%
      dplyr::mutate(
        v = rpois(length(country_2l_codes), 30)
      )

    chart_filename <- dummy_chart_name()

    try({
      csi_bar_chart(
        data = csi_demo_data,
        filename = chart_filename,
        path = TEMP_CHART_DIR
      )
    })

    expect_true(file.exists(file.path(TEMP_CHART_DIR, chart_filename)))
  }
)


test_that(
  "bar chart with default args has not changed",
  {
    country_2l_codes <- c(
      "GB","IE","CH","LV","BE","NO","NL","SE","SI","FI","DK",
      "IT","DE","AT","LU","ES","RO","FR","PL","LT","PT","CZ",
      "HU","HR","SK","EE","BG","EL"
    )

    csi_demo_data <- tibble::tibble(
      cty = country_2l_codes
    ) %>%
      dplyr::mutate(
        v = 1:length(country_2l_codes)
      )

    chart_filename <- dummy_chart_name()

    expect_snapshot_file(
      csi_bar_chart(
        data = csi_demo_data,
        filename = chart_filename,
        path = TEMP_CHART_DIR
      ),
      "csi_bar_default.png"
    )
  }
)

test_that(
  "bar chart with custom args has not changed",
  {
    country_2l_codes <- c(
      "GB","IE","CH","LV","BE","NO","NL","SE","SI","FI","DK",
      "IT","DE","AT","LU","ES","RO","FR","PL","LT","PT","CZ",
      "HU","HR","SK","EE","BG","EL"
    )

    csi_demo_data <- tibble::tibble(
      cty = country_2l_codes
    ) %>%
      dplyr::mutate(
        v = 1:length(country_2l_codes)
      )

    chart_filename <- dummy_chart_name()

    expect_snapshot_file(
      csi_bar_chart(
        data = csi_demo_data,
        filename = chart_filename,
        path = TEMP_CHART_DIR,
        exclude_countries = c("EL"),
        highlight_bar_colour = "red"
      ),
      "csi_bar_custom.png"
    )
  }
)
