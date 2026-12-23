make_soap_response <- function(xml_body) {
  structure(
    list(
      status_code = 200L,
      content = charToRaw(xml_body)
    ),
    class = "response"
  )
}

test_that("dataItemExplorer handles NULL elements from empty XML tags", {
  soap_xml <- paste0(
    '<?xml version="1.0" encoding="utf-8"?>',
    '<soap:Envelope xmlns:soap="http://www.w3.org/2003/05/soap-envelope" ',
    'xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">',
    '<soap:Body>',
    '<GetPublicationDataWMResponse xmlns="http://www.NationalGrid.com/MIPI/">',
    '<GetPublicationDataWMResult>',
    '<CLSPublicationObjectBE>',
    '<PublicationObjectName>Composite Weather variable - Actual</PublicationObjectName>',
    '<PublicationObjectData>',
    '<CLSPublicationObjectDataBE>',
    '<ApplicableAt>2023-10-01T05:00:00Z</ApplicableAt>',
    '<ApplicableFor>2023-10-01T00:00:00Z</ApplicableFor>',
    '<Value>12.5</Value>',
    '<GeneratedTimeStamp>2023-10-02T05:00:00Z</GeneratedTimeStamp>',
    '<QualityIndicator/>',
    '<Substituted>N</Substituted>',
    '<CreatedDate>2023-10-02T05:00:00Z</CreatedDate>',
    '</CLSPublicationObjectDataBE>',
    '<CLSPublicationObjectDataBE>',
    '<ApplicableAt>2023-10-01T06:00:00Z</ApplicableAt>',
    '<ApplicableFor>2023-10-01T00:00:00Z</ApplicableFor>',
    '<Value></Value>',
    '<GeneratedTimeStamp/>',
    '<QualityIndicator>L</QualityIndicator>',
    '<Substituted>N</Substituted>',
    '<CreatedDate>2023-10-02T05:00:00Z</CreatedDate>',
    '</CLSPublicationObjectDataBE>',
    '</PublicationObjectData>',
    '</CLSPublicationObjectBE>',
    '</GetPublicationDataWMResult>',
    '</GetPublicationDataWMResponse>',
    '</soap:Body>',
    '</soap:Envelope>'
  )

  res <- testthat::with_mocked_bindings(
    POST = function(...) make_soap_response(soap_xml),
    content = function(x, as = "text", ...) rawToChar(x$content),
    .package = "httr",
    dataItemExplorer(
      "Composite Weather variable - Actual",
      fromdate = as.Date("2023-10-01"),
      todate = as.Date("2023-10-01")
    )
  )

  expect_s3_class(res, "data.frame")
  expect_equal(nrow(res), 2L)
  expect_equal(res$Value, c(12.5, NA_real_))
  expect_true(is.na(res$QualityIndicator[1]))
  expect_equal(as.character(res$QualityIndicator[2]), "L")
  expect_true(is.na(res$GeneratedTimeStamp[2]))
  expect_equal(
    as.character(res$PublicationObjectName),
    rep("Composite Weather variable - Actual", 2L)
  )
})

test_that("dataItemExplorer handles xsi:nil attributes and empty PublicationObjectData", {
  soap_xml <- paste0(
    '<?xml version="1.0" encoding="utf-8"?>',
    '<soap:Envelope xmlns:soap="http://www.w3.org/2003/05/soap-envelope" ',
    'xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">',
    '<soap:Body>',
    '<GetPublicationDataWMResponse xmlns="http://www.NationalGrid.com/MIPI/">',
    '<GetPublicationDataWMResult>',
    '<CLSPublicationObjectBE>',
    '<PublicationObjectName>Item A</PublicationObjectName>',
    '<PublicationObjectData>',
    '<CLSPublicationObjectDataBE>',
    '<ApplicableAt>2023-10-01T05:00:00Z</ApplicableAt>',
    '<ApplicableFor>2023-10-01T00:00:00Z</ApplicableFor>',
    '<Value xsi:nil="true"/>',
    '<GeneratedTimeStamp>2023-10-02T05:00:00Z</GeneratedTimeStamp>',
    '<QualityIndicator>L</QualityIndicator>',
    '<Substituted>N</Substituted>',
    '<CreatedDate>2023-10-02T05:00:00Z</CreatedDate>',
    '</CLSPublicationObjectDataBE>',
    '</PublicationObjectData>',
    '</CLSPublicationObjectBE>',
    '<CLSPublicationObjectBE>',
    '<PublicationObjectName>Item B</PublicationObjectName>',
    '<PublicationObjectData/>',
    '</CLSPublicationObjectBE>',
    '</GetPublicationDataWMResult>',
    '</GetPublicationDataWMResponse>',
    '</soap:Body>',
    '</soap:Envelope>'
  )

  res <- testthat::with_mocked_bindings(
    POST = function(...) make_soap_response(soap_xml),
    content = function(x, as = "text", ...) rawToChar(x$content),
    .package = "httr",
    expect_no_warning(
      dataItemExplorer(
        c("Item A", "Item B"),
        fromdate = as.Date("2023-10-01"),
        todate = as.Date("2023-10-01")
      )
    )
  )

  expect_equal(nrow(res), 1L)
  expect_true(is.na(res$Value[1]))
  expect_equal(as.character(res$PublicationObjectName), "Item A")
})

test_that("dataItemExplorer returns empty typed data.frame when all objects have no rows", {
  soap_xml <- paste0(
    '<?xml version="1.0" encoding="utf-8"?>',
    '<soap:Envelope xmlns:soap="http://www.w3.org/2003/05/soap-envelope">',
    '<soap:Body>',
    '<GetPublicationDataWMResponse xmlns="http://www.NationalGrid.com/MIPI/">',
    '<GetPublicationDataWMResult>',
    '<CLSPublicationObjectBE>',
    '<PublicationObjectName>Item B</PublicationObjectName>',
    '<PublicationObjectData/>',
    '</CLSPublicationObjectBE>',
    '</GetPublicationDataWMResult>',
    '</GetPublicationDataWMResponse>',
    '</soap:Body>',
    '</soap:Envelope>'
  )

  res <- testthat::with_mocked_bindings(
    POST = function(...) make_soap_response(soap_xml),
    content = function(x, as = "text", ...) rawToChar(x$content),
    .package = "httr",
    dataItemExplorer(
      "Item B",
      fromdate = as.Date("2023-10-01"),
      todate = as.Date("2023-10-01")
    )
  )

  expect_s3_class(res, "data.frame")
  expect_equal(nrow(res), 0L)
  expect_named(
    res,
    c(
      "ApplicableAt",
      "ApplicableFor",
      "Value",
      "GeneratedTimeStamp",
      "QualityIndicator",
      "Substituted",
      "CreatedDate",
      "PublicationObjectName"
    )
  )
})

test_that("dataItemExplorer batch mode combines empty and NULL-containing batches", {
  soap_nonempty <- paste0(
    '<?xml version="1.0" encoding="utf-8"?>',
    '<soap:Envelope xmlns:soap="http://www.w3.org/2003/05/soap-envelope">',
    '<soap:Body>',
    '<GetPublicationDataWMResponse xmlns="http://www.NationalGrid.com/MIPI/">',
    '<GetPublicationDataWMResult>',
    '<CLSPublicationObjectBE>',
    '<PublicationObjectName>Item A</PublicationObjectName>',
    '<PublicationObjectData>',
    '<CLSPublicationObjectDataBE>',
    '<ApplicableAt>2023-10-01T05:00:00Z</ApplicableAt>',
    '<ApplicableFor>2023-10-01T00:00:00Z</ApplicableFor>',
    '<Value>10.0</Value>',
    '<GeneratedTimeStamp>2023-10-02T05:00:00Z</GeneratedTimeStamp>',
    '<QualityIndicator/>',
    '<Substituted>N</Substituted>',
    '<CreatedDate>2023-10-02T05:00:00Z</CreatedDate>',
    '</CLSPublicationObjectDataBE>',
    '</PublicationObjectData>',
    '</CLSPublicationObjectBE>',
    '</GetPublicationDataWMResult>',
    '</GetPublicationDataWMResponse>',
    '</soap:Body>',
    '</soap:Envelope>'
  )
  soap_empty <- paste0(
    '<?xml version="1.0" encoding="utf-8"?>',
    '<soap:Envelope xmlns:soap="http://www.w3.org/2003/05/soap-envelope">',
    '<soap:Body>',
    '<GetPublicationDataWMResponse xmlns="http://www.NationalGrid.com/MIPI/">',
    '<GetPublicationDataWMResult>',
    '<CLSPublicationObjectBE>',
    '<PublicationObjectName>Item A</PublicationObjectName>',
    '<PublicationObjectData/>',
    '</CLSPublicationObjectBE>',
    '</GetPublicationDataWMResult>',
    '</GetPublicationDataWMResponse>',
    '</soap:Body>',
    '</soap:Envelope>'
  )

  call_idx <- 0L
  res <- testthat::with_mocked_bindings(
    POST = function(...) {
      call_idx <<- call_idx + 1L
      make_soap_response(if (call_idx == 1L) soap_nonempty else soap_empty)
    },
    content = function(x, as = "text", ...) rawToChar(x$content),
    .package = "httr",
    dataItemExplorer(
      "Item A",
      fromdate = as.Date("2023-10-01"),
      todate = as.Date("2023-10-02"),
      batchsize = 1
    )
  )

  expect_equal(nrow(res), 1L)
  expect_equal(res$Value, 10.0)
  expect_true(is.na(res$QualityIndicator[1]))
})

