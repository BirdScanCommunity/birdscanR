test_that("a protocol that was filtered out can start with a long blind time", {
  t0 = as.POSIXct("2024-09-24 00:00:00", tz = "UTC")
  visibilityData = data.frame(
    visibilityLogID = 1:3,
    protocolID = c(1, 2, 2),
    blind_from_targetTZ = t0 + c(0, 3600, 5000),
    blind_to_targetTZ = t0 + c(300, 4000, 5100)
  )
  # Protocol 2 (blind for 400 s at its start) is not in protocolData
  protocolData = data.frame(protocolID = 1, blockTime = 90)

  blindTimes = mergeVisibilityAndManualBlindTimes(visibilityData, protocolData = protocolData)
  expect_equal(as.numeric(blindTimes$start_targetTZ - t0, units = "secs"), c(0, 90, 3600, 3660, 5000))
  expect_equal(as.numeric(blindTimes$stop_targetTZ - t0, units = "secs"), c(90, 300, 3660, 4000, 5100))
  expect_identical(
    as.character(blindTimes$type),
    c("protocolChange", "visibility", "protocolChange", "visibility", "visibility")
  )
})

test_that("a first blind time up to 5 s longer than the block time is not split", {
  t0 = as.POSIXct("2024-09-24 00:00:00", tz = "UTC")
  visibilityData = data.frame(
    visibilityLogID = 1:2, protocolID = 1:2,
    blind_from_targetTZ = t0 + c(0, 3600), blind_to_targetTZ = t0 + c(65, 3666)
  )
  protocolData = data.frame(protocolID = 1:2, blockTime = 60)
  blindTimes = mergeVisibilityAndManualBlindTimes(visibilityData, protocolData = protocolData)
  expect_equal(as.numeric(blindTimes$stop_targetTZ - t0, units = "secs"), c(65, 3660, 3666))
})
