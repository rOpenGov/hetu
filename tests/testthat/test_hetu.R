context("Hetu (personal identification number in Finland)")

test_that("hetu() works correctly", {
  expect_error(hetu("010101-0101", extract = ""))
  expect_error(hetu("010101-0101", extract = "", allow.temp = TRUE))
  expect_equal(hetu(c("010101-0101", "111111-111C"), extract = "sex"),
               c("Female", "Male"))
  expect_true(typeof(hetu(c("010101-0101", "111111-111C"), extract = NULL)) ==
                "list")
  #convert to character vector, check general format
  #this is intentionally wrong, no infix operator error
  expect_equal(hetu(010101-0101), NA)
  expect_true(is.na(hetu("010101-900R", extract = "sex")))
  expect_equal(hetu(c("111111-111C"), extract = "sex"), "Male")
  expect_equal(as.character(hetu("010101-0101")$hetu), "010101-0101")
  expect_equal(as.character(hetu(c("010101-0101"))$sex), "Female")
  expect_equal(hetu("010101-0101")$p.num, "010")
  expect_equal(as.character(hetu("010101-0101")$ctrl.char), "1")
  expect_equal(as.character(hetu("010101-0101")$date), "1901-01-01")
  expect_equal(hetu("010101-0101")$day, 1)
  expect_equal(hetu("010101-0101")$month, 1)
  expect_equal(hetu("010101-0101")$year, 1901)
  expect_false(hetu("320101-010A")$valid.pin) # check day
  expect_false(hetu("011301-010P")$valid.pin) # check month
  expect_false(suppressWarnings(hetu("0101-1-0101")$valid.pin)) # check year
  expect_false(hetu("010101G0101")$valid.pin) # check century marker
  expect_true(is.na(hetu("290201-010A")$date)) #Check if date exists
  expect_equal(as.character(hetu("010199+010A")$century), "+")
  expect_equal(as.character(hetu("010101-0101")$century), "-")
  expect_equal(as.character(hetu("010101A0101")$century), "A")
  #Checksum character validity (allowed characters)
  expect_false(hetu("010101-000G")$valid.pin)
  #Checksum character validity (correct character)
  expect_false(hetu("010101-0102")$valid.pin)
  expect_false(hetu("010101-000P", allow.temp = TRUE)$valid.pin)
  expect_false(hetu("010101-001R", allow.temp = TRUE)$valid.pin)
  expect_true(is.na(hetu("010101A900R")))
  expect_true(is.data.frame(hetu("010101A900R", allow.temp = TRUE)))
  #Test for 0 length vectors
  expect_true(is.na(hetu(c("010101A900R", "010101A900R"))))
  expect_false(hetu("010101-01013")$valid.pin)
  expect_true(!is.null(hetu("010101-0101", diagnostic = TRUE)))
  # New personal identity codes
  # from Koulutusymparisto_Hetun_uusia_valimerkkeja.xlsx
  new_codes <- c("010594Y9032",
                 "010594Y9021",
                 "020594X903P",
                 "020594X902N",
                 "030594W903B",
                 "030694W9024",
                 "040594V9030",
                 "040594V902Y",
                 "050594U903M",
                 "050594U902L",
                 "010516B903X",
                 "010516B902W",
                 "020516C903K",
                 "020516C902J",
                 "030516D9037",
                 "030516D9026",
                 "010501E9032",
                 "020502E902X",
                 "020503F9037",
                 "020504A902E",
                 "020504B904H")
  expect_true(all(hetu(new_codes, allow.temp = TRUE, extract = "valid.pin")))
})

test_that("pin_ctrl() works correctly", {
  expect_true(all(pin_ctrl(c("010101-0101", "111111-111C"))))
  expect_false(pin_ctrl("010101-010A"))
  expect_true(pin_ctrl("010101A900R", allow.temp = TRUE))
  expect_true(is.na(pin_ctrl("010101A900R", allow.temp = FALSE)))
})

test_that("bid_ctrl() works correctly", {
  expect_false(bid_ctrl("0737546-1"))
  expect_true(all(bid_ctrl(c("0737546-2", "1572860-0"))))
  expect_warning(bid_ctrl("0737546+A"))
  expect_false(bid_ctrl("3000001-1"))
  #this is intentionally wrong, no infix operator error
  expect_warning(bid_ctrl(0737546-1))
})

test_that("pin_to_date() works correctly and produces deprecation warning", {
  expect_warning(all((pin_to_date(c("010101-0101", "111111-111C")) ==
                        c("1901-01-01", "1911-11-11"))))
  expect_warning(all((pin_to_date(c("010101A0101", "111111A111C")) ==
                        c("2001-01-01", "2011-11-11"))))
})

test_that("pin_date() works correctly", {
  expect_true(all((pin_date(c("010101-0101", "111111-111C")) ==
                     c("1901-01-01", "1911-11-11"))))
  expect_true(all((pin_date(c("010101A0101", "111111A111C")) ==
                     c("2001-01-01", "2011-11-11"))))
})

test_that("pin_age() works correctly", {
  expect_true(pin_age("010101-0101", date = Sys.Date()) > 100)
  expect_true(all(pin_age(c("010101-0101", "111111-111C"),
                          date = Sys.Date()) > 100))
  expect_equal(pin_age(c("010101-0101", "111111-111C"),
                       date = c("2000-01-01", "2010-01-01")), c(99, 98))
  expect_error(pin_age(c("010101-0101"), date = c("2000-01-01", "2010-01-01")))
  expect_warning(pin_age("101010-101B", date = "1901-01-01"))
})

test_that("pin_sex() works correctly", {
  expect_equal(pin_sex("010101-0101"), "Female")
  expect_false(is.na(pin_sex("010101-0101")))
})

test_that("rpin() works correctly", {
  expect_equal(length(rpin(10)), 10)
  expect_equal(length(rpin(10, p.temp = 0.1)), 10)
  expect_equal(length(rpin(3,
                           start.date = "1895-01-01",
                           end.date = "1899-01-01")), 3)
})

test_that("rbid() works correctly", {
  expect_equal(length(rbid(3)), 3)
})

test_that("hetu_diagnostic works correctly", {
  expect_silent(hetu_diagnostic("010101-0101"))
  expect_error(hetu_diagnostic("010101-0101",
                               extract = "incorrect_diagnostic"))
  expect_false(hetu_diagnostic("010101-0102",
                               extract = "correct.ctrl.char")$correct.ctrl.char)
})

test_that("hetu_control_char works correctly", {
  expect_visible(hetu_control_char("010101-010", with.century = TRUE))
  expect_visible(hetu_control_char("010101010", with.century = FALSE))
  expect_visible(hetu_control_char(c("010101-010", "111111-111")))
  expect_error(hetu_control_char("010101-0101", with.century = TRUE))
  expect_error(hetu_control_char("010101Q010", with.century = TRUE))
  expect_error(hetu_control_char("0101010101", with.century = FALSE))
})

test_that("extracted values stay aligned with the input vector", {
  pins <- c("010101-0101", "010101-900R", "131052-308T")
  expect_equal(pin_ctrl(pins), c(TRUE, NA, TRUE))
  expect_equal(pin_ctrl(pins, allow.temp = TRUE), c(TRUE, TRUE, TRUE))
  expect_equal(pin_date(pins), as.Date(c("1901-01-01", NA, "1952-10-13")))
  expect_equal(hetu(pins, extract = "sex"), c("Female", NA, "Female"))
  unreadable <- c("010101-0101", "foo", "131052-308T", NA)
  expect_length(suppressWarnings(pin_ctrl(unreadable)), 4)
  expect_equal(suppressWarnings(pin_ctrl(unreadable))[c(1, 3)], c(TRUE, TRUE))
})

test_that("pin_age() keeps ages aligned with PINs and dates", {
  # One date per person, with an invalid PIN first
  pins <- c("320101-0101", "010101-0101", "111111-111C")
  dates <- as.Date(c("2000-01-01", "1990-01-01", "2010-01-01"))
  expect_equal(suppressMessages(pin_age(pins, date = dates)), c(NA, 89L, 98L))
  # A temporary PIN in the middle of the vector
  pins <- c("320101-0101", "131052-308T", "010199-9001", "111111-111C")
  expect_equal(suppressMessages(pin_age(pins, date = "2020-01-01")),
               c(NA, 67L, NA, 108L))
  expect_equal(suppressMessages(pin_age(pins, date = "2020-01-01",
                                        allow.temp = TRUE)),
               c(NA, 67L, 21L, 108L))
  expect_equal(suppressMessages(pin_age("010101-900R", date = "2020-01-01",
                                        allow.temp = TRUE)), 119L)
  expect_equal(suppressMessages(pin_age("010101-900R", date = "2020-01-01")),
               NA_integer_)
})

test_that("rpin() respects a one-day date range", {
  x <- rpin(5, start.date = "2000-06-15", end.date = "2000-06-15")
  expect_true(all(pin_date(x) == as.Date("2000-06-15")))
  y <- rpin(20, start.date = "2010-01-01", end.date = "2010-01-03")
  expect_true(all(pin_date(y) >= as.Date("2010-01-01") &
                    pin_date(y) <= as.Date("2010-01-03")))
})

test_that("bid_ctrl() handles missing and non-numeric Business IDs", {
  expect_equal(bid_ctrl(c("0737546-2", NA)), c(TRUE, NA))
  expect_warning(res <- bid_ctrl("A737546-2"))
  expect_false(res)
  # remainder 10 gives the valid check digit 1
  expect_true(bid_ctrl("4237376-1"))
})

test_that("rbid() also generates Business IDs with check digit 1", {
  set.seed(1)
  x <- rbid(2000)
  expect_true(all(bid_ctrl(x)))
  expect_true(any(substr(x, 9, 9) == "1"))
})
