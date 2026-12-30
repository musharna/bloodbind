have_blood <- !inherits(try(blood_path(), silent = TRUE), "try-error")
if (!have_blood && nzchar(Sys.getenv("BLOODBIND_REQUIRE_BLOOD"))) stop("Blood is required here but was not found")
if (have_blood) blood_source(file = test_path("fixture.blood"), env = environment())
skip_without_blood <- function() skip_if_not(have_blood, "Blood is not installed")
