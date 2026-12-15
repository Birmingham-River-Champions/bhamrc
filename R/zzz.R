.onLoad <- function(libname, pkgname) {
    options(bhamrc.dbname = "data.sqlite")
}

setup_google_sheets_auth <- function() {
    path <- system.file(
        "extdata",
        "birminghamriverchampions-0baea860f08f.json",
        package = "bhamrc"
    )

    if (nzchar(path) && file.exists(path)) {
        googlesheets4::gs4_auth(path = path)
    } else {
        warning(
            "Google service-account credentials not found in 'inst/extdata/'; ",
            "falling back to default googlesheets4 authentication."
        )
        googlesheets4::gs4_auth()
    }
}
