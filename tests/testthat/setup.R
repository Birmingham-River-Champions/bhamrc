options(bhamrc.dbname = "data.sqlite")

credentials <- system.file(
    "extdata",
    "birminghamriverchampions-db5399f61d80.json",
    package = "bhamrc"
)
if (nzchar(credentials)) {
    googlesheets4::gs4_auth(path = credentials)
}

# Initialize and populate db when package is loaded
turn_gsheets_into_db()
