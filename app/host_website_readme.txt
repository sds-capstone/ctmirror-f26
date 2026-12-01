Host website instructions.

1. Create a file "app/census_key.R" that contains: `census_key <- "### your key"` (this file is in gitignore)
2. Configure your shiny.io account
3. Make sure you have the package rsconnect installed
4. Deploy app in console: rsconnect::deployApp(appName = "ctmirror", appDir = "app")
    Note: If this is a first time deployment you might need to specify your account information
    Note: Deployment can take a few minutes