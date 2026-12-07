# ==========================================
# MASTER SHINYLIVE GITHUB DEPLOYMENT SCRIPT
# ==========================================

# 1. Load required libraries
library(shinylive)
library(httpuv)

# 2. Set working directory
setwd("C:/Users/tut09420/Desktop/Shiny_quality/")



if (dir.exists("docs")) {
  unlink("docs", recursive = TRUE)
}

shinylive::export(
  appdir = "app_Traduction", 
  destdir = "docs", 
  wasm_packages = FALSE
)

system("git add .")
system('git commit -m "Initial Shinylive traduction app export"')
system("git push -u origin main")











# 3. Clean up the old export folder
if (dir.exists("docs")) {
  unlink("docs", recursive = TRUE)
  message("Old 'docs' folder cleared.")
}

# 4. Export the app for WebAssembly (bypassing missing Wasm binaries like MASS)
shinylive::export(
  appdir = "app_Interjection", 
  destdir = "docs", 
  wasm_packages = FALSE
)
message("Shinylive export complete!")

# 5. Push updates automatically to GitHub via Git commands
message("Syncing and pushing updates to GitHub...")

# Pull any remote changes first to avoid rejections
system("git pull origin main")

# Stage, commit, and push
system("git add docs/")
system('git commit -m "Update Shinylive app export"')
system("git push origin main")

message("Deployment complete! Check your GitHub Pages link shortly.")