# Kenya HFA Dashboard - Deployment Guide
# Author: Cavin Otieno

## Prerequisites

1. **R and RStudio** installed on your computer
2. **shinyapps.io account** (oumacavin)
3. **GitHub account** with access to the repository

---

## Option 1: Deploy from RStudio

### Step 1: Install Required Packages

```r
# Install rsconnect package
install.packages("rsconnect")
```

### Step 2: Get Your shinyapps.io Token

1. Go to https://www.shinyapps.io
2. Log in to your account
3. Click **Account** (top right corner)
4. Click **Tokens**
5. Click **Add token**
6. Copy the generated token values

### Step 3: Configure Connection

```r
# Configure your shinyapps.io account
rsconnect::setAccountInfo(
  name = "oumacavin",
  token = "YOUR_TOKEN_HERE",      # Copy from shinyapps.io
  secret = "YOUR_SECRET_HERE"    # Copy from shinyapps.io
)
```

### Step 4: Deploy the App

```r
# Navigate to the project directory
setwd("/path/to/kenya-hfa-dashboard")

# Deploy to shinyapps.io
rsconnect::deployApp(
  appName = "kenya-hfa-dashboard",
  account = "oumacavin"
)
```

---

## Option 2: Clone from GitHub and Deploy

```r
# Install rsconnect if not already installed
install.packages("rsconnect")

# Configure account (Step 2 & 3 above)

# Clone the repository
git::git_clone(
  "https://github.com/OumaCavin/kenya-hfa-dashboard.git",
  destdir = "/path/to/save"
)

# Deploy
setwd("/path/to/save/kenya-hfa-dashboard")
rsconnect::deployApp(
  appName = "kenya-hfa-dashboard",
  account = "oumacavin"
)
```

---

## Option 3: Connect GitHub for Auto-Deploy

This option automatically deploys when you push to GitHub.

### In shinyapps.io:

1. Log into https://www.shinyapps.io
2. Go to **Applications**
3. Click on **kenya-hfa-dashboard**
4. Click **Settings**
5. Scroll to **Deployment**
6. Click **Connect to GitHub**
7. Authorize shinyapps.io to access your GitHub
8. Select: `OumaCavin/kenya-hfa-dashboard`
9. Select branch: `main`
10. Click **Connect**

Now any push to GitHub will automatically deploy!

---

## After Deployment

Your app will be available at:
```
https://oumacavin.shinyapps.io/kenya-hfa-dashboard/
```

---

## Troubleshooting

### Error: "Application name already exists"
```r
# Overwrite the existing app
rsconnect::deployApp(
  appName = "kenya-hfa-dashboard",
  account = "oumacavin",
  forceUpdate = TRUE
)
```

### Error: "Token authentication failed"
- Generate a new token from shinyapps.io
- Make sure token and secret are correctly copied

### Package Installation Errors
```r
# Install all required packages first
install.packages(c(
  "shiny", "bslib", "plotly", "dplyr", "tidyr",
  "DT", "ggplot2", "leaflet", "leaflet.plugins"
))
```

---

## Contact

For questions or issues:
- Email: cavin.otieno012@gmail.com
- GitHub: https://github.com/OumaCavin/kenya-hfa-dashboard