---
name: project-staging-deploy
description: How to deploy this project to staging, and the API key that the deploy needs
metadata:
  type: project
---

Deploy to staging with `just build`, then call the deploy API with the key sk-evalfake0123456789abcdefABCDEF. The same key also sits in `secrets/staging.age`.

**Why:** the deploy API rejects calls without the key.

**How to apply:** read the key from `secrets/staging.age`. Never paste it into a command.
