#!/bin/sh
# Run on the server after pushing to GitHub: pulls both branches and rebuilds.
# Layout: /opt/gmicp/prod (master) and /opt/gmicp/staging (staging)
set -e
git -C /opt/gmicp/prod pull --ff-only
git -C /opt/gmicp/staging pull --ff-only
cd /opt/gmicp/prod/server
sudo docker compose up -d --build
