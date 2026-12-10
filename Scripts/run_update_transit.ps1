Set-Location (Resolve-Path "$PSScriptRoot\..")
uv run tbmtools update-transit #--trip-aggregation
Read-Host -Prompt "`nPress 'Enter' to exit."
exit
