if (Test-Path doc) {
    Remove-Item doc -Recurse
}

Get-ChildItem -Filter compiled -Directory -Recurse | Remove-Item -Recurse
Get-ChildItem -Filter *.exe -File -Recurse | Remove-Item
Get-ChildItem -Filter *.zip -File -Recurse | Remove-Item
Get-ChildItem -Filter *.zip.CHECKSUM -File -Recurse | Remove-Item
