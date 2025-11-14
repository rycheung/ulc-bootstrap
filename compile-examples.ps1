# Compile all .ulc files in the examples directory
# Usage: .\compile-examples.ps1

Write-Host "Starting compilation of examples..." -ForegroundColor Green

# Get all .ulc files from examples/sources directory
$sourceDir = "examples\sources"
$outputDir = "examples"

$ulcFiles = Get-ChildItem -Path $sourceDir -Filter "*.ulc"

if ($ulcFiles.Count -eq 0) {
    Write-Host "Error: No .ulc files found in $sourceDir directory" -ForegroundColor Red
    exit 1
}

Write-Host "Found $($ulcFiles.Count) files to compile" -ForegroundColor Cyan

$successCount = 0
$failCount = 0

foreach ($file in $ulcFiles) {
    $baseName = $file.BaseName
    $inputPath = "$sourceDir\$($file.Name)"
    $outputPath = "$outputDir\$baseName.sexpr"
    
    Write-Host "`nCompiling: $($file.Name)..." -ForegroundColor Yellow
    
    # Run compilation command using compiler0-exe
    $command = "stack run compiler0-exe -- $inputPath -o $outputPath"
    
    try {
        Invoke-Expression $command
        
        if ($LASTEXITCODE -eq 0) {
            Write-Host "✓ Success: $($file.Name) -> $baseName.sexpr" -ForegroundColor Green
            $successCount++
        } else {
            Write-Host "✗ Failed: $($file.Name) (exit code: $LASTEXITCODE)" -ForegroundColor Red
            $failCount++
        }
    } catch {
        Write-Host "✗ Error: $($file.Name) - $($_.Exception.Message)" -ForegroundColor Red
        $failCount++
    }
}

Write-Host "`n================================" -ForegroundColor Cyan
Write-Host "Compilation complete!" -ForegroundColor Green
Write-Host "Success: $successCount" -ForegroundColor Green
Write-Host "Failed: $failCount" -ForegroundColor Red
Write-Host "================================" -ForegroundColor Cyan

if ($failCount -gt 0) {
    exit 1
}

