<#
  arxivcti на Windows: запуск и остановка сервисов, интерфейс, расписание сборщика.

  Запуск из папки проекта (D:\R_projects\arxivcti) в PowerShell:
    powershell -ExecutionPolicy Bypass -File inst\windows\arxivcti.ps1 <команда>

  Команды:
    start        Docker Compose (RabbitMQ, ClickHouse, GROBID, Grafana) и пять сервисов
                 обработки в фоне; журналы — в папке logs
    stop         остановить сервисы обработки (контейнеры остаются)
    status       какие сервисы работают, состояние контейнеров
    app          интерфейс аналитика (http://127.0.0.1:3838)
    collect      один запуск сборщика сейчас
    schedule     задача Планировщика заданий: сборщик по будням в 04:30
                 и запуск сервисов при входе в Windows
    unschedule   удалить эти задачи

  Конфигурация — config.yml рядом с папкой проекта (D:\R_projects\config.yml)
  или переменная ARXIVCTI_CONFIG (см. load_config()).
#>
param(
  [Parameter(Position = 0)]
  [ValidateSet("start", "stop", "status", "app", "collect", "schedule", "unschedule")]
  [string]$Command = "status",
  [string]$Project = (Resolve-Path (Join-Path $PSScriptRoot "..\..")).Path,
  [string]$CollectTime = "04:30",
  [switch]$NoDocker
)

$ErrorActionPreference = "Stop"
$Services = @("screening", "text", "extraction", "validation", "mapping")
$Logs = Join-Path $Project "logs"
$TaskCollector = "arxivcti - сборщик"
$TaskServices = "arxivcti - сервисы"

function Find-Rscript {
  $cmd = Get-Command Rscript.exe -ErrorAction SilentlyContinue
  if ($cmd) { return $cmd.Source }
  $key = "HKLM:\SOFTWARE\R-core\R"
  if (Test-Path $key) {
    $rhome = (Get-ItemProperty $key).InstallPath
    $p = Join-Path $rhome "bin\Rscript.exe"
    if (Test-Path $p) { return $p }
  }
  $cand = Get-ChildItem "C:\Program Files\R\R-*\bin\Rscript.exe" -ErrorAction SilentlyContinue |
    Sort-Object FullName -Descending | Select-Object -First 1
  if ($cand) { return $cand.FullName }
  throw "Не найден Rscript.exe: установите R или добавьте его папку bin в PATH."
}

# Процессы R сервисов: Rscript.exe запускает R дочерним процессом, поэтому
# ищутся все процессы, в командной строке которых есть service.R <имя>.
function Get-ServiceProcess([string]$name = "") {
  # Rscript.exe: ... service.R screening; дочерние R.exe и Rterm.exe: --file=...service.R --args screening
  $pattern = if ($name) { "service\.R[`"']?\s+(--args\s+)?$name\b" } else { "service\.R" }
  Get-CimInstance Win32_Process -Filter "Name='Rscript.exe' OR Name='R.exe' OR Name='Rterm.exe'" |
    Where-Object { $_.CommandLine -match $pattern }
}

function Start-Services {
  New-Item -ItemType Directory -Force -Path $Logs | Out-Null
  if (-not $NoDocker) {
    Write-Host "Docker Compose: RabbitMQ, ClickHouse, GROBID, Grafana"
    Push-Location $Project
    try { docker compose up -d } finally { Pop-Location }
    if ($LASTEXITCODE -ne 0) { throw "docker compose up завершился с ошибкой (Docker Desktop запущен?)" }
  }
  $r = Find-Rscript
  foreach ($s in $Services) {
    if (Get-ServiceProcess $s) { Write-Host "  $s уже работает"; continue }
    Start-Process -FilePath $r -ArgumentList @("inst/scripts/service.R", $s) `
      -WorkingDirectory $Project -WindowStyle Hidden `
      -RedirectStandardOutput (Join-Path $Logs "$s.log") `
      -RedirectStandardError (Join-Path $Logs "$s.err.log") | Out-Null
    Write-Host "  $s запущен (журнал logs\$s.err.log)"
  }
}

function Stop-Services {
  $p = Get-ServiceProcess
  if (-not $p) { Write-Host "Сервисы не запущены"; return }
  # сначала дочерние процессы R, затем Rscript.exe
  $p | Sort-Object { if ($_.Name -eq "Rscript.exe") { 1 } else { 0 } } | ForEach-Object {
    Stop-Process -Id $_.ProcessId -Force -ErrorAction SilentlyContinue
  }
  Write-Host ("Остановлено процессов: {0}" -f @($p).Count)
}

function Show-Status {
  foreach ($s in $Services) {
    $state = if (Get-ServiceProcess $s) { "работает" } else { "остановлен" }
    "{0,-12} {1}" -f $s, $state
  }
  if (-not $NoDocker) {
    Push-Location $Project
    try { docker compose ps } catch { Write-Host "Docker недоступен" } finally { Pop-Location }
  }
  foreach ($t in @($TaskCollector, $TaskServices)) {
    $task = Get-ScheduledTask -TaskName $t -ErrorAction SilentlyContinue
    if ($task) {
      $info = $task | Get-ScheduledTaskInfo
      "{0}: {1}, последний запуск {2} (код {3}), следующий {4}" -f $t, $task.State,
        $info.LastRunTime, $info.LastTaskResult, $info.NextRunTime
    }
  }
}

function Register-Tasks {
  New-Item -ItemType Directory -Force -Path $Logs | Out-Null
  $r = Find-Rscript
  $collect = New-ScheduledTaskAction -Execute "cmd.exe" -WorkingDirectory $Project `
    -Argument ("/c `"`"{0}`" inst\scripts\collector.R >> logs\collector.log 2>&1`"" -f $r)
  $days = New-ScheduledTaskTrigger -Weekly -WeeksInterval 1 `
    -DaysOfWeek Monday, Tuesday, Wednesday, Thursday, Friday -At $CollectTime
  $settings = New-ScheduledTaskSettingsSet -StartWhenAvailable -DontStopIfGoingOnBatteries `
    -AllowStartIfOnBatteries -ExecutionTimeLimit (New-TimeSpan -Hours 2)
  Register-ScheduledTask -TaskName $TaskCollector -Action $collect -Trigger $days -Settings $settings `
    -Description "Этап 1: новые публикации arXiv по профилю в очередь отбора (после объявлений arXiv)" `
    -Force | Out-Null
  $self = Join-Path $Project "inst\windows\arxivcti.ps1"
  $start = New-ScheduledTaskAction -Execute "powershell.exe" -WorkingDirectory $Project `
    -Argument ("-NoProfile -ExecutionPolicy Bypass -WindowStyle Hidden -File `"{0}`" start" -f $self)
  $logon = New-ScheduledTaskTrigger -AtLogOn -User "$env:USERDOMAIN\$env:USERNAME"
  $logon.Delay = "PT2M"   # Docker Desktop успевает запуститься
  Register-ScheduledTask -TaskName $TaskServices -Action $start -Trigger $logon -Settings $settings `
    -Description "Сервисы обработки arxivcti при входе в Windows" -Force | Out-Null
  Write-Host "Задачи созданы: «$TaskCollector» (пн–пт $CollectTime), «$TaskServices» (при входе)."
  Write-Host "Компьютер должен быть включён в это время; StartWhenAvailable запустит пропущенный сбор позже."
}

function Unregister-Tasks {
  foreach ($t in @($TaskCollector, $TaskServices)) {
    Unregister-ScheduledTask -TaskName $t -Confirm:$false -ErrorAction SilentlyContinue
  }
  Write-Host "Задачи удалены"
}

switch ($Command) {
  "start"      { Start-Services }
  "stop"       { Stop-Services }
  "status"     { Show-Status }
  "app"        {
    Push-Location $Project
    try { & (Find-Rscript) "inst/scripts/app.R" } finally { Pop-Location }
  }
  "collect"    {
    New-Item -ItemType Directory -Force -Path $Logs | Out-Null
    Push-Location $Project
    try { & (Find-Rscript) "inst/scripts/collector.R" } finally { Pop-Location }
  }
  "schedule"   { Register-Tasks }
  "unschedule" { Unregister-Tasks }
}
