$ErrorActionPreference = "Stop"

$source = Get-Content -Raw -Path (Join-Path $PSScriptRoot "..\joint_conveyor.lsp")

function Assert-Contains {
  param(
    [string] $Pattern,
    [string] $Message
  )

  if ($source -notmatch $Pattern) {
    throw $Message
  }
}

Assert-Contains "\(defun jc:centerline-xdata-p" "Missing CENTERLINE xdata detector."
Assert-Contains "\(defun jc:join-centerline-entities" "Missing selected CENTERLINE joining workflow."
Assert-Contains "\(defun jc:line-intersection" "Missing non-parallel centerline extension intersection."
Assert-Contains "\(defun jc:centerline-join-option" "Missing centerline join option based on extension geometry."
Assert-Contains "\(0 \. `"LINE,LWPOLYLINE`"\)" "WW should allow selecting LINE and LWPOLYLINE objects."
Assert-Contains "\(jc:add-centerline-xdata" "Joined CENTERLINE result should preserve xdata."

Write-Host "joint_conveyor centerline checks passed."
