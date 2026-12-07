function Get-Fib([int]$n) {
    if ($n -le 1) { return $n }
    return (Get-Fib ($n - 1)) + (Get-Fib ($n - 2))
}

for ($i = 0; $i -le 10; $i++) {
    Write-Output "fib($i) = $(Get-Fib $i)"
}
