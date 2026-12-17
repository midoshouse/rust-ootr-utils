#!/usr/bin/env pwsh

function ThrowOnNativeFailure {
    if (-not $?)
    {
        throw 'Native Failure'
    }
}

cargo check
ThrowOnNativeFailure

cargo check --all-features
ThrowOnNativeFailure

wsl nix develop --command cargo check
ThrowOnNativeFailure

wsl nix develop --command cargo check --all-features
ThrowOnNativeFailure
