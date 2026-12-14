"""Optics layer: from the biological signal to counts. In order: spectral bleed (a mixing matrix over
channels), an anisotropic Gaussian PSF, attenuation with depth, bleaching over frames, background,
Poisson photon noise and Gaussian read noise. Drift is drawn here too (the whole field moves with it);
it is applied where objects are painted.

`snr` is the detectability rule behind the key's per-cell `detectable` flag: the cell's true signal in a
channel (before bleed, after attenuation and bleaching) against the noise of its own pixels, so the
scorer never has to decide afterwards which cells an arm could have seen.
"""
from __future__ import annotations

import numpy as np
from scipy import ndimage as ndi


def value_noise(shape, sigma, rng) -> np.ndarray:
    """Smooth zero-mean, unit-sd texture."""
    n = ndi.gaussian_filter(rng.standard_normal(shape).astype(np.float32), sigma)
    return n / (n.std() + 1e-9)


def drift_path(n_frames: int, step_um: float, rng, z_fraction: float = 0.25) -> np.ndarray:
    """(T, 3) cumulative offset in µm (z, y, x), zero at frame 0."""
    steps = rng.standard_normal((n_frames, 3)) * [step_um * z_fraction, step_um, step_um]
    steps[0] = 0
    return np.cumsum(steps, axis=0)


def bleach_factors(n_frames: int, rates: list[float]) -> np.ndarray:
    """(T, C) intensity multiplier, exp(-rate · t) per channel."""
    t = np.arange(n_frames)[:, None]
    return np.exp(-t * np.asarray(rates, float)[None, :])


def bleed_matrix(channels: list[str], bleed: dict | list) -> np.ndarray:
    """out_c = Σ_k B[c, k] · in_k. `bleed` is one {from, to, fraction} or a list of them."""
    B = np.eye(len(channels), dtype=np.float32)
    for b in ([bleed] if isinstance(bleed, dict) else bleed or []):
        B[channels.index(b["to"]), channels.index(b["from"])] = b["fraction"]
    return B


def depth_attenuation(n_z: int, vz_um: float, decay_um: float) -> np.ndarray:
    return np.exp(-(np.arange(n_z) * vz_um) / decay_um)[:, None, None].astype(np.float32)


def to_counts(ideal: np.ndarray, B: np.ndarray, psf_sigma_vox, atten: np.ndarray, bleach_t: np.ndarray,
              photons: float, background: float, offset: float, read_noise: float, rng) -> np.ndarray:
    """One frame: ideal (C, Z, Y, X) biological signal → uint16 counts."""
    mixed = np.einsum("ck,k...->c...", B, ideal)
    out = np.empty(ideal.shape, np.uint16)
    for c in range(ideal.shape[0]):
        sig = ndi.gaussian_filter(mixed[c], psf_sigma_vox) * atten * bleach_t[c] + background
        counts = rng.poisson(sig * photons) + rng.normal(offset, read_noise, sig.shape)
        out[c] = np.clip(counts, 0, 65535).astype(np.uint16)
    return out


def snr(mean_signal: np.ndarray, photons: float, background: float, read_noise: float) -> np.ndarray:
    """Mean signal above background (in photons) over the sd of one pixel's counts."""
    s = photons * np.asarray(mean_signal, float)
    return s / np.sqrt(photons * (np.asarray(mean_signal, float) + background) + read_noise ** 2)
