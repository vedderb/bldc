# Public Battery Dataset Attribution

The compact CSV fixtures in this directory are derived from open-access cylindrical Li-ion datasets collected by Dr. Phillip Kollmeyer and colleagues and published under the [Creative Commons Attribution 4.0 International (CC BY 4.0)](https://creativecommons.org/licenses/by/4.0/) license:

- **LG 18650HG2 Li-ion Battery Data** (`lg_hg2_c20.csv`, `lg_hg2_rests.csv`, `lg_hg2_drive.csv`):
  McMaster University, DOI [10.17632/cp3473x7xv.3](https://doi.org/10.17632/cp3473x7xv.3) (25°C `549_C20DisCh`, `549_HPPC`, `551_US06`, and `551_LA92` logs; pinned commit `486d31407fff83f831ac65dc01cba1949a94172c`).
- **Panasonic 18650PF Li-ion Battery Data** (`pan_18650pf_c20.csv`, `pan_18650pf_rests.csv`, `pan_18650pf_drive.csv`, `pan_18650pf_fade.csv`):
  University of Wisconsin–Madison, DOI [10.17632/wykht8y7tg.1](https://doi.org/10.17632/wykht8y7tg.1) (25°C `C20_25dC`, `5Pulse_HPPC`, `US06`, start-of-tests `3349_Dis1C_1`, and end-of-tests `4020_Dis1C_1` logs; pinned commit `c1caae3ec0d89a5e87f4b6f20e748230c7848037`).

Changes made for offline host testing:
- Decimated full-rate time-series logs into compact self-contained CSVs via `../fetch_datasets.py`, filtered C/20 and 1C characterization traces to discharge rows (`I < -0.05 A` / `< -0.5 A`), sign-inverted and zero-offset cumulative capacity into `ah_dch`, computed `soc_usable` relative to C/20 capacity down to `3.20 V/cell`, and extracted settled rest equilibria (`|I| < 0.03 A` for `>= 120 s`) without altering voltage/current calibration.
