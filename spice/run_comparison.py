#!/usr/bin/env python3
"""
Zeno vs. Ngspice Differential Verification Suite
Automated regression runner comparing continuous VHDL-AMS transient waveforms
against Berkeley Ngspice golden models across multiple benchmarks.
"""

import argparse
import json
import os
import shutil
import sys
import time
from pathlib import Path
from typing import Any, Dict, List

import numpy as np

# Ensure common.py can be imported
SPICE_DIR = Path(__file__).resolve().parent
sys.path.insert(0, str(SPICE_DIR))
from common import (
    compute_metrics,
    fst_to_vcd,
    parse_ngspice_dat,
    parse_vcd_reals,
    run_ngspice,
    run_zeno,
    run_zeno_ac,
    run_zeno_dc,
    run_zeno_fft,
    run_zeno_meas,
    run_zeno_tf,
)

# Optional matplotlib for waveform plotting
try:
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    HAS_MATPLOTLIB = True
except ImportError:
    HAS_MATPLOTLIB = False


def run_single_benchmark(bench_dir: Path, generate_plots: bool = True) -> Dict[str, Any]:
    """Execute a single differential benchmark and evaluate metrics."""
    cfg_file = bench_dir / "test.json"
    if not cfg_file.exists():
        raise FileNotFoundError(f"Missing test.json in {bench_dir}")

    with open(cfg_file, "r") as f:
        cfg = json.load(f)

    name = cfg["name"]
    desc = cfg.get("description", "")
    vhd_file = bench_dir / cfg["vhd_file"]
    cir_file = bench_dir / cfg["cir_file"]
    top_entity = cfg["top_entity"]
    spice_dat_file = bench_dir / cfg["spice_dat"]
    max_rel_l2 = float(cfg.get("max_rel_l2_pct", 0.5))
    max_rel_linf = float(cfg.get("max_rel_linf_pct", 1.0))

    if cfg.get("analysis") == "ac":
        ac_args = cfg["ac_args"]
        ac_csv = bench_dir / cfg["ac_csv"]
        ac_in = cfg.get("ac_in")
        ac_sig = cfg["ac_sig"]

        # Clean old artifacts
        for p in [ac_csv, spice_dat_file]:
            if p.exists():
                p.unlink()

        # 1. Run Zeno AC
        t0_zeno = time.perf_counter()
        zeno_res = run_zeno_ac(vhd_file, top_entity, ac_args, ac_csv, ac_in, ac_sig)
        zeno_elapsed = time.perf_counter() - t0_zeno
        if zeno_res.returncode != 0:
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Zeno AC analysis failed:\n{zeno_res.stderr or zeno_res.stdout}",
                "zeno_time": zeno_elapsed,
            }

        if not ac_csv.exists():
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Zeno did not produce {ac_csv.name}",
                "zeno_time": zeno_elapsed,
            }

        # Parse Zeno CSV
        import csv
        z_freq, z_mag_db, z_phase_deg = [], [], []
        with open(ac_csv, "r") as f:
            reader = csv.reader(f)
            header = next(reader)
            for row in reader:
                if row:
                    z_freq.append(float(row[0]))
                    z_mag_db.append(float(row[1]))
                    z_phase_deg.append(float(row[2]))

        z_freq = np.array(z_freq)
        z_mag_db = np.array(z_mag_db)
        z_phase_deg = np.array(z_phase_deg)

        # 2. Run Ngspice AC
        t0_spice = time.perf_counter()
        orig_cwd = os.getcwd()
        try:
            os.chdir(bench_dir)
            spice_res = run_ngspice(cir_file.name)
        finally:
            os.chdir(orig_cwd)
        spice_elapsed = time.perf_counter() - t0_spice

        if spice_res.returncode != 0:
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Ngspice simulation failed:\n{spice_res.stderr or spice_res.stdout}",
                "zeno_time": zeno_elapsed,
                "spice_time": spice_elapsed,
            }

        if not spice_dat_file.exists():
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Ngspice wrdata output file '{spice_dat_file}' not found",
                "zeno_time": zeno_elapsed,
                "spice_time": spice_elapsed,
            }

        spice_data = np.loadtxt(spice_dat_file)
        s_freq = spice_data[:, 0]
        s_mag_db = spice_data[:, 1]
        s_phase_deg = spice_data[:, 3] * (180.0 / np.pi)

        # Compute Metrics
        mag_err = np.abs(z_mag_db - s_mag_db)
        rel_l2 = float(np.linalg.norm(mag_err) / max(1e-12, np.linalg.norm(s_mag_db)) * 100.0)
        rel_linf = float(np.max(mag_err))

        phase_err = np.abs(z_phase_deg - s_phase_deg)
        phase_norm = max(1e-12, np.linalg.norm(s_phase_deg))
        rel_l2_phase = float(np.linalg.norm(phase_err) / phase_norm * 100.0)
        rel_linf_phase = float(np.max(phase_err))

        metrics = {
            "rel_l2_pct": rel_l2,
            "rel_linf_pct": rel_linf,
            "max_abs_err": float(rel_linf),
            "rms_err": float(np.sqrt(np.mean(mag_err ** 2))),
            "phase_rel_l2_pct": rel_l2_phase,
            "phase_max_err_deg": rel_linf_phase,
            "zeno_points": len(z_freq),
            "spice_points": len(s_freq),
        }

        passed = (rel_l2 <= max_rel_l2) and (rel_linf <= max_rel_linf)

        # Plot Bode Comparison
        plot_file = bench_dir / "waveform_comparison.png"
        if generate_plots and HAS_MATPLOTLIB:
            fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(10, 7), sharex=True)
            ax1.semilogx(
                s_freq, s_mag_db, "k-", label="Ngspice (Golden Ref)", linewidth=2.0, alpha=0.7
            )
            ax1.semilogx(z_freq, z_mag_db, "r--", label="Zeno AC Linearization", linewidth=1.5)
            ax1.set_ylabel("Magnitude (dB)")
            title_mag = (
                f"Benchmark: {name} - {desc}\n"
                f"Bode Magnitude: Rel L2 = {rel_l2:.4f}%, Max Diff = {rel_linf:.4f} dB"
            )
            ax1.set_title(title_mag)
            ax1.legend(loc="upper right")
            ax1.grid(True, which="both", linestyle="--", alpha=0.5)

            ax2.semilogx(s_freq, s_phase_deg, "k-", label="Ngspice", linewidth=2.0, alpha=0.7)
            ax2.semilogx(z_freq, z_phase_deg, "b--", label="Zeno AC", linewidth=1.5)
            ax2.set_ylabel("Phase (deg)")
            ax2.set_xlabel("Frequency (Hz)")
            title_phase = (
                f"Bode Phase: Max Diff = {rel_linf_phase:.4f} deg, Rel L2 = {rel_l2_phase:.4f}%"
            )
            ax2.set_title(title_phase)
            ax2.grid(True, which="both", linestyle="--", alpha=0.5)

            plt.tight_layout()
            plt.savefig(plot_file, dpi=120)
            plt.close(fig)

        return {
            "name": name,
            "desc": desc,
            "passed": passed,
            "metrics": metrics,
            "max_rel_l2": max_rel_l2,
            "max_rel_linf": max_rel_linf,
            "zeno_time": zeno_elapsed,
            "spice_time": spice_elapsed,
            "plot_file": str(plot_file) if plot_file.exists() else None,
        }

    elif cfg.get("analysis") == "dc":
        dc_args = cfg["dc_args"]
        dc_csv = bench_dir / cfg["dc_csv"]
        dc_sig = cfg.get("dc_sig")
        dc2_args = cfg.get("dc2_args")

        # Clean old artifacts
        for p in [dc_csv, spice_dat_file]:
            if p.exists():
                p.unlink()

        # 1. Run Zeno DC
        t0_zeno = time.perf_counter()
        zeno_res = run_zeno_dc(vhd_file, top_entity, dc_args, dc_csv, dc_sig, dc2_args)
        zeno_elapsed = time.perf_counter() - t0_zeno
        if zeno_res.returncode != 0:
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Zeno DC analysis failed:\n{zeno_res.stderr or zeno_res.stdout}",
                "zeno_time": zeno_elapsed,
            }

        if not dc_csv.exists():
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Zeno did not produce {dc_csv.name}",
                "zeno_time": zeno_elapsed,
            }

        # Parse Zeno CSV
        import csv
        z_sweep, z_val = [], []
        with open(dc_csv, "r") as f:
            reader = csv.reader(f)
            header = next(reader)
            for row in reader:
                if row:
                    z_sweep.append(float(row[0]))
                    z_val.append(float(row[1]))

        z_sweep = np.array(z_sweep)
        z_val = np.array(z_val)

        # 2. Run Ngspice DC
        t0_spice = time.perf_counter()
        orig_cwd = os.getcwd()
        try:
            os.chdir(bench_dir)
            spice_res = run_ngspice(cir_file.name)
        finally:
            os.chdir(orig_cwd)
        spice_elapsed = time.perf_counter() - t0_spice

        if spice_res.returncode != 0:
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Ngspice simulation failed:\n{spice_res.stderr or spice_res.stdout}",
                "zeno_time": zeno_elapsed,
                "spice_time": spice_elapsed,
            }

        if not spice_dat_file.exists():
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Ngspice wrdata output file '{spice_dat_file}' not found",
                "zeno_time": zeno_elapsed,
                "spice_time": spice_elapsed,
            }

        spice_data = np.loadtxt(spice_dat_file)
        if spice_data.ndim == 1:
            spice_data = spice_data.reshape(1, -1)
        s_sweep = spice_data[:, 0]
        s_val = spice_data[:, 1]

        # Compute Metrics
        s_val_interp = np.interp(z_sweep, s_sweep, s_val)
        abs_err = np.abs(z_val - s_val_interp)
        max_abs_err = float(np.max(abs_err))

        dynamic_range = float(np.max(s_val) - np.min(s_val))
        if dynamic_range < 1e-12:
            dynamic_range = max(1.0, float(np.max(np.abs(s_val))))

        rms_err = float(np.sqrt(np.mean(abs_err ** 2)))
        rel_l2 = float((rms_err / dynamic_range) * 100.0)
        rel_linf = float((max_abs_err / dynamic_range) * 100.0)

        metrics = {
            "rel_l2_pct": rel_l2,
            "rel_linf_pct": rel_linf,
            "max_abs_err": max_abs_err,
            "rms_err": rms_err,
            "dynamic_range": dynamic_range,
            "zeno_points": len(z_sweep),
            "spice_points": len(s_sweep),
        }

        passed = (rel_l2 <= max_rel_l2) and (rel_linf <= max_rel_linf)

        # Plot DC Sweep Comparison
        plot_file = bench_dir / "waveform_comparison.png"
        if generate_plots and HAS_MATPLOTLIB:
            fig, (ax1, ax2) = plt.subplots(
                2, 1, figsize=(10, 6), sharex=True, gridspec_kw={"height_ratios": [2.5, 1]}
            )
            ax1.plot(s_sweep, s_val, "k-", label="Ngspice (Golden Ref)", linewidth=2.0, alpha=0.7)
            ax1.plot(z_sweep, z_val, "r--", label="Zeno DC Continuation", linewidth=1.5)
            ax1.set_ylabel(f"{dc_sig or 'Output'} (V)")
            title = (
                f"Benchmark: {name} - {desc}\n"
                f"DC Transfer: Rel L2 = {rel_l2:.4f}%, Max Diff = {max_abs_err:.4e} V (Limit: {max_rel_l2}%)"
            )
            ax1.set_title(title)
            ax1.legend(loc="best")
            ax1.grid(True, linestyle="--", alpha=0.5)

            diff_mv = (z_val - s_val_interp) * 1e3
            ax2.plot(z_sweep, diff_mv, "b-", linewidth=1.0)
            ax2.set_ylabel("Error (mV)")
            ax2.set_xlabel(f"Swept Source ({dc_args[0]})")
            ax2.grid(True, linestyle="--", alpha=0.5)

            plt.tight_layout()
            plt.savefig(plot_file, dpi=120)
            plt.close(fig)

        return {
            "name": name,
            "desc": desc,
            "passed": passed,
            "metrics": metrics,
            "max_rel_l2": max_rel_l2,
            "max_rel_linf": max_rel_linf,
            "zeno_time": zeno_elapsed,
            "spice_time": spice_elapsed,
            "plot_file": str(plot_file) if plot_file.exists() else None,
        }

    elif cfg.get("analysis") == "fft":
        stop_time = cfg["stop_time"]
        t_start = float(cfg.get("t_start_sec", 0.0))
        t_end = float(cfg["t_end_sec"])
        fft_sig = cfg["fft_sig"]
        fft_pts = int(cfg.get("fft_points", 2048))
        fft_win = cfg.get("fft_window", "hann")
        fft_csv = bench_dir / cfg["fft_csv"]
        wave_fst = bench_dir / "waveform.fst"
        wave_vcd = bench_dir / "waveform.vcd"

        # Clean old artifacts
        for p in [wave_fst, wave_vcd, fft_csv, spice_dat_file]:
            if p.exists():
                p.unlink()

        # 1. Run Zeno with FFT
        t0_zeno = time.perf_counter()
        zeno_res = run_zeno_fft(
            vhd_file, top_entity, stop_time, wave_fst, fft_sig, fft_csv, fft_pts, fft_win
        )
        zeno_elapsed = time.perf_counter() - t0_zeno
        if zeno_res.returncode != 0:
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Zeno FFT analysis failed:\n{zeno_res.stderr or zeno_res.stdout}",
                "zeno_time": zeno_elapsed,
            }

        # 2. Run Ngspice
        t0_spice = time.perf_counter()
        orig_cwd = os.getcwd()
        try:
            os.chdir(bench_dir)
            spice_res = run_ngspice(cir_file.name)
        finally:
            os.chdir(orig_cwd)
        spice_elapsed = time.perf_counter() - t0_spice

        if spice_res.returncode != 0:
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Ngspice simulation failed:\n{spice_res.stderr or spice_res.stdout}",
                "zeno_time": zeno_elapsed,
                "spice_time": spice_elapsed,
            }

        if not spice_dat_file.exists():
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Ngspice wrdata output file '{spice_dat_file}' not found",
                "zeno_time": zeno_elapsed,
                "spice_time": spice_elapsed,
            }

        # 3. Parse transient waveforms
        fst_to_vcd(wave_fst, wave_vcd)
        z_wave_data = parse_vcd_reals(wave_vcd, [fft_sig])
        t_z, v_z = z_wave_data[fft_sig]

        t_s, v_s = parse_ngspice_dat(spice_dat_file)

        # Compute time-domain metrics
        metrics = compute_metrics(t_z, v_z, t_s, v_s, t_start, t_end)
        rel_l2 = metrics["rel_l2_pct"]
        rel_linf = metrics["rel_linf_pct"]

        # 4. Compute FFT on Ngspice waveform
        t_eval = np.linspace(0.0, t_end, fft_pts)
        v_s_interp = np.interp(t_eval, t_s, v_s)
        win = 0.5 * (1.0 - np.cos(2.0 * np.pi * np.arange(fft_pts) / (fft_pts - 1)))
        s1 = np.sum(win)
        s_fft = np.fft.rfft(v_s_interp * win)
        s_mag = np.abs(s_fft)
        s_mag[0] /= s1
        s_mag[1:-1] *= 2.0 / s1
        s_mag[-1] /= s1
        s_db = 20.0 * np.log10(np.maximum(1e-15, s_mag))

        # 5. Parse Zeno FFT CSV
        import csv
        z_freq, z_db = [], []
        with open(fft_csv, "r") as f:
            reader = csv.reader(f)
            header = next(reader)
            for row in reader:
                if row:
                    z_freq.append(float(row[0]))
                    z_db.append(float(row[2]))

        z_db = np.array(z_db)
        z_freq = np.array(z_freq)

        # Spectral error in signal band (bins > -60 dB)
        sig_mask = z_db > -60.0
        if np.sum(sig_mask) > 0:
            spec_err = np.abs(z_db[sig_mask] - s_db[sig_mask])
            spec_l2_pct = float(
                np.linalg.norm(spec_err) / max(1e-12, np.linalg.norm(s_db[sig_mask])) * 100.0
            )
            spec_max_diff_db = float(np.max(spec_err))
        else:
            spec_l2_pct = 0.0
            spec_max_diff_db = 0.0

        metrics["spec_rel_l2_pct"] = spec_l2_pct
        metrics["spec_max_diff_db"] = spec_max_diff_db

        passed = (rel_l2 <= max_rel_l2) and (rel_linf <= max_rel_linf)

        # Plot Waveform & Spectrum
        plot_file = bench_dir / "waveform_comparison.png"
        if generate_plots and HAS_MATPLOTLIB:
            fig, (ax1, ax2) = plt.subplots(
                2, 1, figsize=(10, 7), gridspec_kw={"height_ratios": [1.5, 1.5]}
            )
            # Top: Time Waveform
            ax1.plot(t_s * 1e9, v_s, "k-", label="Ngspice Golden", linewidth=2.0, alpha=0.7)
            ax1.plot(t_z * 1e9, v_z, "r--", label="Zeno TR-BDF2", linewidth=1.5)
            ax1.set_ylabel(f"{fft_sig} (V)")
            ax1.set_xlabel("Time (ns)")
            ax1.set_title(
                f"Benchmark: {name} - {desc}\n"
                f"Transient: Rel L2 = {rel_l2:.3f}%, Max Diff = {metrics['max_abs_err']:.3e} V (Limit: {max_rel_l2}%)"
            )
            ax1.legend(loc="upper right")
            ax1.grid(True, linestyle="--", alpha=0.5)

            # Bottom: FFT Power Spectrum
            freq_mhz = z_freq / 1e6
            ax2.plot(freq_mhz, s_db, "k-", label="Ngspice FFT (Hann)", linewidth=2.0, alpha=0.7)
            ax2.plot(freq_mhz, z_db, "b--", label="Zeno Radix-2 FFT", linewidth=1.5)
            ax2.set_ylabel("Power (dBV)")
            ax2.set_xlabel("Frequency (MHz)")
            ax2.set_ylim(bottom=-100.0, top=max(5.0, float(np.max(z_db) + 10.0)))
            ax2.set_title(
                f"FFT Spectrum: Band L2 Error = {spec_l2_pct:.4f}%, Max Diff = {spec_max_diff_db:.4f} dB"
            )
            ax2.legend(loc="upper right")
            ax2.grid(True, linestyle="--", alpha=0.5)

            plt.tight_layout()
            plt.savefig(plot_file, dpi=120)
            plt.close(fig)

        return {
            "name": name,
            "desc": desc,
            "passed": passed,
            "metrics": metrics,
            "max_rel_l2": max_rel_l2,
            "max_rel_linf": max_rel_linf,
            "zeno_time": zeno_elapsed,
            "spice_time": spice_elapsed,
            "plot_file": str(plot_file) if plot_file.exists() else None,
        }

    elif cfg.get("analysis") == "meas":
        stop_time = cfg["stop_time"]
        t_start = float(cfg.get("t_start_sec", 0.0))
        t_end = float(cfg["t_end_sec"])
        meas_args = cfg["meas_args"]
        meas_csv = bench_dir / cfg["meas_csv"]
        zeno_var = cfg["zeno_var"]
        wave_fst = bench_dir / "waveform.fst"
        wave_vcd = bench_dir / "waveform.vcd"

        # Clean old artifacts
        for p in [wave_fst, wave_vcd, meas_csv, spice_dat_file]:
            if p.exists():
                p.unlink()

        # 1. Run Zeno with Measurements
        t0_zeno = time.perf_counter()
        zeno_res = run_zeno_meas(vhd_file, top_entity, stop_time, wave_fst, meas_args, meas_csv)
        zeno_elapsed = time.perf_counter() - t0_zeno
        if zeno_res.returncode != 0:
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Zeno measurement simulation failed:\n{zeno_res.stderr or zeno_res.stdout}",
                "zeno_time": zeno_elapsed,
            }

        # 2. Run Ngspice
        t0_spice = time.perf_counter()
        orig_cwd = os.getcwd()
        try:
            os.chdir(bench_dir)
            spice_res = run_ngspice(cir_file.name)
        finally:
            os.chdir(orig_cwd)
        spice_elapsed = time.perf_counter() - t0_spice

        if spice_res.returncode != 0:
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Ngspice simulation failed:\n{spice_res.stderr or spice_res.stdout}",
                "zeno_time": zeno_elapsed,
                "spice_time": spice_elapsed,
            }

        if not spice_dat_file.exists():
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Ngspice wrdata output file '{spice_dat_file}' not found",
                "zeno_time": zeno_elapsed,
                "spice_time": spice_elapsed,
            }

        # 3. Parse transient waveforms
        fst_to_vcd(wave_fst, wave_vcd)
        z_wave_data = parse_vcd_reals(wave_vcd, [zeno_var])
        t_z, v_z = z_wave_data[zeno_var]

        t_s, v_s = parse_ngspice_dat(spice_dat_file)

        # Compute time-domain waveform error metrics
        metrics = compute_metrics(t_z, v_z, t_s, v_s, t_start, t_end)
        rel_l2 = metrics["rel_l2_pct"]
        rel_linf = metrics["rel_linf_pct"]

        passed = (rel_l2 <= max_rel_l2) and (rel_linf <= max_rel_linf)

        # 4. Verify Measurements against Ngspice
        import re, csv
        spice_meas = {}
        for line in spice_res.stdout.splitlines():
            m = re.match(r"^\s*([a-zA-Z0-9_]+)\s*=\s*([+-]?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?)\b", line)
            if m:
                spice_meas[m.group(1).lower()] = float(m.group(2))

        zeno_meas = {}
        if meas_csv.exists():
            with open(meas_csv, "r") as f:
                reader = csv.reader(f)
                header = next(reader)
                for row in reader:
                    if len(row) >= 5 and row[4] == "SUCCESS":
                        zeno_meas[row[0]] = float(row[2])

        meas_pairs = [
            ("tpd_delay", "Propagation Delay"),
            ("t_rise", "Rise Time (0.50V-4.50V)"),
            ("v_max", "Maximum (Vmax)"),
            ("v_avg", "Average (Vavg)"),
            ("v_rms", "Root-Mean-Square (Vrms)"),
        ]

        print("           --- Automated Measurement Cross-Validation ---")
        meas_all_passed = True
        for s_key, z_key in meas_pairs:
            if s_key in spice_meas and z_key in zeno_meas:
                s_val = spice_meas[s_key]
                z_val = zeno_meas[z_key]
                err_pct = abs(z_val - s_val) / max(1e-12, abs(s_val)) * 100.0
                p_str = "PASS" if err_pct <= 2.0 else "FAIL"
                if err_pct > 2.0:
                    meas_all_passed = False
                print(f"           {z_key:<26}: Zeno={z_val:.4e} | SPICE={s_val:.4e} | Err={err_pct:.3f}% [{p_str}]")

        passed = passed and meas_all_passed

        # Plot Waveform
        plot_file = bench_dir / "waveform_comparison.png"
        if generate_plots and HAS_MATPLOTLIB:
            fig, (ax1, ax2) = plt.subplots(
                2, 1, figsize=(10, 6), sharex=True, gridspec_kw={"height_ratios": [2.5, 1]}
            )
            ax1.plot(t_s * 1e9, v_s, "k-", label="Ngspice (Golden Ref)", linewidth=2.0, alpha=0.7)
            ax1.plot(t_z * 1e9, v_z, "r--", label="Zeno TR-BDF2", linewidth=1.5)
            ax1.set_ylabel(f"{zeno_var} (V)")
            title = (
                f"Benchmark: {name} - {desc}\n"
                f"Waveform: Rel L2 = {rel_l2:.3f}%, Max Diff = {metrics['max_abs_err']:.3e} V (Limit: {max_rel_l2}%)"
            )
            ax1.set_title(title)
            ax1.legend(loc="upper right")
            ax1.grid(True, linestyle="--", alpha=0.5)

            v_s_interp = np.interp(t_z, t_s, v_s)
            diff_mv = (v_z - v_s_interp) * 1e3
            ax2.plot(t_z * 1e9, diff_mv, "b-", linewidth=1.0)
            ax2.set_ylabel("Diff (mV)")
            ax2.set_xlabel("Time (ns)")
            ax2.grid(True, linestyle="--", alpha=0.5)

            plt.tight_layout()
            plt.savefig(plot_file, dpi=120)
            plt.close(fig)

        return {
            "name": name,
            "desc": desc,
            "passed": passed,
            "metrics": metrics,
            "max_rel_l2": max_rel_l2,
            "max_rel_linf": max_rel_linf,
            "zeno_time": zeno_elapsed,
            "spice_time": spice_elapsed,
            "plot_file": str(plot_file) if plot_file.exists() else None,
        }

    elif cfg.get("analysis") == "tf":
        tf_out_qty = cfg["tf_out"]
        tf_in_src = cfg["tf_in"]
        tf_csv = bench_dir / cfg["tf_csv"]

        if tf_csv.exists():
            tf_csv.unlink()

        # 1. Run Zeno TF
        t0_zeno = time.perf_counter()
        zeno_res = run_zeno_tf(vhd_file, top_entity, tf_out_qty, tf_in_src, tf_csv)
        zeno_elapsed = time.perf_counter() - t0_zeno
        if zeno_res.returncode != 0 or not tf_csv.exists():
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Zeno TF analysis failed:\n{zeno_res.stderr or zeno_res.stdout}",
                "zeno_time": zeno_elapsed,
            }

        import csv, re
        with open(tf_csv, "r") as f:
            reader = csv.DictReader(f)
            row = next(reader)
            z_gain = float(row["transfer_gain"])
            z_rin = float(row["input_resistance_ohms"])
            z_rout = float(row["output_resistance_ohms"])

        # 2. Run Ngspice TF
        t0_spice = time.perf_counter()
        orig_cwd = os.getcwd()
        try:
            os.chdir(bench_dir)
            spice_res = run_ngspice(cir_file.name)
        finally:
            os.chdir(orig_cwd)
        spice_elapsed = time.perf_counter() - t0_spice

        if spice_res.returncode != 0:
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Ngspice TF failed:\n{spice_res.stderr or spice_res.stdout}",
                "zeno_time": zeno_elapsed,
                "spice_time": spice_elapsed,
            }

        s_gain = s_rin = s_rout = None
        for line in spice_res.stdout.splitlines():
            m_tf = re.search(r"transfer_function\s*=\s*([+-]?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?)", line)
            m_in = re.search(r"input_impedance\s*=\s*([+-]?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?)", line)
            m_out = re.search(r"output_impedance\S*\s*=\s*([+-]?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?)", line)
            if m_tf:
                s_gain = float(m_tf.group(1))
            elif m_in:
                s_rin = float(m_in.group(1))
            elif m_out:
                s_rout = float(m_out.group(1))

        if s_gain is None or s_rin is None or s_rout is None:
            return {
                "name": name,
                "desc": desc,
                "passed": False,
                "error": f"Failed to parse Ngspice .tf output:\n{spice_res.stdout}",
                "zeno_time": zeno_elapsed,
                "spice_time": spice_elapsed,
            }

        errs = [
            abs(z_gain - s_gain) / max(1e-12, abs(s_gain)) * 100.0,
            abs(z_rin - s_rin) / max(1e-12, abs(s_rin)) * 100.0,
            abs(z_rout - s_rout) / max(1e-12, abs(s_rout)) * 100.0,
        ]
        max_abs_err = max(abs(z_gain - s_gain), abs(z_rin - s_rin), abs(z_rout - s_rout))
        rel_l2 = float(np.sqrt(np.mean(np.square(errs))))
        rel_linf = float(np.max(errs))
        passed = (rel_l2 <= max_rel_l2) and (rel_linf <= max_rel_linf)

        print("           --- Small-Signal DC Transfer Function Cross-Validation ---")
        print(f"           Transfer Gain   : Zeno={z_gain:.6e} | SPICE={s_gain:.6e} | Err={errs[0]:.4f}%")
        print(f"           Input Resistance: Zeno={z_rin:.6e} | SPICE={s_rin:.6e} | Err={errs[1]:.4f}%")
        print(f"           Output Resistance: Zeno={z_rout:.6e} | SPICE={s_rout:.6e} | Err={errs[2]:.4f}%")

        metrics = {
            "rel_l2_pct": rel_l2,
            "rel_linf_pct": rel_linf,
            "max_abs_err": float(max_abs_err),
            "rms_err": float(rel_l2),
            "zeno_points": 3,
            "spice_points": 3,
        }

        plot_file = bench_dir / "waveform_comparison.png"
        if generate_plots and HAS_MATPLOTLIB:
            fig, axes = plt.subplots(1, 3, figsize=(11, 4))
            labels = ["Ngspice", "Zeno TF"]
            titles = [
                f"Transfer Gain (Err: {errs[0]:.4f}%)",
                f"Input Resistance (Err: {errs[1]:.4f}%)",
                f"Output Resistance (Err: {errs[2]:.4f}%)",
            ]
            pairs = [(s_gain, z_gain), (s_rin, z_rin), (s_rout, z_rout)]
            yunits = ["V/V", "Ohms", "Ohms"]
            for ax, t_str, (sv, zv), yu in zip(axes, titles, pairs, yunits):
                ax.bar(labels, [sv, zv], color=["#222222", "#d62728"], width=0.5)
                ax.set_title(t_str, fontsize=10)
                ax.set_ylabel(yu)
                ax.grid(True, axis="y", linestyle="--", alpha=0.5)
            fig.suptitle(f"Benchmark: {name} - {desc}", fontsize=11)
            plt.tight_layout()
            plt.savefig(plot_file, dpi=120)
            plt.close(fig)

        return {
            "name": name,
            "desc": desc,
            "passed": passed,
            "metrics": metrics,
            "max_rel_l2": max_rel_l2,
            "max_rel_linf": max_rel_linf,
            "zeno_time": zeno_elapsed,
            "spice_time": spice_elapsed,
            "plot_file": str(plot_file) if plot_file.exists() else None,
        }

    stop_time = cfg["stop_time"]
    zeno_var = cfg["zeno_var"]
    t_start = float(cfg.get("t_start_sec", 0.0))
    t_end = float(cfg["t_end_sec"])

    wave_fst = bench_dir / "waveform.fst"
    wave_vcd = bench_dir / "waveform.vcd"

    # Clean old artifacts
    for p in [wave_fst, wave_vcd, spice_dat_file]:
        if p.exists():
            p.unlink()

    # 1. Run Zeno
    t0_zeno = time.perf_counter()
    zeno_res = run_zeno(vhd_file, top_entity, stop_time, wave_fst)
    zeno_elapsed = time.perf_counter() - t0_zeno
    if zeno_res.returncode != 0:
        return {
            "name": name,
            "desc": desc,
            "passed": False,
            "error": f"Zeno compilation/execution failed:\n{zeno_res.stderr or zeno_res.stdout}",
            "zeno_time": zeno_elapsed,
        }

    if not wave_fst.exists():
        return {
            "name": name,
            "desc": desc,
            "passed": False,
            "error": "Zeno did not produce waveform.fst",
            "zeno_time": zeno_elapsed,
        }

    # Convert FST to VCD
    fst_to_vcd(wave_fst, wave_vcd)

    # Parse Zeno VCD
    zeno_signals = parse_vcd_reals(wave_vcd, [zeno_var])
    if zeno_var not in zeno_signals or len(zeno_signals[zeno_var][0]) < 2:
        return {
            "name": name,
            "desc": desc,
            "passed": False,
            "error": f"Signal '{zeno_var}' not found or had < 2 points in VCD",
            "zeno_time": zeno_elapsed,
        }
    t_zeno, v_zeno = zeno_signals[zeno_var]

    # 2. Run Ngspice
    t0_spice = time.perf_counter()
    # Run ngspice from inside bench_dir so wrdata outputs in the right place
    orig_cwd = os.getcwd()
    try:
        os.chdir(bench_dir)
        spice_res = run_ngspice(cir_file.name)
    finally:
        os.chdir(orig_cwd)
    spice_elapsed = time.perf_counter() - t0_spice

    if spice_res.returncode != 0:
        return {
            "name": name,
            "desc": desc,
            "passed": False,
            "error": f"Ngspice simulation failed:\n{spice_res.stderr or spice_res.stdout}",
            "zeno_time": zeno_elapsed,
            "spice_time": spice_elapsed,
        }

    if not spice_dat_file.exists():
        return {
            "name": name,
            "desc": desc,
            "passed": False,
            "error": f"Ngspice wrdata output file '{spice_dat_file}' not found",
            "zeno_time": zeno_elapsed,
            "spice_time": spice_elapsed,
        }

    t_spice, v_spice = parse_ngspice_dat(spice_dat_file, col_index=1)

    # 3. Compute Metrics
    metrics = compute_metrics(t_zeno, v_zeno, t_spice, v_spice, t_start, t_end)
    rel_l2 = metrics["rel_l2_pct"]
    rel_linf = metrics["rel_linf_pct"]

    passed = (rel_l2 <= max_rel_l2) and (rel_linf <= max_rel_linf)

    # 4. Optional Plot Generation
    plot_file = bench_dir / "waveform_comparison.png"
    if generate_plots and HAS_MATPLOTLIB:
        fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(10, 6), sharex=True, gridspec_kw={"height_ratios": [2.5, 1]})
        
        # Upper plot: Waveforms
        t_eval = np.linspace(t_start, t_end, 1000)
        v_z_interp = np.interp(t_eval, t_zeno, v_zeno)
        v_s_interp = np.interp(t_eval, t_spice, v_spice)
        t_eval_ns = t_eval * 1e9

        ax1.plot(t_eval_ns, v_s_interp, "k-", label="Ngspice (Golden Ref)", linewidth=2.0, alpha=0.7)
        ax1.plot(t_eval_ns, v_z_interp, "r--", label="Zeno TR-BDF2", linewidth=1.5)
        ax1.set_ylabel(f"{zeno_var} (V)")
        ax1.set_title(f"Benchmark: {name} - {desc}\nRel L2 Error = {rel_l2:.3f}% (Limit: {max_rel_l2}%), Rel L_inf = {rel_linf:.3f}%")
        ax1.legend(loc="upper right")
        ax1.grid(True, linestyle="--", alpha=0.5)

        # Lower plot: Absolute Error residual
        diff_mv = (v_z_interp - v_s_interp) * 1e3
        ax2.plot(t_eval_ns, diff_mv, "b-", linewidth=1.0)
        ax2.set_ylabel("Error (mV)")
        ax2.set_xlabel("Time (ns)")
        ax2.grid(True, linestyle="--", alpha=0.5)

        plt.tight_layout()
        plt.savefig(plot_file, dpi=120)
        plt.close(fig)

    return {
        "name": name,
        "desc": desc,
        "passed": passed,
        "metrics": metrics,
        "max_rel_l2": max_rel_l2,
        "max_rel_linf": max_rel_linf,
        "zeno_time": zeno_elapsed,
        "spice_time": spice_elapsed,
        "plot_file": str(plot_file) if plot_file.exists() else None,
    }


def main():
    parser = argparse.ArgumentParser(description="Zeno vs. Ngspice Differential Verification Harness")
    parser.add_argument("--test", "-t", type=str, default="", help="Run a specific benchmark (by name or substring)")
    parser.add_argument("--no-plot", action="store_true", help="Skip generating comparison waveform plots")
    args = parser.parse_args()

    bench_dirs = sorted([d for d in SPICE_DIR.iterdir() if d.is_dir() and (d / "test.json").exists()])

    if args.test:
        bench_dirs = [d for d in bench_dirs if args.test.lower() in d.name.lower()]
        if not bench_dirs:
            print(f"Error: No benchmark matching '{args.test}' found.")
            sys.exit(1)

    print("=" * 86)
    print(" ZENO vs. NGSPICE DIFFERENTIAL VERIFICATION SUITE")
    print(" Native IEEE 1076.1-2017 TR-BDF2 Engine vs. Berkeley Ngspice 44.2")
    print("=" * 86)

    results = []
    all_passed = True

    for bdir in bench_dirs:
        print(f"\n[*] Running {bdir.name}...")
        res = run_single_benchmark(bdir, generate_plots=not args.no_plot)
        results.append(res)

        if not res["passed"]:
            all_passed = False
            status = "\033[91m[FAIL]\033[0m"
        else:
            status = "\033[92m[PASS]\033[0m"

        if "error" in res:
            print(f"    {status} ERROR: {res['error']}")
            continue

        m = res["metrics"]
        print(f"    {status} {res['desc']}")
        print(f"           Zeno: {m['zeno_points']} steps in {res['zeno_time']:.4f}s  |  Ngspice: {m['spice_points']} steps in {res['spice_time']:.4f}s")
        print(f"           Rel L2 Error:   {m['rel_l2_pct']:6.3f}%  (Allowed: <= {res['max_rel_l2']}%)")
        print(f"           Rel Linf Error: {m['rel_linf_pct']:6.3f}%  (Allowed: <= {res['max_rel_linf']}%)")
        print(f"           Max Abs Error:  {m['max_abs_err']:.4e} V  |  RMS Error: {m['rms_err']:.4e} V")
        if res.get("plot_file"):
            print(f"           Plot saved: {res['plot_file']}")

    print("\n" + "=" * 86)
    print(" SUMMARY REPORT")
    print("=" * 86)
    print(f"{'Benchmark Name':<26} | {'Rel L2':<10} | {'Rel Linf':<10} | {'Max Error':<12} | {'Status'}")
    print("-" * 86)

    for r in results:
        if "metrics" in r:
            m = r["metrics"]
            stat_str = "PASS" if r["passed"] else "FAIL"
            print(f"{r['name']:<26} | {m['rel_l2_pct']:6.3f}%    | {m['rel_linf_pct']:6.3f}%    | {m['max_abs_err']:<12.3e} | {stat_str}")
        else:
            print(f"{r['name']:<26} | ERROR      | ERROR      | ERROR        | FAIL")

    print("-" * 86)
    passed_count = sum(1 for r in results if r["passed"])
    total_count = len(results)
    print(f"Results: {passed_count} / {total_count} benchmarks passed ({(passed_count/total_count)*100:.1f}%)")

    if all_passed:
        print("\033[92m[SUCCESS] All differential benchmarks verified within tolerances!\033[0m")
        sys.exit(0)
    else:
        print("\033[91m[FAILURE] One or more benchmarks exceeded error tolerances.\033[0m")
        sys.exit(1)


if __name__ == "__main__":
    main()
