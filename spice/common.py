#!/usr/bin/env python3
"""
Common utilities for the Zeno vs. Ngspice differential verification test-bed.
Handles waveform extraction, timescale alignment, interpolation, and
rigorous mathematical error metric calculation.
"""

import json
import os
import shutil
import subprocess
import sys
from pathlib import Path
from typing import Dict, List, Optional, Tuple
import numpy as np

# Path to the zeno binary
PROJECT_ROOT = Path(__file__).resolve().parent.parent


def _is_executable(path: Path) -> bool:
    return path.is_file() and os.access(path, os.X_OK)


def find_zeno_binary() -> Path:
    """Locate the zeno executable across environments, architectures, and GHC versions."""
    for var in ("ZENO_BIN", "ZENO_CMD"):
        env_val = os.environ.get(var, "").strip()
        if env_val:
            candidate = Path(env_val).expanduser()
            if _is_executable(candidate):
                return candidate.resolve()
            which_path = shutil.which(env_val)
            if which_path:
                return Path(which_path).resolve()
            raise FileNotFoundError(
                f"Environment variable {var}={env_val!r} does not point to an executable binary"
            )

    try:
        res = subprocess.run(
            ["cabal", "list-bin", "exe:zeno"],
            cwd=PROJECT_ROOT,
            capture_output=True,
            text=True,
            timeout=15,
        )
        if res.returncode == 0:
            lines = [ln.strip() for ln in res.stdout.splitlines() if ln.strip()]
            if lines:
                cabal_bin = Path(lines[-1])
                if _is_executable(cabal_bin):
                    return cabal_bin.resolve()
    except (OSError, subprocess.SubprocessError):
        pass

    candidates: List[Path] = []
    for build_dir_name in ("dist-newstyle", "dist-mcabal"):
        build_dir = PROJECT_ROOT / build_dir_name
        if build_dir.is_dir():
            for pattern in ("**/build/**/zeno", "**/build/**/zeno.exe"):
                candidates.extend(p for p in build_dir.glob(pattern) if _is_executable(p))
    if candidates:
        return max(candidates, key=lambda p: p.stat().st_mtime).resolve()

    which_zeno = shutil.which("zeno")
    if which_zeno:
        return Path(which_zeno).resolve()

    raise FileNotFoundError(
        "Could not locate the 'zeno' executable. Build it with 'cabal build exe:zeno' "
        "or set ZENO_BIN=/path/to/zeno."
    )


try:
    ZENO_BIN: Optional[Path] = find_zeno_binary()
except FileNotFoundError:
    ZENO_BIN = None


def _resolve_zeno_bin() -> Path:
    """Return the active zeno executable path, respecting dynamic env overrides."""
    for var in ("ZENO_BIN", "ZENO_CMD"):
        if os.environ.get(var, "").strip():
            return find_zeno_binary()
    if ZENO_BIN is not None and _is_executable(ZENO_BIN):
        return ZENO_BIN
    return find_zeno_binary()


def _backend_args() -> List[str]:
    b = os.environ.get("ZENO_BACKEND", "").strip()
    return ["--backend", b] if b else []


def run_zeno(vhd_path: Path, top_name: str, stop_time: str, wave_fst: Path) -> subprocess.CompletedProcess:
    """Run Zeno simulation generating an FST waveform."""
    cmd = [
        str(_resolve_zeno_bin()),
        *_backend_args(),
        str(vhd_path),
        "--top", top_name,
        "--stop-time", stop_time,
        "--wave", str(wave_fst),
    ]
    res = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
    return res


def run_zeno_ac(
    vhd_path: Path,
    top_name: str,
    ac_args: List[str],
    ac_csv: Path,
    ac_in: Optional[str] = None,
    ac_sig: Optional[str] = None,
) -> subprocess.CompletedProcess:
    """Run Zeno AC frequency analysis generating a CSV response."""
    cmd = [
        str(_resolve_zeno_bin()),
        str(vhd_path),
        "--top", top_name,
        "--ac", *ac_args,
        "--ac-out", str(ac_csv),
    ]
    if ac_in:
        cmd.extend(["--ac-in", ac_in])
    if ac_sig:
        cmd.extend(["--ac-sig", ac_sig])
    res = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
    return res


def run_zeno_dc(
    vhd_path: Path,
    top_name: str,
    dc_args: List[str],
    dc_csv: Path,
    dc_sig: Optional[str] = None,
    dc2_args: Optional[List[str]] = None,
) -> subprocess.CompletedProcess:
    """Run Zeno DC parameter sweep analysis generating a CSV response."""
    cmd = [
        str(_resolve_zeno_bin()),
        str(vhd_path),
        "--top", top_name,
        "--dc", *dc_args,
        "--dc-out", str(dc_csv),
    ]
    if dc_sig:
        cmd.extend(["--dc-sig", dc_sig])
    if dc2_args:
        cmd.extend(["--dc2", *dc2_args])
    res = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
    return res


def run_zeno_fft(
    vhd_path: Path,
    top_name: str,
    stop_time: str,
    wave_fst: Path,
    fft_sig: str,
    fft_csv: Path,
    fft_points: int = 2048,
    fft_window: str = "hann",
) -> subprocess.CompletedProcess:
    """Run Zeno simulation with transient FFT analysis."""
    cmd = [
        str(_resolve_zeno_bin()),
        *_backend_args(),
        str(vhd_path),
        "--top", top_name,
        "--stop-time", stop_time,
        "--wave", str(wave_fst),
        "--fft", fft_sig,
        "--fft-points", str(fft_points),
        "--fft-window", fft_window,
        "--fft-out", str(fft_csv),
    ]
    res = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
    return res


def run_zeno_meas(
    vhd_path: Path,
    top_name: str,
    stop_time: str,
    wave_fst: Path,
    meas_args: List[str],
    meas_csv: Path,
) -> subprocess.CompletedProcess:
    """Run Zeno simulation with automated transient waveform measurements."""
    cmd = [
        str(_resolve_zeno_bin()),
        *_backend_args(),
        str(vhd_path),
        "--top", top_name,
        "--stop-time", stop_time,
        "--wave", str(wave_fst),
        "--meas-out", str(meas_csv),
    ] + meas_args
    res = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
    return res


def run_zeno_tf(
    vhd_path: Path,
    top_name: str,
    tf_out_qty: str,
    tf_in_src: str,
    tf_csv: Path,
) -> subprocess.CompletedProcess:
    """Run Zeno small-signal DC transfer function (.tf) analysis."""
    cmd = [
        str(_resolve_zeno_bin()),
        str(vhd_path),
        "--top", top_name,
        "--tf", tf_out_qty, tf_in_src,
        "--tf-out", str(tf_csv),
    ]
    res = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
    return res


def fst_to_vcd(fst_path: Path, vcd_path: Path) -> None:
    """Convert an FST waveform file to VCD format using fst2vcd."""
    with open(vcd_path, "w") as out_f:
        res = subprocess.run(["fst2vcd", str(fst_path)], stdout=out_f, stderr=subprocess.PIPE, text=True)
    if res.returncode != 0:
        raise RuntimeError(f"fst2vcd failed: {res.stderr}")


def parse_vcd_reals(vcd_path: Path, target_names: List[str]) -> Dict[str, Tuple[np.ndarray, np.ndarray]]:
    """
    Parse real-valued continuous quantities from a VCD file.
    Returns a dict mapping signal name -> (times_seconds, values).
    
    Zeno writes timestamps into FST as:
      time_fs * 1,000,000
    With timescale declared as 1as (10^-18 s), each integer VCD tick is 10^-21 seconds.
    """
    id_to_name: Dict[str, str] = {}
    time_series: Dict[str, List[float]] = {name: [] for name in target_names}
    val_series: Dict[str, List[float]] = {name: [] for name in target_names}
    
    curr_time_sec = 0.0
    
    with open(vcd_path, "r") as f:
        for line in f:
            line = line.strip()
            if not line:
                continue
            
            if line.startswith("$var"):
                parts = line.split()
                # e.g.: $var real 64 $ v_c $end
                if len(parts) >= 6:
                    var_id = parts[3]
                    var_name = parts[4]
                    for tgt in target_names:
                        if var_name == tgt or var_name.endswith("." + tgt):
                            id_to_name[var_id] = tgt
            elif line.startswith("#"):
                try:
                    tick = float(line[1:])
                    # 1 tick = 1e-21 seconds
                    curr_time_sec = tick * 1.0e-21
                except ValueError:
                    pass
            elif line.startswith("r") and " " in line:
                val_str, var_id = line[1:].split(maxsplit=1)
                tgt_name = id_to_name.get(var_id)
                if tgt_name is not None:
                    try:
                        v = float(val_str)
                        time_series[tgt_name].append(curr_time_sec)
                        val_series[tgt_name].append(v)
                    except ValueError:
                        pass

    result: Dict[str, Tuple[np.ndarray, np.ndarray]] = {}
    for name in target_names:
        t_arr = np.array(time_series[name], dtype=np.float64)
        v_arr = np.array(val_series[name], dtype=np.float64)
        result[name] = (t_arr, v_arr)
    return result


def run_ngspice(cir_path: Path) -> subprocess.CompletedProcess:
    """Run an ngspice batch simulation."""
    cmd = ["ngspice", "-b", str(cir_path)]
    res = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
    return res


def parse_ngspice_dat(dat_path: Path, col_index: int = 1) -> Tuple[np.ndarray, np.ndarray]:
    """
    Parse an ngspice wrdata space-delimited text file.
    Returns (times_seconds, values).
    """
    data = np.loadtxt(dat_path)
    if data.ndim == 1:
        # Single row edge case
        data = data.reshape(1, -1)
    
    t_sec = data[:, 0]
    # In wrdata, column 0 is time, col 1 is var1, col 2 is time, col 3 is var2...
    # If col_index is 1, it's the second column.
    val = data[:, col_index]
    return t_sec, val


def compute_metrics(
    t_zeno: np.ndarray,
    v_zeno: np.ndarray,
    t_spice: np.ndarray,
    v_spice: np.ndarray,
    t_start: float,
    t_end: float,
    num_eval_points: int = 1000,
) -> Dict[str, float]:
    """
    Interpolate both solutions onto a common uniform grid and compute
    rigorous statistical and numerical error metrics:
      - Max Absolute Error (L_inf)
      - Peak-to-Peak dynamic range
      - Relative L_inf Error (%)
      - Root Mean Square (RMS) Error (L_2)
      - Relative L_2 Error (%)
    """
    if len(t_zeno) < 2 or len(t_spice) < 2:
        raise ValueError("Insufficient points for interpolation.")

    t_eval = np.linspace(t_start, t_end, num_eval_points)
    
    v_z_interp = np.interp(t_eval, t_zeno, v_zeno)
    v_s_interp = np.interp(t_eval, t_spice, v_spice)
    
    abs_diff = np.abs(v_z_interp - v_s_interp)
    max_abs_err = float(np.max(abs_diff))
    
    dynamic_range = float(np.max(v_spice) - np.min(v_spice))
    if dynamic_range < 1.0e-12:
        dynamic_range = max(1.0, float(np.max(np.abs(v_spice))))

    rms_err = float(np.sqrt(np.mean(abs_diff ** 2)))
    rel_l2_pct = float((rms_err / dynamic_range) * 100.0)
    rel_linf_pct = float((max_abs_err / dynamic_range) * 100.0)

    return {
        "max_abs_err": max_abs_err,
        "rms_err": rms_err,
        "dynamic_range": dynamic_range,
        "rel_l2_pct": rel_l2_pct,
        "rel_linf_pct": rel_linf_pct,
        "zeno_points": len(t_zeno),
        "spice_points": len(t_spice),
    }
