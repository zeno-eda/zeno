# Developer Playbook: Adding New Analog & Post-Processing Analyses

This guide captures the repeatable 3-module pattern and integration checklist used across Zeno's SPICE-equivalent analyses (`AC`, `DC`, `FFT`, `Meas`, `TF`).

---

## 1. Choose the Execution Hook

Every analog analysis in Zeno fits one of two lifecycle hooks in [app/Main.hs](../app/Main.hs):

1. **Operating-Point / Linearized / Parameter-Sweep (`optAC`, `optDC`, `optTF`)**: Runs on the initialized DC/Jacobian state before transient simulation and exits immediately.
2. **Transient Post-Processing (`optFFT`, `optMeas`)**: Registers target `QuantityName` trajectories in `simTrajectoryRecorders`, runs `runSimulation`, and analyzes the reversed `(time, val)` samples afterward.

```haskell
-- app/Main.hs (abbreviated dispatch pattern)
case optAC opts of
  Just acCfg -> runACAnalysis mem lowered simState acCfg (optAsciiWave opts) >> exitSuccess
  Nothing
    | Just tfCfg <- optTF opts -> do
        tfRes <- runTFAnalysis mem lowered simState tfCfg
        case tfResStatus tfRes of
          TFSuccess  -> exitSuccess
          TFFailed _ -> exitFailure
    | otherwise -> do
        -- Pre-register TrajectoryRef in simTrajectoryRecorders, call runSimulation,
        -- then reverse <$> readIORef ref and pass to runFFTAnalysis / runMeasurementAnalysis
```

---

## 2. Standard 3-Module Layout (`src/Zeno/Execution/`)

Place each new analysis `<Feat>` under `src/Zeno/Execution/` with three focused modules and register all three in [zeno.cabal](../zeno.cabal) (`exposed-modules`):

```text
src/Zeno/Execution/
├── <Feat>/
│   ├── Types.hs      -- StrictData config, status, result, domain helpers
│   └── TermPlot.hs   -- ASCII summary/plot printer + CSV exporter
└── <Feat>.hs         -- Solver logic (silent solve + CLI wrapper)
```

### `<Feat>/Types.hs`
Use strict fields (`!`) for config/status/result types and `newtype` wrappers (`QuantityName`, `FreqHz`, etc.):

```haskell
data TFConfig = TFConfig
    { tfOutputSignal :: !QuantityName
    , tfInputSource  :: !QuantityName
    , tfOutputFile   :: !(Maybe FilePath)
    }
    deriving (Eq, Show)

data TFStatus = TFSuccess | TFFailed !String deriving (Eq, Show)
```

### `<Feat>.hs` (Separate Silent Solve from CLI I/O)
Keep computation separate from terminal printing/CSV writing so unit tests (especially negative guard tests) stay quiet while the CLI prints summaries cleanly:

```haskell
runTFAnalysis :: MemoryPool -> LoweredDesign -> SimState -> TFConfig -> IO TFResult
runTFAnalysis mem lowered simState cfg = do
    res <- solveTFAnalysis mem lowered simState cfg
    printTFSummary res
    mapM_ (`writeTFCsv` res) (tfOutputFile cfg)
    pure res
```

Reuse existing solver primitives rather than duplicating linear algebra or Jacobian code:
* `solveAMSOperatingPoint`, `solveLinearSystem` from [Zeno.Execution.AMS](../src/Zeno/Execution/AMS.hs)
* `computeJacobian`, `buildRegToColMap`, `buildColToNameMap`, `findIsolatedDriverRow` from [Zeno.Execution.AC](../src/Zeno/Execution/AC.hs)
* `findSourceRegisterLowered` from [Zeno.Lowering.Design](../src/Zeno/Lowering/Design.hs)

### `<Feat>/TermPlot.hs`
* Avoid `OverloadedStrings` if using `Text.Printf.printf` on `String` format literals (it triggers ambiguous literal errors).
* Include `print<Feat>Summary` and `write<Feat>Csv` using `withFile ... WriteMode`.

---

## 3. Compiler Guardrails

Check these common Haskell pitfalls early:

* **No `FlexibleContexts` on `IOUArray` Helpers:** Import `unsafeReadArray` and `unsafeWriteArray` from [Zeno.Compat.IO](../src-compat/ghc/Zeno/Compat/IO.hs) (with matching shims in `src-compat/mhs/`) and give local `where` helpers explicit concrete type signatures (`IOUArray Int Double -> Int -> IO ...`) to preserve GHC and MicroHs compatibility.
* **No Partial Functions:** Never use `head`, `tail`, `init`, `last`, `!!`, `Map.!`, `IM.!`, or `read`; use `Map.lookup`, `IM.lookup`, `listToMaybe . drop`, or pattern matching.

---

## 4. Verification Checklist

### Unit Tests (`test/<Feat>Test.hs` + [test/Spec.hs](../test/Spec.hs))
1. Register `<Feat>Test` under `other-modules` in `test-suite zeno-test` ([zeno.cabal](../zeno.cabal)).
2. Call `solve<Feat>Analysis` (silent entry point) on inline VHDL-AMS models compiled through the four-stage pipeline:
   `parseVHDLText` -> `analyzeParsedDesign` -> `elaborate` -> `lowerDesignIO` -> `newMemoryPool` -> `compileSimStateFromLowered` -> `initAMSStateFromLowered`.
3. Cover both analytical/linear baselines, nonlinear operating-point cases, and missing-quantity/error guards.
4. Wire `run<Feat>Tests` into [test/Spec.hs](../test/Spec.hs).

### Ngspice Differential Benchmark (`spice/test_XX_<name>/`)
Add a cross-validation case against Berkeley Ngspice:
1. Create `diode_<feat>.vhd`, `diode_<feat>.cir`, and `test.json`:
   ```json
   {
     "name": "10_dc_transfer_function",
     "analysis": "tf",
     "cir_file": "diode_tf.cir",
     "vhd_file": "diode_tf.vhd",
     "top_entity": "diode_tf",
     "tf_out": "v_out",
     "tf_in": "v_in",
     "tf_csv": "zeno_tf.csv",
     "max_rel_l2_pct": 0.05,
     "max_rel_linf_pct": 0.05
   }
   ```
2. Add `run_zeno_<feat>()` in [spice/common.py](../spice/common.py) and an `analysis == "<feat>"` branch in [spice/run_comparison.py](../spice/run_comparison.py).
3. If comparing nonlinear Shockley diodes against Ngspice's default temperature ($T = 300.15\text{ K}$), match $V_T = kT/q \approx 0.02586492\text{ V}$.

### Final Integration & Docs Checklist
* Run:
  - `cabal test`
  - `./run_tests.sh`
  - `python3 spice/run_comparison.py`
* Update CLI flag docs and feature status across:
  - [README.md](../README.md)
  - [doc/UserGuide.md](UserGuide.md)
  - [doc/VHDL-AMS-Guide.md](VHDL-AMS-Guide.md)
  - [doc/SupportMatrix.md](SupportMatrix.md)
  - [spice/README.md](../spice/README.md)
