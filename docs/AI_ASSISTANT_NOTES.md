# Optional AI assistant: notes for later

Status: **parked** (owner, 30 Nov 2026). Nothing is built. Plotwise stays AI-free until the owner
decides to implement this. Read this before starting.

## 1. The idea, and its limits

Some users find the role table in "Describe your study" hard. An optional assistant could read a
plain-language description ("3 vials per genotype, flies counted every 10 days, some vials tested on
another day") and **fill in the study description**: outcome and its kind, factors, unit, sub-unit,
repeated variable, batch. The user confirms or changes every answer; the existing cited rules
(`R/study_analysis.R`) still choose the analysis and the graph.

The assistant must **not** choose the test. When the design is already structured, the rules give
the exact answer with a reason and a source; a model trained to imitate them adds a download and
errors, and its labels would come from the rules anyway.

Conditions agreed in discussion:
- optional download, off by default; the 8 MB installer stays as it is;
- runs locally; no user text or data leaves the computer;
- sees the description and the column names and types, never the data values;
- low-probability answers are marked for the user to check;
- for JSS, the paper describes the rule-based core; the assistant, if built, is reported separately
  with its benchmark. "No AI in the product" would become "AI-free core with an optional local
  assistant that only fills in a form you confirm" (owner's decision).

## 2. Model (to re-check when work starts)

Typed "System One" decision models return a chosen option with probabilities and generate no text.
Each study role maps to one typed question (outcome kind from the six kinds; unit from the column
names; repeated yes/no; batch yes/no).

- **Candidate: Laya, multilingual mmBERT checkpoint (about 322M parameters), Convai Innovations,
  Apache-2.0, self-hosted.** Reported (third-party summary, not checked against Convai's own model
  card): base checkpoint close to chance before fine-tuning (0.362 against a 0.318 baseline on its
  benchmark); calibration error 0.466 as shipped, 0.081 after temperature fitting (vendor figures);
  fine-tuning notebook runs on a free T4 GPU in about 4-5 hours; ports for ONNX Runtime, MLX,
  Core ML and C++. Size by arithmetic: about 640 MB at FP16, about 320 MB at INT8, about 160 MB
  at INT4.
- **Rejected: Jev (TypeSafe AI).** Hosted API only, closed weights, no published licence, paid per
  token. Using it would send study context to an outside company, which breaks the rule that user
  data stays local.
- **Unverified alternatives** named in an outside suggestion: THX-01, vLLM-SR D3. Not checked.

Source read on 30 Nov 2026: systemonemodels.org (an independent comparison site; its figures are its
own summaries): `/models/laya/`, `/models/jev/`, `/guides/what-is-a-system-one-model/`. Before
relying on any figure, read Convai's GitHub README and Hugging Face model card.

Fit with the Plotwise stack (R/Shiny inside a Tauri/Rust shell): the natural place to run an ONNX
model is the Rust shell, with Plotwise asking it locally; the tokenizer ships with the model. Check
the exact libraries before committing.

## 3. Training data (owner's choice: Plotwise and Dryad)

One example = description + column names/types + correct roles.

1. **Plotwise's own examples**: the built-in datasets (`R/examples.R`) and the module examples
   (Drosophila, mouse, zebrafish, enzyme kinetics), with roles known from `guess_study_tbl()` and the
   tests. Small, but the labels are certain. A synthetic generator built on the study engine can
   add varied designs and wording with exact labels (it must not be the only source, or the model
   learns our templates).
2. **Dryad datasets published under CC0**: the README describes the experiment and the files give
   the real column headers, the closest match to what users give Plotwise. Labelled by hand;
   check each dataset's licence.

Never use: the owner's test files (clinical PTCA, qPCR, metabolomics) or any data values from
users. Plotwise has no telemetry and must not collect descriptions silently.

Labelling: a one-page labelling guide; two people label the same ~50 examples and agreement is
measured with Cohen's kappa (Plotwise computes it). Size: a few hundred real labelled examples plus
the synthetic set for training; 50-100 real examples kept aside for testing, drawn from different
sources than the training set.

## 4. Training (owner's choice: Google Colab)

- Upload only public (CC0), synthetic or consented data; Colab runs on Google's servers.
- Free sessions disconnect: checkpoints to Google Drive, fixed seeds, recorded package versions.
- ONNX export and INT8 quantization in Colab; then test the small file locally on CPU.
- Keep the notebook and the data generator in the repository (for example `tools/assistant/`);
  the trained model and downloaded datasets stay out of git.
- Match the input format to Laya's own fine-tuning notebook before fixing ours.

## 5. Order of work when this is picked up

1. Example format (one JSON line per example), labelling guide.
2. Plotwise examples converted to labelled examples; synthetic generator.
3. Dryad examples collected and labelled; test set kept aside.
4. Scorer, and the baseline score of today's rule-based guesser (`guess_study()`); a model must beat
   it clearly to be worth the download.
5. Fine-tune in Colab, quantize, score locally.
6. Only if it clearly beats the rules: build the optional add-on (download on request, local,
   confirm-every-answer interface).
