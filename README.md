# What Makes People Prefer a Chatbot Answer?

DATASCI 507 final project by Philip Stafie.

This project analyzes 33,000 human votes from [Chatbot Arena](https://huggingface.co/datasets/lmsys/chatbot_arena_conversations), where users compare two anonymous AI answers and pick the better one. It asks which features of an answer, such as its length, its formatting, or whether it refuses, are linked to winning the vote.

## Setup

1. **Python environment** (Ubuntu / WSL):
   ```bash
   python3 -m venv .venv
   source .venv/bin/activate
   pip install -r requirements.txt
   ```
2. **Dataset access.** The dataset is gated. Create a free [Hugging Face](https://huggingface.co/join) account, open the [dataset page](https://huggingface.co/datasets/lmsys/chatbot_arena_conversations) and agree to the terms, then create a read token at [huggingface.co/settings/tokens](https://huggingface.co/settings/tokens) and log in once:
   ```bash
   python -c "from huggingface_hub import login; login()"
   ```

## How to run

Run the scripts in order from this folder:

| Script | What it does | Output |
| --- | --- | --- |
| `01_load_data.py` | Loads the data and prints basic statistics | Printed summary |
| `02_clean_data.py` | Removes toxicity-flagged, empty and tied battles; joins multi-turn answers | `data/clean.parquet`, `data/cleaning_summary.csv` |
| `03_features.py` | Measures each answer: words, bullets, numbered lists, headers, bold, code blocks, refusals | `data/features.parquet`, `data/answers.parquet` |
| `04_analysis.py` | Model win rates, length effect, head-to-head feature tests, same-model check, language split, logistic regression | `figures/*.png`, `results/*.csv` |
| `05_prompt_type.py` | Sorts prompts into coding / math / writing / other and repeats the key tests within each type | `figures/fig6_prompt_type.png`, `results/prompt_type*.csv` |
| `06_siyu_suggestions.py` | Joint logistic regression (style features + model strength) with 95% confidence intervals; checks whether the model ranking changes under style control. Added in response to proposal feedback from Siyu Xie. | `figures/fig7_style_effects_ci.png`, `figures/fig8_ranking_style_control.png`, `results/style_effects_with_ci.csv`, `results/ranking_style_control.csv`, `results/model_accuracy.csv` |

## Repository structure

```
507/
├── 01_load_data.py
├── 02_clean_data.py
├── 03_features.py
├── 04_analysis.py
├── 05_prompt_type.py
├── 06_siyu_suggestions.py
├── figures/         # report figures (created by 04_analysis.py)
├── results/         # result tables as CSV (created by 04_analysis.py)
├── requirements.txt
├── README.md
└── data/            # created by the scripts, not uploaded to GitHub
```

## Data

Zheng, L., et al. (2023). *Judging LLM-as-a-Judge with MT-Bench and Chatbot Arena.* NeurIPS 2023 Datasets and Benchmarks Track. Dataset: `lmsys/chatbot_arena_conversations` on Hugging Face. Some conversations contain offensive content; those flagged by the OpenAI moderation field are removed during cleaning.
