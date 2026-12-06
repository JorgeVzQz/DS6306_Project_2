# Set up GODEL for the Shiny app (run ONE time)
# Additional Source information:
# - Environment setup: Leung, B. (2024). https://brianleungkp.github.io/blogs/022324BL/huggingFace.html
# - import("transformers"): R-bloggers (2023), "Hugging Face, with a warm embrace, meet R"
# - GODEL loading and prompt format: https://huggingface.co/microsoft/GODEL-v1_1-base-seq2seq
# - generate() / decode(): our class FLS 12 RAG notebook (Part 2: With LLM), translated to R
# - use_virtualenv() and py_get_item(): reticulate documentation
install.packages("reticulate")
library(reticulate)

install_python()   # only if R says it can't find Python

# Set-up a virtual environment and install the Python packages
virtualenv_create("r-reticulate")
virtualenv_install("r-reticulate", c("transformers", "torch", "sentencepiece"))

# Use the environment and load transformers
use_virtualenv("r-reticulate")
transformers = import("transformers")

# Test GODEL (downloads about 1 GB the first time)
tokenizer = transformers$AutoTokenizer$from_pretrained("microsoft/GODEL-v1_1-base-seq2seq")
model = transformers$AutoModelForSeq2SeqLM$from_pretrained("microsoft/GODEL-v1_1-base-seq2seq")

prompt = "Instruction: given a dialog context and related knowledge, you need to answer the question based on the knowledge. [CONTEXT] Do airport riders tip more? [KNOWLEDGE] Airport riders tip $11.83 on average compared to $3.73 in Manhattan."
inputs = tokenizer(prompt, return_tensors = "pt")
outputs = model$generate(input_ids = py_get_item(inputs, "input_ids"), max_length = 128L)
tokenizer$decode(py_get_item(outputs, 0L), skip_special_tokens = TRUE)

# If an answer prints, GODEL is ready. Restart R and run app.R.
