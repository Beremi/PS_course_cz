#!/usr/bin/env bash
set -euo pipefail

if [[ "$(id -u)" -eq 0 ]]; then
  printf 'CHYBA: prostředí běží jako root.\n' >&2
  exit 1
fi

for variable in OPENBLAS_NUM_THREADS OMP_NUM_THREADS MKL_NUM_THREADS; do
  if [[ "${!variable:-}" != "1" ]]; then
    printf 'CHYBA: %s musí být 1 (je %s).\n' "$variable" "${!variable:-nenastaveno}" >&2
    exit 1
  fi
done

command -v R >/dev/null
command -v jupyter >/dev/null
jupyter kernelspec list | grep -Eq '^[[:space:]]*ir[[:space:]]'

python - <<'PYTHON'
from queue import Empty

from jupyter_client import KernelManager

manager = KernelManager(kernel_name="ir")
manager.start_kernel()
client = manager.client()
client.start_channels()
try:
    client.wait_for_ready(timeout=30)
    message_id = client.execute(
        "stopifnot(isTRUE(all.equal(pbinom(2, 4, 0.5), 0.6875, "
        "tolerance = 1e-12))); cat('KERNEL_OK')"
    )
    saw_result = False
    while True:
        try:
            message = client.get_iopub_msg(timeout=30)
        except Empty as error:
            raise RuntimeError("R kernel neodpověděl do 30 sekund") from error
        if message.get("parent_header", {}).get("msg_id") != message_id:
            continue
        message_type = message["header"]["msg_type"]
        if message_type == "error":
            raise RuntimeError("R kernel vrátil chybu: " + "\n".join(message["content"]["traceback"]))
        if message_type == "stream" and "KERNEL_OK" in message["content"].get("text", ""):
            saw_result = True
        if message_type == "status" and message["content"].get("execution_state") == "idle":
            break
    if not saw_result:
        raise RuntimeError("R kernel nevrátil očekávaný výsledek")
finally:
    client.stop_channels()
    manager.shutdown_kernel(now=True)
PYTHON

Rscript --vanilla - <<'RSCRIPT'
required <- c(
  "dplyr", "tidyr", "ggplot2", "readxl", "openxlsx", "writexl",
  "moments", "rstatix", "binom", "BSDA", "EnvStats", "car",
  "lawstat", "nortest", "epiR", "IRkernel", "languageserver",
  "lintr", "styler"
)
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  stop("Chybějící R balíčky: ", paste(missing, collapse = ", "))
}

tol <- 1e-12
stopifnot(
  isTRUE(all.equal(factorial(6), 720, tolerance = tol)),
  isTRUE(all.equal(choose(10, 3), 120, tolerance = tol)),
  isTRUE(all.equal(pbinom(2, 4, 0.5), 0.6875, tolerance = tol))
)

path <- tempfile(fileext = ".xlsx")
writexl::write_xlsx(data.frame(x = c(0.1, 0.2, 0.3)), path)
roundtrip <- readxl::read_excel(path)$x
unlink(path)
stopifnot(isTRUE(all.equal(roundtrip, c(0.1, 0.2, 0.3), tolerance = tol)))

cat("PASS: R balíčky a referenční výpočty (tolerance 1e-12).\n")
RSCRIPT

printf 'PASS: non-root, omezení vláken a vykonání kódu přes Jupyter R kernel.\n'
