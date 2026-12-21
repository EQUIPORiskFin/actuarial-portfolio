library(reticulate)
py_config()
py_install(c("numpy","pandas","matplotlib","seaborn","statsmodels","openpyxl","pyxlsb"))
py_run_string("
import numpy as np 
x=np.random.normal(0,1,1000)
print(x.mean())
")

library(reticulate)

Sys.setenv(PIP_DEFAULT_TIMEOUT = "120")
Sys.setenv(PIP_RETRIES = "10")
Sys.setenv(PIP_NO_CACHE_DIR = "1")

paquetes <- c(
  "numpy",
  "pandas",
  "matplotlib",
  "seaborn",
  "statsmodels",
  "openpyxl",
  "pyxlsb",
  "pyarrow"
)

for (paquete in paquetes) {
  try(
    py_install(
      paquete,
      envname = "r-reticulate",
      method = "virtualenv"
    )
  )
}
