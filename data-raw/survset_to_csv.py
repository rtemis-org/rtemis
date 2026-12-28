# survset_to_csv.py
# ::rtemis::
# 2026- EDG rtemis.org

# Writes the data sets of the Python package SurvSet that
# benchmark_survival_calibrators.R uses as CSV files.
#
# SurvSet stores each data set as a pickle, and a pickle can run code when it is
# loaded. The reader here accepts the listed pandas and numpy classes alone, and
# the package itself is never imported.
#
# Run with:
#   uv run --no-project --with 'pandas<3' --with 'numpy<2.3' \
#     python data-raw/survset_to_csv.py <wheel> <directory>
#   wheel      The wheel of SurvSet from PyPI. The numbers stated in the package
#              come from version 0.2.11.
#   directory  Receives one CSV file for each data set.

import io
import pickle
import sys
import zipfile
from pathlib import Path

# Right-censored, one row per case, at least 1,000 cases.
DATA_SETS = [
    "Aids2",
    "Dialysis",
    "Framingham",
    "LeukSurv",
    "TRACE",
    "UnempDur",
    "actg",
    "dataDIVAT1",
    "dataDIVAT2",
    "dataDIVAT3",
    "divorce",
    "flchain",
    "grace",
    "hdfail",
    "nwtco",
    "prostateSurvival",
    "rdata",
    "rhc",
    "rott2",
    "scania",
    "smarto",
    "support2",
]

ALLOWED = {
    ("builtins", "slice"),
    ("numpy", "dtype"),
    ("numpy", "ndarray"),
    ("numpy.core.multiarray", "_reconstruct"),
    ("numpy.core.numeric", "_frombuffer"),
    ("pandas._libs.arrays", "__pyx_unpickle_NDArrayBacked"),
    ("pandas._libs.internals", "_unpickle_block"),
    ("pandas.core.arrays.boolean", "BooleanArray"),
    ("pandas.core.arrays.boolean", "BooleanDtype"),
    ("pandas.core.arrays.categorical", "Categorical"),
    ("pandas.core.arrays.integer", "Int32Dtype"),
    ("pandas.core.arrays.integer", "IntegerArray"),
    ("pandas.core.arrays.string_", "StringArray"),
    ("pandas.core.arrays.string_", "StringDtype"),
    ("pandas.core.dtypes.dtypes", "CategoricalDtype"),
    ("pandas.core.frame", "DataFrame"),
    ("pandas.core.indexes.base", "Index"),
    ("pandas.core.indexes.base", "_new_Index"),
    ("pandas.core.indexes.range", "RangeIndex"),
    ("pandas.core.internals.managers", "BlockManager"),
}


class DataUnpickler(pickle.Unpickler):
    """Unpickler that loads the classes of `ALLOWED` alone."""

    def find_class(self, module: str, name: str) -> object:
        if (module, name) not in ALLOWED:
            raise pickle.UnpicklingError(f"{module}.{name} is not a data class.")
        return super().find_class(module, name)


def main(wheel: str, directory: str) -> None:
    out = Path(directory)
    out.mkdir(parents=True, exist_ok=True)
    with zipfile.ZipFile(wheel) as archive:
        for name in DATA_SETS:
            content = archive.read(f"SurvSet/resources/pickles/{name}.pickle")
            data = DataUnpickler(io.BytesIO(content)).load()
            data.to_csv(out / f"{name}.csv", index=False)


if __name__ == "__main__":
    main(*sys.argv[1:3])
