#!/usr/bin/env python3
"""Generate the schedlib f2py wrapper sources.

Invoked by meson.build as:

    f2py_schedlib.py OUTPUT_DIR SOURCE... only: FUNCTION... :

and writes schedlibmodule.c (plus optional f2py wrapper files) into
OUTPUT_DIR.
"""
import os
import sys

import numpy.f2py.crackfortran as crackfortran
from numpy.f2py import f2py2e

WRAPPER_FILES = ("schedlib-f2pywrappers.f", "schedlib-f2pywrappers2.f90")


def main():
    output_dir = os.path.abspath(sys.argv[1])
    os.makedirs(output_dir, exist_ok=True)
    os.chdir(output_dir)

    # F2py assumes a Fortran dialect from the file name. For F77, it only
    # accepts comments starting with a 'C'. But Sched uses '!' for comments
    # too. This hack forces f2py to scan for those too.
    if hasattr(crackfortran, "is_f_file"):
        # numpy < 2
        crackfortran.is_f_file = lambda _: False
    else:
        # numpy >= 2: strictf77 ("Ignore `!' comments") is enabled for file
        # extensions listed in COMMON_FIXED_EXTENSIONS.
        crackfortran.COMMON_FIXED_EXTENSIONS = []

    sys.argv = ["f2py", "-m", "schedlib", "--lower"] + sys.argv[2:]
    f2py2e.main()

    # meson requires all declared custom_target outputs to exist; f2py only
    # writes wrapper files when the wrapped signatures require them
    for name in WRAPPER_FILES:
        path = os.path.join(output_dir, name)
        if not os.path.exists(path):
            open(path, "w").close()


if __name__ == "__main__":
    main()
