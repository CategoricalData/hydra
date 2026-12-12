"""Run a script with extra sys.path entries: run_with_path.py PATH[:PATH...] SCRIPT ARGS... (python -I drops PYTHONPATH)."""
import runpy
import sys

sys.path[:0] = sys.argv[1].split(":")
script = sys.argv[2]
sys.argv = sys.argv[2:]
runpy.run_path(script, run_name="__main__")
