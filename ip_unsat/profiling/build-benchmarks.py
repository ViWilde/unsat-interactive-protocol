# A problem is a list ["problem", param_1... param_k]
import subprocess, sys

problems = [
    ["bphp", 6, 5],
    ["bphp", 5, 4],
    ["parity", 6],
    ["parity", 5],
    ["php", 4, 3],
    ["php", 3, 2],
    ["php", 5, 4],
    ["bphp",7,6]
]

def run_cmd(s):
    subprocess.run(s, shell=True)


def gen_benchmarks():
    for problem in problems:
        stringed = [str(i) for i in problem]
        basename="-".join(stringed)
        run_cmd(f"cnfgen -o benchmarks-mini/{basename}.cnf {" ".join(stringed)}")
        run_cmd(f"varisat --proof varisat-proofs/{basename}.drat --proof-format drat benchmarks-mini/{basename}.cnf")
        run_cmd(f"varisat --proof varisat-proofs/{basename}.lrat --proof-format lrat benchmarks-mini/{basename}.cnf")


def run_benchmarks():
    for problem in problems:
        stringed = [str(i) for i in problem]
        basename="-".join(stringed)
        run_cmd(f"profiling/basic_time benchmarks-mini/{basename}.cnf &> profiling_outputs/{basename}.timing")


if __name__ == "__main__":
    if sys.argv[1]=="make":
        gen_benchmarks()
    elif sys.argv[1]=="run":
        run_benchmarks()
    else:
        print("Usage: `make` and `run` are the only accepted arguments")
        
