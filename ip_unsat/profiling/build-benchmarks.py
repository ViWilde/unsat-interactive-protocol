# A problem is a list ["problem", param_1... param_k]
import subprocess, sys, os
from json import loads, dump

problems = [
    ["bphp", 5, 4],
    ["bphp", 6, 5],
    ["bphp", 7, 6],
    ["parity", 5],
    ["php", 3, 2],
    ["php", 4, 3],
    ["count", 5, 4],
    ["kcolor", 3, "complete", 4],
    ["kcolor", 2, "complete", 5],
]


def run_cmd(s) -> str:
    proc = subprocess.run(s, shell=True, capture_output=True)
    return (proc.stdout.decode("utf-8"), proc.stderr.decode("utf-8"))



def gen_benchmarks():
    try:
        os.makedir("benchmarks-mini")
        os.makedir("varisat-proofs")
    except:
        pass
    for problem in problems:
        stringed = [str(i) for i in problem]
        basename = "-".join(stringed)
        run_cmd(f"cnfgen -o benchmarks-mini/{basename}.cnf {" ".join(stringed)}")
        run_cmd(
            f"varisat --proof varisat-proofs/{basename}.drat --proof-format drat benchmarks-mini/{basename}.cnf"
        )
        run_cmd(
            f"varisat --proof varisat-proofs/{basename}.lrat --proof-format lrat benchmarks-mini/{basename}.cnf"
        )


def run_benchmarks():
    try:
        os.makedir("profiling-outputs")
    except:
        pass
    for problem in problems:
        stringed = [str(i) for i in problem]
        basename = "-".join(stringed)
        run_cmd(
            f"profiling/basic_time benchmarks-mini/{basename}.cnf &> profiling-outputs/{basename}.timing"
        )


def run_benchmarks_averaged():
    try:
        os.mkdir("profiling-outputs")
    except:
        pass
    for problem in problems:
        stringed = [str(i) for i in problem]
        basename = "-".join(stringed)
        data = {
            "bytes_sent": 0,
            "bytes_received": 0,
            "vtime": 0,
            "ptime": 0,
            "dp_time": 0,
            "dp_proof_size": 0,
        }
        time_stats = {"total_time": 0, "peak_memory": 0}
        #
        repeats = 10
        for _ in range(repeats):
            internal, external = run_cmd(f"profiling/basic_time benchmarks-mini/{basename}.cnf")
            internal, external = loads(internal), loads(external)
            for k in data.keys():
                data[k] += internal[k] / repeats  # Averaging
            for k in time_stats.keys():
                time_stats[k] += external[k] / repeats
        with open(f"profiling-outputs/{basename}.json", "w") as outfile:
            dump(data | time_stats, outfile, indent=4)


if __name__ == "__main__":
    if sys.argv[1] == "make":
        gen_benchmarks()
    elif sys.argv[1] == "run":
        run_benchmarks_averaged()
    else:
        print("Usage: `make` and `run` are the only accepted arguments")
