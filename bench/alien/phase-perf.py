"""Read user-mode Linux perf counters before and after alien's import summary."""
import argparse
import os
from pathlib import Path
import select
import signal
import subprocess
import sys
import tempfile

EVENTS = "cycles:u,instructions:u,branches:u,branch-misses:u,cache-misses:u"


class Counter:
    def __init__(self, directory, report, pid, prefix, events):
        ctl = directory / (report.stem + ".ctl")
        ack = directory / (report.stem + ".ack")
        for path in (ctl, ack):
            os.mkfifo(path, 0o600)
        self.ctl = os.open(ctl, os.O_RDWR)
        self.ack = os.open(ack, os.O_RDWR)
        with report.open("wb") as output:
            self.proc = subprocess.Popen(
                [*prefix, "perf", "stat", "-D", "-1", "-x", "\t", "--no-big-num",
                 "--control", f"fifo:{ctl},{ack}", "-p", str(pid), "-e", events],
                stdout=subprocess.DEVNULL, stderr=output)

    def switch(self, action):
        os.write(self.ctl, (action + "\n").encode())
        ready, _, _ = select.select([self.ack], [], [], 10)
        if not ready or os.read(self.ack, 32).strip(b"\0\n") != b"ack":
            raise RuntimeError(f"perf did not acknowledge {action}")

    def close(self):
        os.close(self.ctl)
        os.close(self.ack)
        if self.proc.poll() is None:
            self.proc.terminate()
            self.proc.wait()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("checker", type=Path)
    parser.add_argument("input", type=Path)
    parser.add_argument("out", type=Path)
    parser.add_argument("--cpu", type=int, required=True)
    parser.add_argument("--events", default=EVENTS, help="comma-separated user-mode perf events")
    parser.add_argument("--sudo-perf", action="store_true", help="use sudo -n for the observer")
    args = parser.parse_args()
    args.out.mkdir()
    os.sched_setaffinity(0, {args.cpu})
    gate = ("import os, signal, sys; os.kill(os.getpid(), signal.SIGSTOP); "
            "os.execv(sys.argv[1], sys.argv[1:])")
    cmd = [sys.executable, "-c", gate, str(args.checker.resolve()), str(args.input.resolve())]
    counters = []
    with tempfile.TemporaryDirectory() as tmp, (args.out / "checker.log").open("wb") as out:
        child = subprocess.Popen(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                 env={**os.environ, "GC_THREADS": "0"})
        try:
            if not os.WIFSTOPPED(os.waitpid(child.pid, os.WUNTRACED)[1]):
                raise RuntimeError("checker did not stop at the measurement gate")
            for phase in ("import", "after-import"):
                counter = Counter(Path(tmp), args.out / (phase + ".tsv"), child.pid,
                                  ["sudo", "-n"] if args.sudo_perf else [], args.events)
                counters.append(counter)
                counter.switch("disable")
            counters[0].switch("enable")
            os.kill(child.pid, signal.SIGCONT)
            imported = checked = False
            for line in child.stdout:
                out.write(line)
                if line.startswith(b"imported "):
                    counters[0].switch("disable")
                    counters[1].switch("enable")
                    imported = True
                if line.startswith(b"checked "):
                    checked = True
            if child.wait() or not (imported and checked):
                raise RuntimeError("incomplete checker run")
            for counter in counters:
                if counter.proc.wait(timeout=10):
                    raise RuntimeError("perf stat failed")
        finally:
            if child.poll() is None:
                child.kill()
                child.wait()
            for counter in counters:
                counter.close()


if __name__ == "__main__":
    main()
