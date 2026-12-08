set pagination off
set startup-with-shell off
set confirm off
set debuginfod enabled off
handle SIGPROF nostop noprint pass
python
import gdb,os
gdb.execute('set environment LD_PRELOAD ' + os.environ['CLYSM_SAMPLE_LIBRARY'])
gdb.execute('set environment PHASE_FILE ' + os.environ['CLYSM_SAMPLE_FILE'])
class CheckStart(gdb.FinishBreakpoint):
    def stop(self):
        gdb.execute('set variable clysm_sample_phase = 2')
        gdb.write('CPU sampling switched to checking\n')
        return False
class ImportEnd(gdb.Breakpoint):
    def stop(self):
        gdb.execute('set variable clysm_sample_phase = 1')
        CheckStart(gdb.newest_frame(), internal=True)
        gdb.write('CPU sampling switched to snapshot\n')
        return False
ImportEnd('*rt_gc_snapshot', internal=True)
end
run
