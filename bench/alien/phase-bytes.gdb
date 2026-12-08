set pagination off
set confirm off
set startup-with-shell off
set debuginfod enabled off
python
import gdb
import os
import struct
nclasses = int(os.environ['NATIVE_ALLOC_CLASSES'])
def address(name):
    return int(gdb.parse_and_eval('(void*)&' + name))
def words(name, count=1):
    memory = gdb.selected_inferior().read_memory(address(name), 8 * count)
    return struct.unpack('<' + 'Q' * count, memory)
def charged():
    avail = sum(e-b for b,e in zip(words('rt_bump', nclasses), words('rt_bump_end', nclasses)))
    left = struct.unpack('<q', struct.pack('<Q', words('rt_alloc_left')[0]))[0]
    return words('allocated_before_gc')[0] + words('nursery')[0] - left - avail
class Record(gdb.Breakpoint):
    def __init__(self, name):
        self.func = name
        super().__init__('*' + name, internal=True)
    def stop(self):
        gdb.write('allocation-counter %s %d\n' % (self.func, charged()))
        return False
# On Linux x86-64 both glibc open and fopen eventually use openat.
gdb.execute('catch syscall openat', to_string=True)
opened = gdb.breakpoints()[-1]
def file_open():
    try:
        path = gdb.parse_and_eval('(char*)$rsi').string()
        if os.path.realpath(path) == os.path.realpath(os.environ['ALIEN_COUNT_INPUT']):
            gdb.write('allocation-counter input-open %d\n' % charged())
            opened.enabled = False
    except (gdb.error, UnicodeError):
        pass
gdb.execute('commands %d\nsilent\npython file_open()\ncontinue\nend' % opened.number)
Record('rt_gc_snapshot')
Record('imp_env_exit')
end
run
