set pagination off
set confirm off
set startup-with-shell off
set disable-randomization off
set debuginfod enabled off
set print thread-events off
starti
python
import gdb
class CountCalls(gdb.Breakpoint):
    def __init__(self, entry):
        super().__init__("*"+hex(entry),type=gdb.BP_HARDWARE_BREAKPOINT,internal=True)
        self.total=0
    def stop(self):
        self.total+=1
        return False
points=[CountCalls(x) for x in [7368570, 7749750, 7851586]]
end
continue
python print("CALLS", *(pt.total for pt in points))
