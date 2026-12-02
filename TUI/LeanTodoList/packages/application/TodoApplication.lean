-- Root of the `TodoApplication` library: pure state machine, DCI roles/contexts, ports.
-- `Program` (the port-driven loop) transitively brings in `Machine` and `Ports`.
import TodoApplication.Program
