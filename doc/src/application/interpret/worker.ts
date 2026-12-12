import init, { run_vm } from "@raviqqe/stak/run-vm";
import { handleWorkerMessage } from "../handle-worker-message";

handleWorkerMessage(
  init,
  ({ input, program }: { input: Uint8Array; program: Uint8Array }) =>
    run_vm(program, input, 2 ** 22),
);
