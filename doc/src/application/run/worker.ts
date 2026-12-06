import init, { run } from "@raviqqe/stak/run";
import { handleWorkerMessage } from "../handle-worker-message";

const heapSize: number = 2 ** 20;

handleWorkerMessage(init, (input: string) =>
  run(input, new Uint8Array(), heapSize),
);
