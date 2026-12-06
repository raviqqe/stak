import init, { compile } from "@raviqqe/stak/compile";
import { handleWorkerMessage } from "../handle-worker-message";

handleWorkerMessage(init, compile);
