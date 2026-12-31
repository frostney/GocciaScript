// Lets a language model finish a sentence with llama.cpp.
import { load } from "./header.ts";

const llama = load("llama.h", "llama");
const ggml = load("ggml-backend.h", "ggml");

// llama.cpp says a lot about its work, which this keeps quiet.
const Log = FFI.callback({ args: ["i32", "pointer", "pointer"], returns: "void" });
llama.llama_log_set(Log.create(() => {}), null);
ggml.ggml_backend_load_all_from_path("libraries");

const modelOptions = llama.llama_model_default_params();
const noDevices = new BigUint64Array(1); // The list ends with a null. Without a graphics card in it, the CPU does the work.
modelOptions.devices = noDevices;
const model = llama.llama_model_load_from_file("libraries/stories.gguf", modelOptions);
const words = llama.llama_model_get_vocab(model);
const options = llama.llama_context_default_params();
options.n_ctx = 256;
options.n_threads = 2;
const context = llama.llama_init_from_model(model, options);
const sampler = llama.llama_sampler_init_greedy();

const finish = (start: string): string => {
  const tokens = new Int32Array(256);
  const bytes = new Uint8Array(256);
  const decoder = new TextDecoder();
  const batch = llama.llama_batch_ext_init(context);
  let text = start;
  let position = 0;
  /** Gives the model one more piece of the text, and asks for the next one. */
  const next = (token: number): number => {
    llama.llama_batch_ext_clear(batch);
    llama.llama_batch_ext_add_token(batch, 0, token);
    llama.llama_batch_ext_set_pos(batch, 0, new Int32Array([position++]));
    llama.llama_batch_ext_set_output_logits(batch, 0, true);
    if (llama.llama_process(context, llama.LLAMA_PROCESS_TYPE_DECODE, batch) !== 0) throw new Error("llama.cpp could not read the text");
    return llama.llama_sampler_sample(sampler, context, -1);
  };

  const count = llama.llama_tokenize(words, start, new TextEncoder().encode(start).length, tokens, tokens.length, true, false);
  let token = tokens.subarray(0, count).reduce((_, one) => next(one), 0);
  for (const _ of Array(200)) {
    const size = llama.llama_token_to_piece(words, token, bytes, bytes.length, 0, false);
    const piece = decoder.decode(bytes.subarray(0, size), { stream: true });
    if (piece === "\n" || llama.llama_vocab_is_eog(words, token)) break;
    text += piece;
    token = next(token);
  }
  llama.llama_batch_ext_free(batch);
  return text;
};

console.log(finish("One day, a robot"));
