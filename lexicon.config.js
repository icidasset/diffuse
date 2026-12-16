import { defineLexiconConfig } from "@atcute/lex-cli";

export default defineLexiconConfig({
  lexicons: ["lexicons/output/*.json"],
  generate: {
    outdir: "src/definitions/",
  },
});
