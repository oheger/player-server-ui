import { defineConfig } from "vite";
import { spawn } from "child_process";

function printSbtTask(task) {
  const args = ["--batch", "-no-colors", "-Dsbt.supershell=false", `print ${task}`];
  const options = { cwd: ".", stdio: ["ignore", "pipe", "inherit"] };
  const child = process.platform === "win32"
    ? spawn("sbt.bat", args.map((x) => `"${x}"`), { shell: true, ...options })
    : spawn("sbt", args, options);

  let fullOutput = "";
  child.stdout.setEncoding("utf-8");
  child.stdout.on("data", (data) => {
    fullOutput += data;
    process.stdout.write(data);
  });

  return new Promise((resolve, reject) => {
    child.on("error", (err) => reject(new Error(`sbt invocation failed: ${err}`)));
    child.on("close", (code) => {
      if (code !== 0) {
        reject(new Error(`sbt invocation for Scala.js compilation failed with exit code ${code}.`));
        return;
      }
      const lines = fullOutput
        .split(/\r?\n/)
        .map((l) => l.replace(/\x1b\[[0-9;]*[A-Za-z]/g, "").trim())
        .filter((l) => l && !l.startsWith("[") && !l.startsWith("sbt:"));
      const out = lines.at(-1);
      if (!out) reject(new Error(`Could not determine Scala.js linker output from sbt output:\n${fullOutput}`));
      else resolve(out);
    });
  });
}

function scalaJSPlugin() {
  const prefix = "scalajs:";
  let isDev;
  let scalaJSOutputDir;

  return {
    name: "scalajs:sbt-scalajs-plugin",
    configResolved(config) {
      isDev = config.mode === "development";
    },
    async buildStart() {
      const task = isDev ? "fastLinkJSOutput" : "fullLinkJSOutput";
      scalaJSOutputDir = await printSbtTask(task);
    },
    resolveId(source) {
      if (!source.startsWith(prefix)) return null;
      const path = source.slice(prefix.length);
      return `${scalaJSOutputDir}/${path}`;
    },
  };
}

export default defineConfig({
  plugins: [scalaJSPlugin()],
});
