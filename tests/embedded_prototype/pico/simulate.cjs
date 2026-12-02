const { readFileSync } = require('node:fs');
const { resolve } = require('node:path');
const { ConsoleLogger, LogLevel, Simulator } = require('rp2040js');

const [, , flashPath, bootromPath] = process.argv;
if (!flashPath || !bootromPath) {
  throw new Error('usage: simulate.cjs <embedded_probe.bin> <rp2040js demo/bootrom.ts>');
}

const { bootromB1 } = require(resolve(bootromPath));
const simulator = new Simulator();
const chip = simulator.rp2040;
chip.logger = new ConsoleLogger(LogLevel.Error);
chip.loadBootrom(bootromB1);
chip.flash.set(readFileSync(flashPath));
// rp2040js starts SDK binaries at the second-stage flash bootloader.
chip.core.PC = 0x10000000;

let line = '';
const deadline = setTimeout(() => {
  finish(`firmware produced no ARC probe result (PC=0x${chip.core.PC.toString(16)})`);
}, 10_000);

function finish(error) {
  clearTimeout(deadline);
  simulator.stop();
  if (error) {
    console.error(error);
    process.exitCode = 1;
  }
}

chip.onBreak = (code) => finish(`firmware stopped with code ${code}`);
chip.uart[0].onByte = (byte) => {
  if (byte !== 10) {
    line += String.fromCharCode(byte);
    return;
  }
  const text = line.trimEnd();
  console.log(text);
  line = '';
  if (text.startsWith('ARC probe PASS ')) finish();
  if (text.startsWith('ARC probe FAIL ')) finish('firmware reported failure');
};

simulator.execute();
