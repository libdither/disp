/// Lazily-imported raw `.disp` source files for the inline code viewer on `/status`.
import binarytrees from '../../../../lib/bench/binarytrees_x86.disp?raw'
import fannkuch from '../../../../lib/bench/fannkuch_x86.disp?raw'
import fasta from '../../../../lib/bench/fasta_x86.disp?raw'
import helloworld from '../../../../lib/bench/helloworld.disp?raw'
import knucleotide from '../../../../lib/bench/knucleotide_x86.disp?raw'
import mandelbrot from '../../../../lib/bench/mandelbrot_x86.disp?raw'
import nbody from '../../../../lib/bench/nbody_x86.disp?raw'
import pidigits from '../../../../lib/bench/pidigits_x86.disp?raw'
import regexredux from '../../../../lib/bench/regexredux_x86.disp?raw'
import revcomp from '../../../../lib/bench/revcomp_x86.disp?raw'
import sieve from '../../../../lib/bench/sieve_x86.disp?raw'
import spectralnorm from '../../../../lib/bench/spectralnorm_x86.disp?raw'
import verifyPilot from '../../../../lib/bench/verify_pilot.disp?raw'

export const DISP_BENCH_SOURCES: Record<string, string> = {
  'lib/bench/binarytrees_x86.disp': binarytrees,
  'lib/bench/fannkuch_x86.disp': fannkuch,
  'lib/bench/fasta_x86.disp': fasta,
  'lib/bench/helloworld.disp': helloworld,
  'lib/bench/knucleotide_x86.disp': knucleotide,
  'lib/bench/mandelbrot_x86.disp': mandelbrot,
  'lib/bench/nbody_x86.disp': nbody,
  'lib/bench/pidigits_x86.disp': pidigits,
  'lib/bench/regexredux_x86.disp': regexredux,
  'lib/bench/revcomp_x86.disp': revcomp,
  'lib/bench/sieve_x86.disp': sieve,
  'lib/bench/spectralnorm_x86.disp': spectralnorm,
  'lib/bench/verify_pilot.disp': verifyPilot,
}
