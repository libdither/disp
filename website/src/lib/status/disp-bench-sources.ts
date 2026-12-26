/// Lazily-imported raw `.disp` source files for the inline code viewer on `/status`.
import binarytrees from '../../../../bench/clbg/binarytrees.disp?raw'
import fannkuchredux from '../../../../bench/clbg/fannkuchredux.disp?raw'
import fasta from '../../../../bench/clbg/fasta.disp?raw'
import helloworld from '../../../../lib/bench/helloworld.disp?raw'
import knucleotide from '../../../../bench/clbg/knucleotide.disp?raw'
import mandelbrot from '../../../../bench/clbg/mandelbrot.disp?raw'
import nbody from '../../../../bench/clbg/nbody.disp?raw'
import pidigits from '../../../../bench/clbg/pidigits.disp?raw'
import regexredux from '../../../../bench/clbg/regexredux.disp?raw'
import revcomp from '../../../../bench/clbg/revcomp.disp?raw'
import spectralnorm from '../../../../bench/clbg/spectralnorm.disp?raw'
import verifyPilot from '../../../../lib/bench/verify_pilot.disp?raw'

export const DISP_BENCH_SOURCES: Record<string, string> = {
  'bench/clbg/binarytrees.disp': binarytrees,
  'bench/clbg/fannkuchredux.disp': fannkuchredux,
  'bench/clbg/fasta.disp': fasta,
  'lib/bench/helloworld.disp': helloworld,
  'bench/clbg/knucleotide.disp': knucleotide,
  'bench/clbg/mandelbrot.disp': mandelbrot,
  'bench/clbg/nbody.disp': nbody,
  'bench/clbg/pidigits.disp': pidigits,
  'bench/clbg/regexredux.disp': regexredux,
  'bench/clbg/revcomp.disp': revcomp,
  'bench/clbg/spectralnorm.disp': spectralnorm,
  'lib/bench/verify_pilot.disp': verifyPilot,
}
