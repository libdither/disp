import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;

public final class Main {
    private static final int LINE_WIDTH = 60;
    private static final int IM = 139968;
    private static final int IA = 3877;
    private static final int IC = 29573;

    private static final byte[] ALU = (
        "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
        "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
        "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
        "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
    ).getBytes(StandardCharsets.US_ASCII);

    private static int seed = 42;

    private static void makeCumulative(double[] probs) {
        double cp = 0.0;
        for (int i = 0; i < probs.length; i++) {
            cp += probs[i];
            probs[i] = cp;
        }
        probs[probs.length - 1] = 1.0;
    }

    private static void repeatFasta(OutputStream out, String header, byte[] seq, int count) throws IOException {
        out.write(header.getBytes(StandardCharsets.US_ASCII));
        if (count <= 0) {
            return;
        }
        int seqLen = seq.length;
        byte[] ext = new byte[seqLen + LINE_WIDTH];
        System.arraycopy(seq, 0, ext, 0, seqLen);
        System.arraycopy(seq, 0, ext, seqLen, LINE_WIDTH);

        int pos = 0;
        int rem = count;
        while (rem > 0) {
            int chunk = Math.min(LINE_WIDTH, rem);
            out.write(ext, pos, chunk);
            out.write('\n');
            pos += chunk;
            if (pos >= seqLen) {
                pos -= seqLen;
            }
            rem -= chunk;
        }
    }

    private static void randomFasta(OutputStream out, String header, byte[] chars, double[] probs, int count) throws IOException {
        out.write(header.getBytes(StandardCharsets.US_ASCII));
        if (count <= 0) {
            return;
        }
        byte[] line = new byte[LINE_WIDTH + 1];
        int s = seed;
        int rem = count;
        while (rem > 0) {
            int chunk = Math.min(LINE_WIDTH, rem);
            for (int i = 0; i < chunk; i++) {
                s = (s * IA + IC) % IM;
                double r = (double) s / (double) IM;
                int j = 0;
                while (probs[j] < r) {
                    j++;
                }
                line[i] = chars[j];
            }
            line[chunk] = '\n';
            out.write(line, 0, chunk + 1);
            rem -= chunk;
        }
        seed = s;
    }

    private static byte[] solve(int n) throws IOException {
        seed = 42;
        byte[] iubChars = {'a', 'c', 'g', 't', 'B', 'D', 'H', 'K', 'M', 'N', 'R', 'S', 'V', 'W', 'Y'};
        double[] iubProbs = {
            0.27, 0.12, 0.12, 0.27,
            0.02, 0.02, 0.02, 0.02,
            0.02, 0.02, 0.02, 0.02,
            0.02, 0.02, 0.02
        };
        byte[] hsChars = {'a', 'c', 'g', 't'};
        double[] hsProbs = {
            0.3029549426680,
            0.1979883004921,
            0.1975473066391,
            0.3015094502008
        };
        makeCumulative(iubProbs);
        makeCumulative(hsProbs);

        ByteArrayOutputStream out = new ByteArrayOutputStream(Math.max(1024, n * 11));
        repeatFasta(out, ">ONE Homo sapiens alu\n", ALU, 2 * n);
        randomFasta(out, ">TWO IUB ambiguity codes\n", iubChars, iubProbs, 3 * n);
        randomFasta(out, ">THREE Homo sapiens frequency\n", hsChars, hsProbs, 5 * n);
        return out.toByteArray();
    }

    public static void main(String[] args) throws IOException {
        int n = 1000;
        if (args.length > 0 && !args[0].isEmpty()) {
            try {
                int v = Integer.parseInt(args[0]);
                if (v >= 0) n = v;
            } catch (NumberFormatException ignored) {
            }
        }

        int iters = 0;
        String rawIters = System.getenv("BENCH_ITERS");
        if (rawIters != null && !rawIters.isEmpty()) {
            try { iters = Integer.parseInt(rawIters.trim()); } catch (NumberFormatException ignored) {}
        }
        byte[] out;
        if (iters > 0) {
            out = new byte[0];
            for (int iter = 0; iter < iters; iter++) {
                long t0 = System.nanoTime();
                out = solve(n);
                long dt = System.nanoTime() - t0;
                System.err.println("ITER_NS " + dt);
            }
        } else {
            out = solve(n);
        }
        System.out.write(out);
        System.out.flush();
    }
}
