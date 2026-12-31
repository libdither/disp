import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;

public final class Main {
    private static byte[] solve(int n) throws IOException {
        int rowBytes = (n + 7) / 8;
        double invN = 2.0 / (double) n;
        byte[] rowBuf = new byte[rowBytes];

        ByteArrayOutputStream out = new ByteArrayOutputStream(n * rowBytes + 32);
        out.write(("P4\n" + n + " " + n + "\n").getBytes(StandardCharsets.US_ASCII));

        for (int y = 0; y < n; y++) {
            double ci = (double) y * invN - 1.0;
            int byteAcc = 0;
            int bitNum = 0;
            int rowIdx = 0;

            for (int x = 0; x < n; x++) {
                double cr = (double) x * invN - 1.5;
                double zr = 0.0;
                double zi = 0.0;
                double tr = 0.0;
                double ti = 0.0;

                for (int i = 0; i < 50 && tr + ti <= 4.0; i++) {
                    zi = (zr + zr) * zi + ci;
                    zr = tr - ti + cr;
                    tr = zr * zr;
                    ti = zi * zi;
                }

                byteAcc <<= 1;
                if (tr + ti <= 4.0) {
                    byteAcc |= 1;
                }
                bitNum++;
                if (bitNum == 8) {
                    rowBuf[rowIdx++] = (byte) byteAcc;
                    byteAcc = 0;
                    bitNum = 0;
                }
            }

            if (bitNum != 0) {
                rowBuf[rowIdx] = (byte) (byteAcc << (8 - bitNum));
            }
            out.write(rowBuf, 0, rowBytes);
        }
        return out.toByteArray();
    }

    public static void main(String[] args) throws IOException {
        int n = 200;
        if (args.length > 0 && !args[0].isEmpty()) {
            try {
                int v = Integer.parseInt(args[0]);
                if (v >= 1) n = v;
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
