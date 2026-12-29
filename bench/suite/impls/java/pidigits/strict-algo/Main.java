import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;

public final class Main {
    private static byte[] solve(int n) throws IOException {
        BigInteger acc = BigInteger.ZERO;
        BigInteger den = BigInteger.ONE;
        BigInteger num = BigInteger.ONE;
        BigInteger big3 = BigInteger.valueOf(3);
        BigInteger big10 = BigInteger.TEN;

        ByteArrayOutputStream out = new ByteArrayOutputStream(Math.max(256, n * 2));
        StringBuilder sb = new StringBuilder(64);
        byte[] line = new byte[10];
        long k = 0;
        int col = 0;
        int i = 0;

        while (i < n) {
            k++;
            long k2 = 2L * k + 1L;
            BigInteger k2Big = BigInteger.valueOf(k2);
            BigInteger kBig = BigInteger.valueOf(k);

            acc = acc.add(num.shiftLeft(1));
            acc = acc.multiply(k2Big);
            den = den.multiply(k2Big);
            num = num.multiply(kBig);

            if (acc.compareTo(num) < 0) {
                continue;
            }

            BigInteger[] qr = num.multiply(big3).add(acc).divideAndRemainder(den);
            BigInteger d3 = qr[0];
            BigInteger rem = qr[1];

            if (rem.add(num).compareTo(den) >= 0) {
                continue;
            }

            line[col++] = (byte) ('0' + d3.intValue());
            i++;

            if (col == 10) {
                out.write(line, 0, 10);
                sb.setLength(0);
                sb.append("\t:").append(i).append('\n');
                out.write(sb.toString().getBytes(StandardCharsets.US_ASCII));
                col = 0;
            }

            acc = acc.subtract(den.multiply(d3));
            acc = acc.multiply(big10);
            num = num.multiply(big10);
        }

        if (col > 0) {
            while (col < 10) {
                line[col++] = ' ';
            }
            out.write(line, 0, 10);
            sb.setLength(0);
            sb.append("\t:").append(n).append('\n');
            out.write(sb.toString().getBytes(StandardCharsets.US_ASCII));
        }
        return out.toByteArray();
    }

    public static void main(String[] args) throws IOException {
        int n = 30;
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
