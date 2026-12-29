import java.io.BufferedOutputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;

public final class Main {
    public static void main(String[] args) throws IOException {
        int n = 200;
        if (args.length > 0 && !args[0].isEmpty()) {
            try {
                int v = Integer.parseInt(args[0]);
                if (v >= 1) n = v;
            } catch (NumberFormatException ignored) {
            }
        }

        int rowBytes = (n + 7) / 8;
        double invN = 2.0 / (double) n;
        byte[] rowBuf = new byte[rowBytes];

        BufferedOutputStream out = new BufferedOutputStream(System.out, 65536);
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
        out.flush();
    }
}
