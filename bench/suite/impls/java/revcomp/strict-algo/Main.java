import java.io.BufferedOutputStream;
import java.io.IOException;
import java.util.Arrays;

public final class Main {
    private static byte[] buildCompTable() {
        byte[] comp = new byte[256];
        for (int i = 0; i < 256; i++) {
            comp[i] = (byte) i;
        }
        String src = "ABCDGHKMNRSTUVWY";
        String dst = "TVGHCDMKNYSAABWR";
        for (int i = 0; i < src.length(); i++) {
            char c = src.charAt(i);
            byte d = (byte) dst.charAt(i);
            comp[c] = d;
            comp[c + 32] = d;
        }
        return comp;
    }

    private static void flushRevComp(BufferedOutputStream out, byte[] seq, int len, byte[] comp) throws IOException {
        if (len == 0) return;
        for (int i = 0, j = len - 1; i <= j; i++, j--) {
            byte bi = seq[i];
            byte bj = seq[j];
            seq[i] = comp[bj & 0xFF];
            seq[j] = comp[bi & 0xFF];
        }
        for (int i = 0; i < len; i += 60) {
            int chunk = Math.min(60, len - i);
            out.write(seq, i, chunk);
            out.write('\n');
        }
    }

    public static void main(String[] args) throws IOException {
        byte[] comp = buildCompTable();
        byte[] raw = System.in.readAllBytes();
        BufferedOutputStream out = new BufferedOutputStream(System.out, 65536);

        byte[] seq = new byte[Math.max(1024, Math.min(raw.length, 1 << 20))];
        int seqLen = 0;

        int n = raw.length;
        int pos = 0;
        while (pos < n) {
            int lineStart = pos;
            while (pos < n && raw[pos] != '\n') {
                pos++;
            }
            if (pos < n) pos++; // include '\n'
            int lineEnd = pos;

            if (lineStart < lineEnd && raw[lineStart] == '>') {
                flushRevComp(out, seq, seqLen, comp);
                seqLen = 0;
                out.write(raw, lineStart, lineEnd - lineStart);
            } else {
                for (int i = lineStart; i < lineEnd; i++) {
                    byte b = raw[i];
                    if (b != '\n' && b != '\r') {
                        if (seqLen == seq.length) {
                            seq = Arrays.copyOf(seq, seq.length << 1);
                        }
                        seq[seqLen++] = b;
                    }
                }
            }
        }
        flushRevComp(out, seq, seqLen, comp);
        out.flush();
    }
}
