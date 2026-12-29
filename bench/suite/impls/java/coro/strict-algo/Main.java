import java.io.BufferedOutputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;

public final class Main {
    private static final class Stage {
        final int prime;
        Stage next;

        Stage(int prime) {
            this.prime = prime;
        }
    }

    public static void main(String[] args) throws IOException {
        int n = 100;
        if (args.length > 0 && !args[0].isEmpty()) {
            try {
                int v = Integer.parseInt(args[0]);
                if (v >= 0) n = v;
            } catch (NumberFormatException ignored) {
            }
        }
        if (n <= 0) {
            return;
        }

        Stage head = null;
        Stage tail = null;
        int found = 0;
        int cand = 2;

        StringBuilder sb = new StringBuilder(n * 6);
        while (found < n) {
            boolean passed = true;
            for (Stage s = head; s != null; s = s.next) {
                if (cand % s.prime == 0) {
                    passed = false;
                    break;
                }
            }
            if (passed) {
                sb.append(cand).append('\n');
                Stage node = new Stage(cand);
                if (tail != null) {
                    tail.next = node;
                } else {
                    head = node;
                }
                tail = node;
                found++;
            }
            cand++;
        }

        BufferedOutputStream out = new BufferedOutputStream(System.out, 65536);
        out.write(sb.toString().getBytes(StandardCharsets.US_ASCII));
        out.flush();
    }
}
