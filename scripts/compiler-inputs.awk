# Follow simple literal imports. Emit nothing until the entire walk succeeds.
function add(path) {
    if (!(path in seen)) { seen[path] = 1; queue[++count] = path }
}

function scan(line, dir,    token, head, base, dep) {
    if (line ~ /^[[:space:]]*#syntax/ || line ~ /'\\?"'/) exit 1
    # Ordinary string literals are common. An unmatched quote can span lines.
    if (line !~ /use|\/[/*]/) {
        if (gsub(/"/, "", line) % 2) exit 1
        return
    }
    while (match(line, /\/\/|\/\*|"[^"]*"|"|use/)) {
        token = substr(line, RSTART, RLENGTH)
        head = substr(line, 1, RSTART - 1)
        line = substr(line, RSTART + RLENGTH)
        if (token == "//") return
        if (token == "/*" || token == "\"") exit 1
        if (token != "use" || head ~ /[a-zA-Z_]$/ || line ~ /^[a-zA-Z_0-9]/) continue
        if (!match(line, /^[ \t\r]*(raw[ \t\r]*)?"[^"]*"/)) exit 1
        dep = substr(line, 1, RLENGTH - 1)
        sub(/^[^"]*"/, "", dep)
        if (dep ~ /^(lib|core)\// || dep ~ /^\//) exit 1
        base = dir
        while (sub(/^\.\.\//, "", dep)) {
            if (!sub(/[^/]+\/$/, "", base)) exit 1
        }
        sub(/^\.\//, "", dep)
        add(base dep)
    }
}

BEGIN {
    for (i = 1; i < ARGC; i++) add(ARGV[i])
    ARGC = 1
}
{ files[$0] = 1 }
END {
    for (i = 1; i <= count; i++) {
        file = queue[i]
        if (!(file in files)) exit 1
        dir = file
        sub(/[^/]*$/, "", dir)
        while ((status = getline line < file) > 0) {
            if (line ~ /use|"|\/\*|#syntax/) scan(line, dir)
        }
        if (status < 0) exit 1
        close(file)
    }
    for (file in seen) printf "%s%c", file, 0
}
