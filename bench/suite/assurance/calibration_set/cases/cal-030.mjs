import fs from 'node:fs';
const text = fs.readFileSync(0, 'utf8');
const out = text.split('\n').map(l => l.split('').reverse().join('')).join('\n');
process.stdout.write(out + '\n');
