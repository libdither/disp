package main

import (
	"bytes"
	"fmt"
	"os"
	"strconv"
)

type jKind uint8

const (
	jNull jKind = iota
	jBool
	jInt
	jStr
	jArr
	jObj
)

type jKV struct {
	key string
	val jVal
}

type jVal struct {
	kind   jKind
	bVal   bool
	iVal   int64
	sVal   string
	arrVal []jVal
	objVal []jKV
}

type parser struct {
	src []byte
	pos int
}

func (p *parser) skipWS() {
	for p.pos < len(p.src) {
		switch p.src[p.pos] {
		case ' ', '\t', '\n', '\r':
			p.pos++
		default:
			return
		}
	}
}

func (p *parser) parseValue() (jVal, bool) {
	p.skipWS()
	if p.pos >= len(p.src) {
		return jVal{}, false
	}
	switch p.src[p.pos] {
	case 'n':
		if p.pos+4 <= len(p.src) && string(p.src[p.pos:p.pos+4]) == "null" {
			p.pos += 4
			return jVal{kind: jNull}, true
		}
		return jVal{}, false
	case 't':
		if p.pos+4 <= len(p.src) && string(p.src[p.pos:p.pos+4]) == "true" {
			p.pos += 4
			return jVal{kind: jBool, bVal: true}, true
		}
		return jVal{}, false
	case 'f':
		if p.pos+5 <= len(p.src) && string(p.src[p.pos:p.pos+5]) == "false" {
			p.pos += 5
			return jVal{kind: jBool, bVal: false}, true
		}
		return jVal{}, false
	case '"':
		s, ok := p.parseString()
		if !ok {
			return jVal{}, false
		}
		return jVal{kind: jStr, sVal: s}, true
	case '[':
		return p.parseArray()
	case '{':
		return p.parseObject()
	default:
		return p.parseInt()
	}
}

func (p *parser) parseString() (string, bool) {
	if p.pos >= len(p.src) || p.src[p.pos] != '"' {
		return "", false
	}
	p.pos++
	start := p.pos
	hasEscape := false
	for p.pos < len(p.src) {
		c := p.src[p.pos]
		if c == '"' {
			if !hasEscape {
				s := string(p.src[start:p.pos])
				p.pos++
				return s, true
			}
			break
		}
		if c == '\\' {
			hasEscape = true
			p.pos += 2
			continue
		}
		p.pos++
	}
	if !hasEscape {
		return "", false
	}
	var buf []byte
	i := start
	for i < len(p.src) {
		c := p.src[i]
		if c == '"' {
			p.pos = i + 1
			return string(buf), true
		}
		if c == '\\' {
			i++
			if i >= len(p.src) {
				return "", false
			}
			switch p.src[i] {
			case '"', '\\', '/':
				buf = append(buf, p.src[i])
			case 'b':
				buf = append(buf, '\b')
			case 'f':
				buf = append(buf, '\f')
			case 'n':
				buf = append(buf, '\n')
			case 'r':
				buf = append(buf, '\r')
			case 't':
				buf = append(buf, '\t')
			default:
				return "", false
			}
			i++
			continue
		}
		buf = append(buf, c)
		i++
	}
	return "", false
}

func (p *parser) parseInt() (jVal, bool) {
	neg := false
	if p.pos < len(p.src) && p.src[p.pos] == '-' {
		neg = true
		p.pos++
	}
	start := p.pos
	var v int64
	for p.pos < len(p.src) {
		c := p.src[p.pos]
		if c < '0' || c > '9' {
			break
		}
		v = v*10 + int64(c-'0')
		p.pos++
	}
	if p.pos == start {
		return jVal{}, false
	}
	if neg {
		v = -v
	}
	return jVal{kind: jInt, iVal: v}, true
}

func (p *parser) parseArray() (jVal, bool) {
	p.pos++ // '['
	p.skipWS()
	var items []jVal
	if p.pos < len(p.src) && p.src[p.pos] == ']' {
		p.pos++
		return jVal{kind: jArr, arrVal: items}, true
	}
	for {
		v, ok := p.parseValue()
		if !ok {
			return jVal{}, false
		}
		items = append(items, v)
		p.skipWS()
		if p.pos >= len(p.src) {
			return jVal{}, false
		}
		if p.src[p.pos] == ',' {
			p.pos++
			continue
		}
		if p.src[p.pos] == ']' {
			p.pos++
			return jVal{kind: jArr, arrVal: items}, true
		}
		return jVal{}, false
	}
}

func (p *parser) parseObject() (jVal, bool) {
	p.pos++ // '{'
	p.skipWS()
	var entries []jKV
	if p.pos < len(p.src) && p.src[p.pos] == '}' {
		p.pos++
		return jVal{kind: jObj, objVal: entries}, true
	}
	for {
		p.skipWS()
		k, ok := p.parseString()
		if !ok {
			return jVal{}, false
		}
		p.skipWS()
		if p.pos >= len(p.src) || p.src[p.pos] != ':' {
			return jVal{}, false
		}
		p.pos++
		v, ok := p.parseValue()
		if !ok {
			return jVal{}, false
		}
		entries = append(entries, jKV{key: k, val: v})
		p.skipWS()
		if p.pos >= len(p.src) {
			return jVal{}, false
		}
		if p.src[p.pos] == ',' {
			p.pos++
			continue
		}
		if p.src[p.pos] == '}' {
			p.pos++
			return jVal{kind: jObj, objVal: entries}, true
		}
		return jVal{}, false
	}
}

func walk(v *jVal) (uint64, uint64) {
	switch v.kind {
	case jNull, jBool, jStr:
		return 1, 0
	case jInt:
		return 1, uint64(v.iVal)
	case jArr:
		var nodes uint64 = 1
		var sum uint64
		for i := range v.arrVal {
			cn, cs := walk(&v.arrVal[i])
			nodes += cn
			sum += cs
		}
		return nodes, sum
	case jObj:
		var nodes uint64 = 1
		var sum uint64
		for i := range v.objVal {
			cn, cs := walk(&v.objVal[i].val)
			nodes += cn
			sum += cs
		}
		return nodes, sum
	}
	return 0, 0
}

func appendEscapedString(dst []byte, s string) []byte {
	dst = append(dst, '"')
	for i := 0; i < len(s); i++ {
		c := s[i]
		switch c {
		case '"':
			dst = append(dst, '\\', '"')
		case '\\':
			dst = append(dst, '\\', '\\')
		case '\b':
			dst = append(dst, '\\', 'b')
		case '\f':
			dst = append(dst, '\\', 'f')
		case '\n':
			dst = append(dst, '\\', 'n')
		case '\r':
			dst = append(dst, '\\', 'r')
		case '\t':
			dst = append(dst, '\\', 't')
		default:
			dst = append(dst, c)
		}
	}
	return append(dst, '"')
}

func serialize(dst []byte, v *jVal) []byte {
	switch v.kind {
	case jNull:
		return append(dst, "null"...)
	case jBool:
		if v.bVal {
			return append(dst, "true"...)
		}
		return append(dst, "false"...)
	case jInt:
		return strconv.AppendInt(dst, v.iVal, 10)
	case jStr:
		return appendEscapedString(dst, v.sVal)
	case jArr:
		dst = append(dst, '[')
		for i := range v.arrVal {
			if i > 0 {
				dst = append(dst, ',')
			}
			dst = serialize(dst, &v.arrVal[i])
		}
		return append(dst, ']')
	case jObj:
		dst = append(dst, '{')
		for i := range v.objVal {
			if i > 0 {
				dst = append(dst, ',')
			}
			dst = appendEscapedString(dst, v.objVal[i].key)
			dst = append(dst, ':')
			dst = serialize(dst, &v.objVal[i].val)
		}
		return append(dst, '}')
	}
	return dst
}

func generateJSON(n int) []byte {
	buf := make([]byte, 0, n*112+32)
	buf = append(buf, `{"items":[`...)
	for i := 0; i < n; i++ {
		if i > 0 {
			buf = append(buf, ',')
		}
		buf = append(buf, `{"id":`...)
		buf = strconv.AppendInt(buf, int64(i), 10)
		if i%2 == 0 {
			buf = append(buf, `,"active":true,"name":"item_`...)
		} else {
			buf = append(buf, `,"active":false,"name":"item_`...)
		}
		buf = strconv.AppendInt(buf, int64(i), 10)
		buf = append(buf, `","tags":[`...)
		buf = strconv.AppendInt(buf, int64(i%7), 10)
		buf = append(buf, ',')
		buf = strconv.AppendInt(buf, int64((i+1)%7), 10)
		buf = append(buf, ',')
		buf = strconv.AppendInt(buf, int64((i+2)%7), 10)
		buf = append(buf, `],"meta":{"score":`...)
		buf = strconv.AppendInt(buf, int64((i*37+11)%10000), 10)
		buf = append(buf, `,"opt":`...)
		if i%5 == 0 {
			buf = append(buf, "null}}"...)
		} else {
			buf = strconv.AppendInt(buf, int64((i*17+3)%1000), 10)
			buf = append(buf, "}}"...)
		}
	}
	buf = append(buf, `],"count":`...)
	buf = strconv.AppendInt(buf, int64(n), 10)
	buf = append(buf, '}')
	return buf
}

func fnv1a64(data []byte) uint64 {
	var h uint64 = 0xCBF29CE484222325
	const prime uint64 = 1099511628211
	for _, b := range data {
		h ^= uint64(b)
		h *= prime
	}
	return h
}

func main() {
	n := 50
	if len(os.Args) > 1 && os.Args[1] != "" {
		if v, err := strconv.Atoi(os.Args[1]); err == nil && v >= 0 {
			n = v
		}
	}

	s := generateJSON(n)
	p := parser{src: s}
	ast, ok := p.parseValue()
	if !ok {
		os.Exit(1)
	}
	p.skipWS()
	if p.pos != len(p.src) {
		os.Exit(1)
	}

	nodeCount, intSum := walk(&ast)
	s2 := serialize(make([]byte, 0, len(s)), &ast)
	if !bytes.Equal(s2, s) {
		os.Exit(1)
	}

	hash := fnv1a64(s2)
	fmt.Printf("%d %d %d %016x\n", len(s2), nodeCount, intSum, hash)
}
