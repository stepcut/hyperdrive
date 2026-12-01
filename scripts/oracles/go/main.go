// An oracle for scripts/differential-http1: Go's net/http request
// reader. For each connection input on stdin (a 4-octet big-endian
// length, then the octets) it prints one line: how the input ended
// (waiting, closed, rejected), then a tab and method:target:body in hex
// for each request it read in full, tab-separated.
package main

import (
	"bufio"
	"bytes"
	"encoding/binary"
	"encoding/hex"
	"errors"
	"fmt"
	"io"
	"net/http"
	"os"
	"strings"
)

func run(data []byte) string {
	br := bufio.NewReader(bytes.NewReader(data))
	end := "waiting"
	var msgs []string
	for {
		if _, err := br.Peek(1); err != nil {
			break
		}
		req, err := http.ReadRequest(br)
		if err != nil {
			if errors.Is(err, io.EOF) || errors.Is(err, io.ErrUnexpectedEOF) {
				end = "waiting"
			} else {
				end = "rejected"
			}
			break
		}
		body, err := io.ReadAll(req.Body)
		if err != nil {
			if errors.Is(err, io.ErrUnexpectedEOF) {
				end = "waiting"
			} else {
				end = "rejected"
			}
			break
		}
		msgs = append(msgs, hex.EncodeToString([]byte(req.Method))+":"+hex.EncodeToString([]byte(req.RequestURI))+":"+hex.EncodeToString(body))
		if req.Close {
			end = "closed"
			break
		}
	}
	return strings.Join(append([]string{end}, msgs...), "\t")
}

func main() {
	in := bufio.NewReader(os.Stdin)
	out := bufio.NewWriter(os.Stdout)
	for {
		var n uint32
		if err := binary.Read(in, binary.BigEndian, &n); err != nil {
			out.Flush()
			return
		}
		buf := make([]byte, n)
		if _, err := io.ReadFull(in, buf); err != nil {
			out.Flush()
			return
		}
		fmt.Fprintln(out, run(buf))
		out.Flush()
	}
}
