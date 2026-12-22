// SPDX-License-Identifier: Apache-2.0
// Package netproxy provides a UNIX socket TCP proxy with domain allowlisting.
//
// Used by the VM builder to restrict network access: QEMU's guestfwd routes
// guest connections through this filter, which only allows connections to
// domains listed in the allowlist file.
package netproxy

import (
	"bufio"
	"bytes"
	"fmt"
	"io"
	"net"
	"os"
	"strings"
	"sync"
)

// AllowEntry represents one allowed destination.
type AllowEntry struct {
	Host string
	Port string
}

// Filter listens on a UNIX socket and proxies TCP connections to allowed destinations.
type Filter struct {
	SocketPath string
	Allowed    []AllowEntry
	// DialFn overrides net.Dial for testing. If nil, net.Dial is used.
	DialFn   func(network, addr string) (net.Conn, error)
	listener net.Listener
	wg       sync.WaitGroup
}

// ParseAllowlist reads a policy file with lines like "ALLOW cache.nixos.org 443".
// Blank lines and lines starting with # are ignored.
func ParseAllowlist(path string) ([]AllowEntry, error) {
	f, err := os.Open(path)
	if err != nil {
		return nil, fmt.Errorf("open allowlist: %w", err)
	}
	defer f.Close()

	var entries []AllowEntry
	scanner := bufio.NewScanner(f)
	for scanner.Scan() {
		line := strings.TrimSpace(scanner.Text())
		if line == "" || strings.HasPrefix(line, "#") {
			continue
		}
		fields := strings.Fields(line)
		if len(fields) >= 3 && strings.ToUpper(fields[0]) == "ALLOW" {
			entries = append(entries, AllowEntry{Host: fields[1], Port: fields[2]})
		}
	}
	if err := scanner.Err(); err != nil {
		return nil, fmt.Errorf("read allowlist: %w", err)
	}
	return entries, nil
}

// Start begins listening on the UNIX socket. Connections are proxied to
// the first allowed entry (for single-destination use like cache.nixos.org).
// Call Stop to shut down.
func (f *Filter) Start() error {
	os.Remove(f.SocketPath)

	ln, err := net.Listen("unix", f.SocketPath)
	if err != nil {
		return fmt.Errorf("listen on %s: %w", f.SocketPath, err)
	}
	if err := os.Chmod(f.SocketPath, 0o700); err != nil {
		ln.Close()
		return fmt.Errorf("chmod socket: %w", err)
	}
	f.listener = ln

	f.wg.Add(1)
	go func() {
		defer f.wg.Done()
		for {
			conn, err := ln.Accept()
			if err != nil {
				return // listener closed
			}
			f.wg.Add(1)
			go func() {
				defer f.wg.Done()
				f.handleConn(conn)
			}()
		}
	}()
	return nil
}

// Stop shuts down the filter and waits for connections to drain.
func (f *Filter) Stop() {
	if f.listener != nil {
		f.listener.Close()
	}
	os.Remove(f.SocketPath)
	f.wg.Wait()
}

// replayConn wraps a net.Conn and prepends already-read bytes back into the
// read stream so that the TLS ClientHello bytes consumed by peekSNI are not
// lost when the connection is handed off to the bidirectional proxy.
type replayConn struct {
	net.Conn
	r io.Reader // io.MultiReader(bytes.NewReader(peeked), conn)
}

func (c *replayConn) Read(b []byte) (int, error) {
	return c.r.Read(b)
}

// peekSNI reads up to 4096 bytes from conn, attempts to parse a TLS
// ClientHello, and returns the SNI hostname (empty string if not TLS or not
// found).  It always returns a replacement conn that replays the peeked bytes
// before the remainder of the stream, so callers must use the returned conn
// instead of the original.
func peekSNI(conn net.Conn) (string, net.Conn, error) {
	buf := make([]byte, 4096)
	n, err := conn.Read(buf)
	if err != nil && n == 0 {
		return "", conn, err
	}

	peeked := &replayConn{
		Conn: conn,
		r:    io.MultiReader(bytes.NewReader(buf[:n]), conn),
	}

	sni := extractSNI(buf[:n])
	return sni, peeked, nil
}

// extractSNI parses a TLS ClientHello record and returns the SNI hostname.
// Returns empty string if buf is not a TLS ClientHello or SNI is not present.
// Offset-out-of-bounds conditions are handled gracefully (return "").
func extractSNI(buf []byte) string {
	if !isClientHello(buf) {
		return ""
	}
	off, extsEnd, ok := extensionsBounds(buf)
	if !ok {
		return ""
	}

	// Walk extensions
	for off+4 <= extsEnd {
		extType := uint16(buf[off])<<8 | uint16(buf[off+1])
		extLen := int(buf[off+2])<<8 | int(buf[off+3])
		off += 4
		if off+extLen > extsEnd {
			return ""
		}
		if extType == 0x0000 { // SNI extension
			return hostName(buf[off : off+extLen])
		}
		off += extLen
	}

	return ""
}

// isClientHello reports whether buf holds a whole TLS record with a whole
// ClientHello in it.
func isClientHello(buf []byte) bool {
	// Minimum viable TLS record header: 5 bytes.  Byte 0: ContentType must
	// be 0x16 (handshake)
	if len(buf) < 5 || buf[0] != 0x16 {
		return false
	}
	// Bytes 3–4: record length
	recordLen := int(buf[3])<<8 | int(buf[4])
	if len(buf) < 5+recordLen {
		return false
	}

	// Handshake header starts at offset 5
	// Byte 5: HandshakeType must be 0x01 (ClientHello)
	if len(buf) < 6 || buf[5] != 0x01 {
		return false
	}
	// Bytes 6–8: handshake body length (3-byte big-endian)
	if len(buf) < 9 {
		return false
	}
	hsBodyLen := int(buf[6])<<16 | int(buf[7])<<8 | int(buf[8])
	return len(buf) >= 9+hsBodyLen
}

// extensionsBounds skips the fixed and variable fields of the ClientHello body
// and returns where its extensions start and end.
func extensionsBounds(buf []byte) (start, end int, ok bool) {
	// ClientHello body starts at offset 9
	// Bytes 9–10: client_version (skip)
	// Bytes 11–42: random (32 bytes, skip)
	// Byte 43: session_id length
	off := 9
	off += 2  // client_version
	off += 32 // random
	if off >= len(buf) {
		return 0, 0, false
	}
	sidLen := int(buf[off])
	off++
	off += sidLen // session_id

	// cipher_suites length (2 bytes)
	if off+2 > len(buf) {
		return 0, 0, false
	}
	csLen := int(buf[off])<<8 | int(buf[off+1])
	off += 2
	off += csLen // cipher_suites

	// compression_methods length (1 byte)
	if off+1 > len(buf) {
		return 0, 0, false
	}
	compLen := int(buf[off])
	off++
	off += compLen // compression_methods

	// extensions length (2 bytes)
	if off+2 > len(buf) {
		return 0, 0, false
	}
	extsLen := int(buf[off])<<8 | int(buf[off+1])
	off += 2

	return off, off + extsLen, off+extsLen <= len(buf)
}

// hostName reads the host_name of a server_name extension.
func hostName(d []byte) string {
	// data[0–1]: ServerNameList length
	// data[2]: name_type (0x00 = host_name)
	// data[3–4]: name length
	// data[5...]: hostname bytes
	if len(d) < 5 || d[2] != 0x00 {
		return ""
	}
	nameLen := int(d[3])<<8 | int(d[4])
	if 5+nameLen > len(d) {
		return ""
	}
	return string(d[5 : 5+nameLen])
}

func (f *Filter) handleConn(guest net.Conn) {
	defer guest.Close()

	if len(f.Allowed) == 0 {
		return // deny all
	}

	// Peek the first bytes to distinguish an HTTP CONNECT proxy request
	// from a raw TLS stream.  Nix/curl use HTTPS_PROXY and therefore speak
	// CONNECT; other clients may pass raw TLS with an SNI hostname.
	// The CONNECT branch must get the raw connection: it already holds the
	// peeked bytes and positions the relay itself (see handleConnect).
	buf := make([]byte, 4096)
	n, err := guest.Read(buf)
	if err != nil && n == 0 {
		return
	}
	head := buf[:n]

	if isConnectRequest(head) {
		f.handleConnect(guest, head)
		return
	}

	f.handleRawStream(guest, head)
}

// handleRawStream routes a stream that is not an HTTP CONNECT request.
func (f *Filter) handleRawStream(guest net.Conn, head []byte) {
	sni := extractSNI(head)
	// A raw stream loses nothing of what was peeked.
	guest = &replayConn{Conn: guest, r: io.MultiReader(bytes.NewReader(head), guest)}

	dest := f.destination(sni)
	addr := net.JoinHostPort(dest.Host, dest.Port)
	fmt.Fprintf(os.Stderr, "netproxy: routing connection to %s (SNI=%q)\n", addr, sni)
	upstream, err := f.dial("tcp", addr)
	if err != nil {
		return
	}
	defer upstream.Close()

	relay(upstream, guest, guest)
}

// destination picks the SNI match first and falls back to the first entry.
func (f *Filter) destination(sni string) AllowEntry {
	if sni != "" {
		for _, e := range f.Allowed {
			if e.Host == sni {
				return e
			}
		}
	}
	return f.Allowed[0]
}

func (f *Filter) dial(network, addr string) (net.Conn, error) {
	if f.DialFn != nil {
		return f.DialFn(network, addr)
	}
	return net.Dial(network, addr)
}

// relay proxies in both directions until one of them ends; fromGuest is what
// goes upstream.
func relay(upstream, guest net.Conn, fromGuest io.Reader) {
	done := make(chan struct{}, 2)
	go func() { io.Copy(upstream, fromGuest); done <- struct{}{} }()
	go func() { io.Copy(guest, upstream); done <- struct{}{} }()
	<-done
}

// isConnectRequest reports whether the first bytes are an HTTP CONNECT.
func isConnectRequest(head []byte) bool {
	return len(head) >= 8 && string(head[:8]) == "CONNECT "
}

// handleConnect serves an HTTP CONNECT request.  Only allowlisted
// host:port pairs are permitted; everything else is denied.  first is what
// the caller already read from guest.  The tunnel starts at the first byte
// after the request's header block: the CONNECT request itself must never
// reach the TLS server.  (It used to: the request was re-read from a replay
// reader, the server saw it in place of the ClientHello and answered with a
// decode_error alert — "SSL connect error ... tlsv1 alert decode error",
// the first real use of the restricted builder path, M40.74.)
func (f *Filter) handleConnect(guest net.Conn, first []byte) {
	request, ok := readRequestHeaders(guest, first)
	if !ok {
		return
	}
	stream := io.MultiReader(bytes.NewReader(request[bytes.Index(request, []byte("\r\n\r\n"))+4:]), guest)

	host, port, ok := connectTarget(request)
	if !ok {
		return
	}
	if !f.allows(host, port) {
		fmt.Fprintf(os.Stderr, "netproxy: denied CONNECT %s:%s\n", host, port)
		io.WriteString(guest, "HTTP/1.1 403 Forbidden\r\nContent-Length: 0\r\n\r\n")
		return
	}

	upstream, err := f.dial("tcp", net.JoinHostPort(host, port))
	if err != nil {
		return
	}
	defer upstream.Close()
	if _, err := io.WriteString(guest, "HTTP/1.1 200 Connection Established\r\n\r\n"); err != nil {
		return
	}
	fmt.Fprintf(os.Stderr, "netproxy: CONNECT %s:%s allowed\n", host, port)

	relay(upstream, guest, stream)
}

// readRequestHeaders reads until the end of the request headers (bounded).
func readRequestHeaders(guest net.Conn, first []byte) ([]byte, bool) {
	request := append([]byte(nil), first...)
	for !bytes.Contains(request, []byte("\r\n\r\n")) {
		if len(request) > 16*1024 {
			return nil, false
		}
		tmp := make([]byte, 2048)
		n, err := guest.Read(tmp)
		if err != nil {
			return nil, false
		}
		request = append(request, tmp[:n]...)
	}
	return request, true
}

// connectTarget parses the request line of a CONNECT request.
func connectTarget(request []byte) (host, port string, ok bool) {
	line, _, ok := strings.Cut(string(request), "\r\n")
	if !ok {
		return "", "", false
	}
	fields := strings.Fields(line)
	if len(fields) < 2 || fields[0] != "CONNECT" {
		return "", "", false
	}
	host, port, err := net.SplitHostPort(fields[1])
	if err != nil {
		return "", "", false
	}
	// Normalise the default HTTPS port.
	if port == "" {
		port = "443"
	}
	return host, port, true
}

func (f *Filter) allows(host, port string) bool {
	for _, e := range f.Allowed {
		if e.Host == host && e.Port == port {
			return true
		}
	}
	return false
}
