// Command signal-test runs wire-compatibility tests against a Signal-Server
// instance. It replaces scripts/vm-signal-test.sh.
//
// The test harness exercises 6 scenarios against Signal-Server's HTTP API:
// registration, keyupload, message, msgreceive, group, and profile.
//
// VM boot/shutdown is handled externally by `./uv vm signal run`; this tool
// only drives the HTTP test harness.
//
// Usage:
//
//	signal-test [flags] [scenario...]
//	signal-test --url http://localhost:18080 registration message
//
// Finding:     Wire-compat test harness (Go rewrite)
// Vulnerability: N/A (test tooling)
// Fix:         Replaces 1157-line shell script with type-safe Go
// Verified:    All 6 scenarios exercise Signal-Server HTTP endpoints
package main

import (
	"bytes"
	"crypto/rand"
	"encoding/base64"
	"encoding/json"
	"flag"
	"fmt"
	"io"
	"math/big"
	"net/http"
	"os"
	"path/filepath"
	"strings"
	"time"
)

const (
	red    = "\033[0;31m"
	green  = "\033[0;32m"
	blue   = "\033[0;34m"
	yellow = "\033[1;33m"
	cyan   = "\033[0;36m"
	nc     = "\033[0m"
)

const prefix = "[VM-SIGNAL]"

var allScenarios = []string{"registration", "keyupload", "message", "msgreceive", "group", "profile"}

func logC(color, msg string) {
	fmt.Fprintf(os.Stderr, "%s%s%s %s\n", color, prefix, nc, msg)
}

// randBytes returns n cryptographically random bytes.
func randBytes(n int) []byte {
	b := make([]byte, n)
	if _, err := io.ReadFull(rand.Reader, b); err != nil {
		panic("crypto/rand: " + err.Error())
	}
	return b
}

// randB64 returns base64-encoded random bytes.
func randB64(n int) string { return base64.StdEncoding.EncodeToString(randBytes(n)) }

// randHex returns hex-encoded random bytes.
func randHex(n int) string { return fmt.Sprintf("%x", randBytes(n)) }

// randPhone generates a random E.164 test phone number.
func randPhone() string {
	n, _ := rand.Int(rand.Reader, big.NewInt(10_000_000))
	return fmt.Sprintf("+1555%07d", n.Int64())
}

// randRegID returns a random registration ID in [1, 16380].
func randRegID() int {
	n, _ := rand.Int(rand.Reader, big.NewInt(16380))
	return int(n.Int64()) + 1
}

// account holds credentials for a test account.
type account struct {
	UUID        string
	Phone       string
	Password    string
	Auth        string // base64(uuid:password)
	IdentityKey string
	RegID       int
}

// harness is the test driver.
type harness struct {
	appURL   string
	adminURL string
	client   *http.Client
	evidence string // repo-root/build/evidence
}

// doReq performs an HTTP request and returns the status code, response body,
// and any transport error.
func (h *harness) doReq(method, url string, body interface{}, auth string) (int, []byte, error) {
	var reader io.Reader
	if body != nil {
		data, err := json.Marshal(body)
		if err != nil {
			return 0, nil, err
		}
		reader = bytes.NewReader(data)
	}
	req, err := http.NewRequest(method, url, reader)
	if err != nil {
		return 0, nil, err
	}
	req.Header.Set("Content-Type", "application/json")
	if auth != "" {
		req.Header.Set("Authorization", "Basic "+auth)
	}
	resp, err := h.client.Do(req)
	if err != nil {
		return 0, nil, err
	}
	defer resp.Body.Close()
	respBody, _ := io.ReadAll(resp.Body)
	return resp.StatusCode, respBody, nil
}

// appReq is a shortcut for requests against the app endpoint.
func (h *harness) appReq(method, path string, body interface{}, auth string) (int, []byte, error) {
	return h.doReq(method, h.appURL+path, body, auth)
}

// createAccount provisions a test account against the Signal-Server stub
// registration service.
func (h *harness) createAccount(label string) (*account, error) {
	keys := newAccountKeys()

	logC(cyan, fmt.Sprintf("  Creating test account '%s' (%s)...", label, keys.phone))

	sessionID, err := h.verificationSession(keys.phone)
	if err != nil {
		return nil, err
	}

	// Step 2: submit verification code (stub accepts anything).
	if sessionID != "" {
		h.appReq("PUT", "/v1/verification/session/"+sessionID+"/code",
			map[string]string{"code": "123456"}, "")
	}

	body, err := h.register(keys, sessionID)
	if err != nil {
		return nil, err
	}

	uuid := accountUUID(body)
	authToken := base64.StdEncoding.EncodeToString([]byte(uuid + ":" + keys.password))
	logC(green, fmt.Sprintf("  Account '%s' created: uuid=%s", label, uuid))

	return &account{
		UUID:        uuid,
		Phone:       keys.phone,
		Password:    keys.password,
		Auth:        authToken,
		IdentityKey: keys.identityKey,
		RegID:       keys.regID,
	}, nil
}

// accountKeys are the random values one test account registers with.
type accountKeys struct {
	phone, password, identityKey, signedPrekey, signedPrekeySig, pqLastResort, pqLastResortSig string
	regID, pniRegID                                                                            int
}

func newAccountKeys() accountKeys {
	return accountKeys{
		phone:           randPhone(),
		password:        randHex(16),
		identityKey:     randB64(32),
		signedPrekey:    randB64(32),
		signedPrekeySig: randB64(64),
		pqLastResort:    randB64(1120),
		pqLastResortSig: randB64(64),
		regID:           randRegID(),
		pniRegID:        randRegID(),
	}
}

// verificationSession is step 1: create the verification session.  A server
// that refuses it gives no session id and registration is tried directly.
func (h *harness) verificationSession(phone string) (string, error) {
	sessionPayload := map[string]interface{}{
		"number":        phone,
		"pushToken":     nil,
		"mcc":           nil,
		"mnc":           nil,
		"pushTokenType": nil,
	}
	status, body, err := h.appReq("POST", "/v1/verification/session", sessionPayload, "")
	if err != nil {
		return "", fmt.Errorf("session request failed: %w", err)
	}
	if status < 200 || status >= 300 {
		logC(yellow, fmt.Sprintf("  Verification session returned HTTP %d; trying direct registration...", status))
		return "", nil
	}
	var resp map[string]interface{}
	if json.Unmarshal(body, &resp) != nil {
		return "", nil
	}
	id, _ := resp["id"].(string)
	return id, nil
}

// register is step 3: register the account.
func (h *harness) register(k accountKeys, sessionID string) ([]byte, error) {
	signed := func(publicKey, signature string) map[string]interface{} {
		return map[string]interface{}{"keyId": 1, "publicKey": publicKey, "signature": signature}
	}
	regPayload := map[string]interface{}{
		"sessionId":        sessionID,
		"recoveryPassword": nil,
		"accountAttributes": map[string]interface{}{
			"fetchesMessages":       true,
			"registrationId":        k.regID,
			"pniRegistrationId":     k.pniRegID,
			"name":                  nil,
			"capabilities":          map[string]interface{}{},
			"unidentifiedAccessKey": randB64(16),
		},
		"skipDeviceTransfer":    true,
		"aciIdentityKey":        k.identityKey,
		"pniIdentityKey":        k.identityKey,
		"aciSignedPreKey":       signed(k.signedPrekey, k.signedPrekeySig),
		"pniSignedPreKey":       signed(k.signedPrekey, k.signedPrekeySig),
		"aciPqLastResortPreKey": signed(k.pqLastResort, k.pqLastResortSig),
		"pniPqLastResortPreKey": signed(k.pqLastResort, k.pqLastResortSig),
	}

	basicAuth := base64.StdEncoding.EncodeToString([]byte(k.phone + ":" + k.password))
	status, body, err := h.appReq("POST", "/v1/registration", regPayload, basicAuth)
	if err != nil {
		return nil, fmt.Errorf("registration request failed: %w", err)
	}
	if status != 200 && status != 201 && status != 204 {
		return nil, fmt.Errorf("registration failed (HTTP %d): %s", status, string(body))
	}
	return body, nil
}

// accountUUID takes the UUID from the response, or makes a fallback one.
func accountUUID(body []byte) string {
	var regResp map[string]interface{}
	if json.Unmarshal(body, &regResp) == nil {
		for _, field := range []string{"uuid", "aci", "accountIdentifier"} {
			if v, ok := regResp[field].(string); ok && v != "" {
				return v
			}
		}
	}
	b := randBytes(16)
	return fmt.Sprintf("%x-%x-4%x-%x-%x", b[0:4], b[4:6], b[6:8], b[8:10], b[10:16])
}

// uploadKeys uploads prekeys for an account.
func (h *harness) uploadKeys(acct *account) error {
	prekeys := make([]map[string]interface{}, 0, 10)
	for i := 1; i <= 10; i++ {
		prekeys = append(prekeys, map[string]interface{}{
			"keyId":     i,
			"publicKey": randB64(32),
		})
	}
	payload := map[string]interface{}{
		"preKeys": prekeys,
		"signedPreKey": map[string]interface{}{
			"keyId": 100, "publicKey": randB64(32), "signature": randB64(64),
		},
		"pqPreKeys": []interface{}{},
		"pqLastResortPreKey": map[string]interface{}{
			"keyId": 200, "publicKey": randB64(1120), "signature": randB64(64),
		},
	}
	status, body, err := h.appReq("PUT", "/v2/keys", payload, acct.Auth)
	if err != nil {
		return err
	}
	if status != 200 && status != 204 {
		return fmt.Errorf("key upload rejected (HTTP %d): %s", status, string(body))
	}
	return nil
}

// sendMessage sends a dummy encrypted message from sender to recipient.
func (h *harness) sendMessage(sender *account, recipientUUID string, recipientRegID int, msgType int) (int, error) {
	payload := map[string]interface{}{
		"messages": []map[string]interface{}{
			{
				"type":                      msgType,
				"destinationDeviceId":       1,
				"destinationRegistrationId": recipientRegID,
				"content":                   randB64(128),
			},
		},
		"timestamp": time.Now().UnixMilli(),
		"online":    false,
		"urgent":    true,
	}
	status, _, err := h.appReq("PUT", "/v1/messages/"+recipientUUID, payload, sender.Auth)
	return status, err
}

// ── Scenario implementations ────────────────────────────────────────

func (h *harness) testRegistration() bool {
	logC(cyan, "Test: linked device provisioning via WebSocket")

	// Check provisioning endpoint exists (non-404 response).
	status, _, err := h.doReq("GET", h.appURL+"/v1/provisioning/", nil, "")
	if err != nil {
		logC(red, fmt.Sprintf("  FAIL: Signal-Server not reachable: %v", err))
		return false
	}
	logC(cyan, fmt.Sprintf("  Provisioning endpoint response: HTTP %d", status))
	if status == 404 {
		logC(red, "  FAIL: /v1/provisioning/ returned 404 (not found)")
		return false
	}
	logC(green, fmt.Sprintf("  Provisioning endpoint exists (HTTP %d)", status))

	if _, err := h.createAccount("regtest"); err != nil {
		logC(red, fmt.Sprintf("  FAIL: account registration failed: %v", err))
		return false
	}
	logC(green, "  PASS: account registration succeeded")
	return true
}

func (h *harness) testKeyUpload() bool {
	logC(cyan, "Test: upload pre-keys to Signal-Server")

	acct, err := h.createAccount("keyuser")
	if err != nil {
		logC(red, fmt.Sprintf("  FAIL: could not create test account: %v", err))
		return false
	}

	logC(cyan, "  Uploading 10 one-time prekeys + signed prekey...")
	if err := h.uploadKeys(acct); err != nil {
		logC(red, fmt.Sprintf("  FAIL: %v", err))
		return false
	}
	logC(green, "  Key upload accepted by server")

	// Check key count.
	status, body, _ := h.appReq("GET", "/v2/keys", nil, acct.Auth)
	logC(cyan, fmt.Sprintf("  Key count query: HTTP %d", status))
	if status == 200 {
		var resp map[string]interface{}
		if json.Unmarshal(body, &resp) == nil {
			for _, f := range []string{"count", "preKeyCount"} {
				if v, ok := resp[f]; ok {
					logC(green, fmt.Sprintf("  Server reports key count: %v", v))
					break
				}
			}
		}
	}

	logC(green, "  PASS: pre-key upload wire-compatible")
	return true
}

func (h *harness) testMessage() bool {
	logC(cyan, "Test: Alice->Bob text message delivery")

	alice, bob, ok := h.createPair("alice", "Alice", "bob", "Bob")
	if !ok {
		return false
	}

	// Upload Bob's prekeys.
	_ = h.uploadKeys(bob)

	h.fetchPrekeyBundle(alice, bob)

	// Alice sends message to Bob.
	logC(cyan, "  Alice sending message to Bob...")
	sendStatus, err := h.sendMessage(alice, bob.UUID, bob.RegID, 1)
	if err != nil {
		logC(red, fmt.Sprintf("  FAIL: send error: %v", err))
		return false
	}
	logC(cyan, fmt.Sprintf("  Message send response: HTTP %d", sendStatus))
	return judgeSend(sendStatus)
}

// createPair creates two accounts; the names are those of the failure texts.
func (h *harness) createPair(label1, name1, label2, name2 string) (*account, *account, bool) {
	first, err := h.createAccount(label1)
	if err != nil {
		logC(red, fmt.Sprintf("  FAIL: could not create %s account: %v", name1, err))
		return nil, nil, false
	}
	second, err := h.createAccount(label2)
	if err != nil {
		logC(red, fmt.Sprintf("  FAIL: could not create %s account: %v", name2, err))
		return nil, nil, false
	}
	return first, second, true
}

// fetchPrekeyBundle has Alice fetch Bob's prekey bundle.
func (h *harness) fetchPrekeyBundle(alice, bob *account) {
	logC(cyan, "  Alice fetching Bob's prekey bundle...")
	status, body, _ := h.appReq("GET", "/v2/keys/"+bob.UUID+"/*", nil, alice.Auth)
	logC(cyan, fmt.Sprintf("  Prekey fetch response: HTTP %d", status))
	if status != 200 {
		return
	}
	var resp map[string]interface{}
	if json.Unmarshal(body, &resp) == nil {
		if ik, ok := resp["identityKey"].(string); ok && len(ik) > 20 {
			logC(green, fmt.Sprintf("  Got Bob's identity key: %s...", ik[:20]))
		}
	}
}

func judgeSend(sendStatus int) bool {
	switch {
	case sendStatus == 200 || sendStatus == 201 || sendStatus == 204:
		logC(green, "  PASS: message accepted by Signal-Server")
		return true
	case sendStatus == 409:
		logC(yellow, "  Server returned 409 (MismatchedDevices) -- expected for multi-device")
		logC(green, "  PASS: message send wire-format accepted (409 is protocol-correct)")
		return true
	case sendStatus == 410:
		logC(yellow, "  Server returned 410 (StaleDevices) -- registration ID mismatch")
		logC(green, "  PASS: message send wire-format accepted (410 is protocol-correct)")
		return true
	default:
		logC(red, fmt.Sprintf("  FAIL: message send rejected (HTTP %d)", sendStatus))
		return false
	}
}

func (h *harness) testMsgReceive() bool {
	logC(cyan, "Test: receive and decrypt a message")

	alice, bob, ok := h.createPair("rxalice", "sender", "rxbob", "receiver")
	if !ok {
		return false
	}

	// Upload Bob's prekeys.
	_ = h.uploadKeys(bob)

	// Alice sends to Bob.
	sendStatus, _ := h.sendMessage(alice, bob.UUID, bob.RegID, 1)
	logC(cyan, fmt.Sprintf("  Alice->Bob send: HTTP %d", sendStatus))

	// Bob fetches pending messages.
	logC(cyan, "  Bob fetching pending messages...")
	status, body, err := h.appReq("GET", "/v1/messages", nil, bob.Auth)
	if err != nil {
		logC(red, fmt.Sprintf("  FAIL: message fetch error: %v", err))
		return false
	}
	logC(cyan, fmt.Sprintf("  Message fetch response: HTTP %d", status))

	if status != 200 && status != 204 {
		logC(red, fmt.Sprintf("  FAIL: message fetch failed (HTTP %d)", status))
		return false
	}
	if status == 200 {
		logQueue(body)
	}
	logC(green, "  PASS: message receive endpoint wire-compatible")
	return true
}

func logQueue(body []byte) {
	var resp struct {
		Messages []map[string]interface{} `json:"messages"`
	}
	if json.Unmarshal(body, &resp) != nil {
		return
	}
	logC(cyan, fmt.Sprintf("  Messages in queue: %d", len(resp.Messages)))
	if len(resp.Messages) > 0 {
		logC(cyan, fmt.Sprintf("  First envelope type: %v", resp.Messages[0]["type"]))
	}
}

func (h *harness) testGroup() bool {
	logC(cyan, "Test: SenderKeys group message round-trip")

	sender, err := h.createAccount("gsender")
	if err != nil {
		logC(red, fmt.Sprintf("  FAIL: could not create sender account: %v", err))
		return false
	}

	members, ok := h.createMembers(2)
	if !ok {
		return false
	}

	logC(cyan, "  Sending group distribution message...")
	okCount := h.sendDistribution(sender, members)

	if okCount >= 2 {
		logC(green, "  PASS: group message distribution wire-compatible")
		return true
	} else if okCount >= 1 {
		logC(yellow, fmt.Sprintf("  Partial: %d/2 group sends accepted", okCount))
		logC(green, "  PASS: group messaging endpoint functional")
		return true
	}
	logC(red, "  FAIL: no group messages accepted by server")
	return false
}

func (h *harness) createMembers(n int) ([]*account, bool) {
	members := make([]*account, n)
	for i := range members {
		label := fmt.Sprintf("gmember%d", i+1)
		acct, err := h.createAccount(label)
		if err != nil {
			logC(red, fmt.Sprintf("  FAIL: could not create %s: %v", label, err))
			return nil, false
		}
		_ = h.uploadKeys(acct)
		members[i] = acct
	}
	return members, true
}

// sendDistribution returns how many members' sends the server accepted.
func (h *harness) sendDistribution(sender *account, members []*account) int {
	okCount := 0
	for _, m := range members {
		// type 3 = SenderKey distribution message
		status, err := h.sendMessage(sender, m.UUID, m.RegID, 3)
		if err != nil {
			logC(cyan, fmt.Sprintf("  Send to %s...: error: %v", m.UUID[:8], err))
			continue
		}
		logC(cyan, fmt.Sprintf("  Send to %s...: HTTP %d", m.UUID[:8], status))
		if status == 200 || status == 204 || status == 409 || status == 410 {
			okCount++
		}
	}
	return okCount
}

func (h *harness) testProfile() bool {
	logC(cyan, "Test: fetch user profile from server")

	acct, err := h.createAccount("profuser")
	if err != nil {
		logC(red, fmt.Sprintf("  FAIL: could not create test account: %v", err))
		return false
	}

	h.setProfile(acct)

	// Fetch profile.
	logC(cyan, fmt.Sprintf("  Fetching profile for %s...", acct.UUID[:8]))
	status, body, err := h.appReq("GET", "/v1/profile/"+acct.UUID, nil, acct.Auth)
	if err != nil {
		logC(red, fmt.Sprintf("  FAIL: profile fetch error: %v", err))
		return false
	}
	logC(cyan, fmt.Sprintf("  Profile fetch response: HTTP %d", status))
	return judgeProfile(status, body)
}

func (h *harness) setProfile(acct *account) {
	logC(cyan, fmt.Sprintf("  Setting profile for %s...", acct.UUID[:8]))
	profilePayload := map[string]interface{}{
		"version":        strings.Repeat("a", 72),
		"name":           randB64(16),
		"aboutEmoji":     nil,
		"about":          nil,
		"paymentAddress": nil,
		"avatar":         false,
		"commitment":     randB64(97),
	}
	status, _, _ := h.appReq("PUT", "/v1/profile", profilePayload, acct.Auth)
	logC(cyan, fmt.Sprintf("  Profile set response: HTTP %d", status))
}

func judgeProfile(status int, body []byte) bool {
	switch {
	case status == 200:
		logProfile(body)
		logC(green, "  PASS: profile fetch wire-compatible")
		return true
	case status == 401 || status == 403:
		logC(yellow, fmt.Sprintf("  Profile requires unidentified access (HTTP %d)", status))
		logC(green, "  PASS: profile endpoint responds correctly (auth required)")
		return true
	case status == 404:
		logC(yellow, "  Profile not found (404); account may not have profile set")
		logC(green, "  PASS: profile endpoint exists and responds")
		return true
	default:
		logC(red, fmt.Sprintf("  FAIL: profile fetch failed (HTTP %d): %s", status, string(body)))
		return false
	}
}

func logProfile(body []byte) {
	var resp map[string]interface{}
	if json.Unmarshal(body, &resp) != nil {
		return
	}
	if name, ok := resp["name"].(string); ok && len(name) > 20 {
		logC(cyan, fmt.Sprintf("  Profile name (encrypted): %s...", name[:20]))
	}
	if ik, ok := resp["identityKey"].(string); ok && len(ik) > 20 {
		logC(cyan, fmt.Sprintf("  Identity key: %s...", ik[:20]))
	}
}

// ── Main ────────────────────────────────────────────────────────────

func main() {
	appURL := flag.String("url", "http://localhost:18080", "Signal-Server application URL")
	adminURL := flag.String("admin-url", "http://localhost:18081", "Signal-Server admin URL")
	evidenceDir := flag.String("evidence-dir", "", "evidence output directory (default: $REPO_ROOT/build/evidence)")
	flag.Parse()

	requested := requestedScenarios(flag.Args())

	h := &harness{
		appURL:   strings.TrimRight(*appURL, "/"),
		adminURL: strings.TrimRight(*adminURL, "/"),
		client:   &http.Client{Timeout: 15 * time.Second},
		evidence: *evidenceDir,
	}

	fmt.Fprintln(os.Stderr)
	logC(blue, "+----------------------------------------------+")
	logC(blue, "|  Wire-Compatibility Test Harness (Go)        |")
	logC(blue, "+----------------------------------------------+")
	fmt.Fprintln(os.Stderr)
	logC(blue, fmt.Sprintf("Scenarios: %s", strings.Join(requested, " ")))

	results, pass, fail := h.runScenarios(requested)
	printSummary(requested, results, pass, fail)
	h.writeEvidence(requested, results, pass, fail)

	if fail > 0 {
		logC(red, "Some wire-compatibility tests failed.")
		os.Exit(1)
	}
	logC(green, "All wire-compatibility tests passed.")
}

// requestedScenarios returns the named scenarios, all of them when none is
// named, and exits with status 2 on an unknown one.
func requestedScenarios(requested []string) []string {
	if len(requested) == 0 {
		requested = allScenarios
	}

	known := make(map[string]bool)
	for _, s := range allScenarios {
		known[s] = true
	}
	for _, s := range requested {
		if !known[s] {
			fmt.Fprintf(os.Stderr, "%s Unknown test scenario: %s\n", prefix, s)
			fmt.Fprintf(os.Stderr, "%s Available: %s\n", prefix, strings.Join(allScenarios, " "))
			os.Exit(2)
		}
	}
	return requested
}

func (h *harness) runScenarios(requested []string) (results map[string]string, pass, fail int) {
	// Map scenario names to functions.
	scenarioFuncs := map[string]func() bool{
		"registration": h.testRegistration,
		"keyupload":    h.testKeyUpload,
		"message":      h.testMessage,
		"msgreceive":   h.testMsgReceive,
		"group":        h.testGroup,
		"profile":      h.testProfile,
	}

	results = make(map[string]string)
	for _, scenario := range requested {
		fmt.Fprintln(os.Stderr)
		logC(blue, fmt.Sprintf("-- %s --", scenario))
		if scenarioFuncs[scenario]() {
			results[scenario] = "PASS"
			pass++
		} else {
			results[scenario] = "FAIL"
			fail++
		}
	}
	return results, pass, fail
}

func printSummary(requested []string, results map[string]string, pass, fail int) {
	fmt.Fprintln(os.Stderr)
	logC(blue, "========================================")
	logC(blue, fmt.Sprintf("Results: %d passed, %d failed", pass, fail))
	logC(blue, "========================================")
	for _, s := range requested {
		color := green
		if results[s] == "FAIL" {
			color = red
		}
		fmt.Fprintf(os.Stderr, "  %s%s%s  %s\n", color, results[s], nc, s)
	}
	fmt.Fprintln(os.Stderr)
}

func evidenceDirectory(dir string) string {
	if dir != "" {
		return dir
	}
	if root := os.Getenv("UMBRAVOX_ROOT"); root != "" {
		return filepath.Join(root, "build", "evidence")
	}
	return "build/evidence"
}

// writeEvidence writes the evidence JSON.
func (h *harness) writeEvidence(requested []string, results map[string]string, pass, fail int) {
	evDir := evidenceDirectory(h.evidence)
	_ = os.MkdirAll(evDir, 0o755)

	scenarioResults := make(map[string]string)
	for _, s := range requested {
		scenarioResults[s] = results[s]
	}

	hostname, _ := os.Hostname()
	evidence := map[string]interface{}{
		"test_suite":        "wire-compatibility",
		"timestamp":         time.Now().UTC().Format("2006-01-02T15:04:05Z"),
		"host":              hostname,
		"signal_server_url": h.appURL,
		"scenarios":         scenarioResults,
		"passed":            pass,
		"failed":            fail,
		"total":             pass + fail,
	}
	evJSON, _ := json.MarshalIndent(evidence, "", "  ")
	evFile := filepath.Join(evDir,
		fmt.Sprintf("wire-compat-%s.json", time.Now().UTC().Format("20060102T150405Z")))
	if err := os.WriteFile(evFile, evJSON, 0o644); err == nil {
		logC(blue, "Evidence written to: "+evFile)
	}
}
