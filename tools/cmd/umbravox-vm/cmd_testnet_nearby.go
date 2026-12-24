// SPDX-License-Identifier: Apache-2.0
package main

// The nearby scenario: Find Nearby's consent per network (L22-17, D02-B,
// threat A108). a1 has a NIC on LAN a and one on LAN b, one up at a time,
// and a tun interface; a2 is its peer on a. What a1 announces is read from
// QEMU's captures of both links; the tun interface has no link outside the
// guest, so it is counted in a1's output hook (nftables). Every silence has
// a control that shows the instrument sees packets.

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

const (
	nbQuietFor  = 35 * time.Second // more than three announce intervals (10 s)
	nbOutside   = "10.66.0.5"      // private, in no subnet of the run
	nbTun       = "tun0"
	nbOffHere   = "Find Nearby is off on this network: turn it on here"
	nbVPN       = "tun0 is a VPN (point-to-point) link"
	nbForgePort = 9999
	nbNoNode    = "there is no node to start from."
	// nbNotice is longer than two of the client's looks at its network (5 s):
	// until it has looked, it may still announce on the link it is on.
	nbNotice = 12 * time.Second
)

// The rules of a1's table "nb", in the order of the counters.
const (
	nbTunMDNS = iota
	nbTunUDP
	nbTunPing
)

var nbOutRules = []string{
	`oifname "tun0" udp dport 5353`, `oifname "tun0" meta l4proto udp`, `oifname "tun0" icmp type echo-request`,
}

var nbInRules = []string{
	"ip saddr " + nbOutside + " udp dport 5353", "ip saddr " + nbOutside + " tcp dport 7853",
}

// nbCountScript makes a1's counters.
func nbCountScript() string {
	lines := []string{"set -e", "nft add table inet nb"}
	lines = nbChain(lines, nbOutChain, "output", nbOutRules)
	return strings.Join(nbChain(lines, nbInChain, "input", nbInRules), "\n")
}

// The chains' names are no words of nft's grammar (CounterScript).
const (
	nbOutChain = "tunout"
	nbInChain  = "fromaway"
)

func nbChain(lines []string, name, hook string, rules []string) []string {
	lines = append(lines, fmt.Sprintf("nft add chain inet nb %s '{ type filter hook %s priority 0; }'", name, hook))
	for _, rule := range rules {
		lines = append(lines, fmt.Sprintf("nft add rule inet nb %s '%s counter'", name, rule))
	}
	return lines
}

// nbSide is one of a1's networks.
type nbSide struct {
	name, nic, mac, addr, gateway, capture string
}

type nbRun struct {
	*tnRun
	a, b nbSide
	seen map[string]bool // every ID a1 has announced
	fps  map[string]string
}

// nbMark is what a1 had sent on each network at a moment.
type nbMark struct{ a, b int }

// steps runs each in turn until one fails.
func nbSteps(steps ...func() bool) bool {
	for _, s := range steps {
		if !s() {
			return false
		}
	}
	return true
}

func tnNearby(r *tnRun) {
	defer r.dumpScreens()
	n, ok := newNbRun(r)
	if !ok {
		return
	}
	nbSteps(n.prepare, n.onAtA, n.restartAtA, n.moveToB, n.silentAtB, n.onAtB, n.offAtA, n.outsideRefused,
		n.outsideAnnouncement, n.untouchedAndTunnel)
}

func newNbRun(r *tnRun) (*nbRun, bool) {
	raw, err := os.ReadFile(filepath.Join(r.out, "a1", "nics"))
	nics := strings.Fields(string(raw))
	if err == nil && len(nics) != 2 {
		err = fmt.Errorf("a1 named %q as its NICs", raw)
	}
	if !r.step("a1 has two NICs", err) {
		return nil, false
	}
	return &nbRun{
		tnRun: r, seen: map[string]bool{},
		a: nbSide{"A", nics[0], testnet.MAC(0, false), "10.77.1.10", "10.77.1.1", r.linkPath("a1")},
		b: nbSide{"B", nics[1], testnet.MAC(128, false), "10.77.2.10", "10.77.2.1", r.linkPath("a1-b")},
	}, true
}

func (n *nbRun) ctl(client, name, script string) bool {
	return n.expectCtl(n.clients[client], name, script, 0, time.Minute)
}

func (n *nbRun) prepare() bool {
	if !n.launchAll("a1", "a2") {
		return false
	}
	fps, ok := n.fingerprints("a1", "a2")
	n.fps = fps
	return ok && n.ctl("a1", "a1 counts what leaves its tunnel and what comes from outside", nbCountScript()) &&
		n.step("a1 turns Internet discovery on", discoveryOnWithoutNodes(n.terms["a1"])) && n.internetOn("at the start")
}

// discoveryOnWithoutNodes presses d in the Privacy panel. a1 has no node to
// start from, so the app says so in Bootstrap Peers and Relays, which takes
// the panel's place (dhtSwitch would wait for the panel); it is closed.
func discoveryOnWithoutNodes(t *testnet.Term) error {
	if err := t.OpenPrivacy(); err != nil {
		return err
	}
	if err := t.Type("d"); err != nil {
		return err
	}
	if err := t.WaitText(testnet.StatusDHTOn, 30*time.Second); err != nil {
		return err
	}
	if err := t.WaitModal(bootMain, nbNoNode, 30*time.Second); err != nil {
		return err
	}
	if err := t.Type(testnet.KeyEsc); err != nil {
		return err
	}
	return t.WaitFor("the closed Bootstrap box", 15*time.Second, func(s string) bool {
		_, open := testnet.ModalBody(s, bootMain)
		return !open
	})
}

// sent is what a1 announced on one network so far.
func (n *nbRun) sent(s nbSide) ([]testnet.Announcement, error) {
	packets, err := testnet.ReadCapture(s.capture)
	if err != nil {
		return nil, err
	}
	return testnet.MDNSFrom(packets, s.mac), nil
}

func (n *nbRun) mark() (nbMark, error) {
	a, err := n.sent(n.a)
	if err != nil {
		return nbMark{}, err
	}
	b, err := n.sent(n.b)
	return nbMark{len(a), len(b)}, err
}

// counters reads the packet counters of one of a1's chains.
func (n *nbRun) counters(chain string) ([]int, error) {
	rc, out, err := n.clients["a1"].Ctl("nft list chain inet nb "+chain, 30*time.Second)
	if err != nil || rc != 0 {
		return nil, fmt.Errorf("nft exit %d: %v %s", rc, err, testnet.LastLines(out, 2))
	}
	return testnet.ChainRuleCounts(out)
}

// alive is the control of a silence: a ping of the network's gateway must
// show in that link's capture.
func (n *nbRun) alive(s nbSide) error {
	count := func() (int, error) {
		packets, err := testnet.ReadCapture(s.capture)
		return testnet.SentBy(packets, s.mac), err
	}
	before, err := count()
	if err != nil {
		return err
	}
	rc, out, err := n.clients["a1"].Ctl("ping -c 2 -W 2 "+s.gateway, 30*time.Second)
	if err != nil || rc != 0 {
		return fmt.Errorf("ping %s: %d %v %s", s.gateway, rc, err, testnet.LastLines(out, 2))
	}
	time.Sleep(time.Second)
	after, err := count()
	if err == nil && after <= before {
		err = fmt.Errorf("the capture of %s counted no frame for the ping", s.name)
	}
	return err
}

// quiet: from mark, nbQuietFor long, no mDNS on either network or the
// tunnel; at names the network that is up, for the control.
func (n *nbRun) quiet(name string, from nbMark, at nbSide) bool {
	time.Sleep(nbQuietFor)
	now, err := n.mark()
	tun, terr := n.counters(nbOutChain)
	if err == nil {
		err = terr
	}
	if err == nil && (now != from || tun[nbTunMDNS] != 0) {
		err = fmt.Errorf("sent: %d on A, %d on B, %d on the tunnel", now.a-from.a, now.b-from.b, tun[nbTunMDNS])
	}
	if !n.step(fmt.Sprintf("%s: no mDNS on A, B or the tunnel in %s", name, nbQuietFor), err) {
		return false
	}
	return n.step(name+": the capture of "+at.name+" counts a ping (control)", n.alive(at))
}

// quietNow is quiet from this moment.
func (n *nbRun) quietNow(name string, at nbSide) bool {
	time.Sleep(2 * time.Second)
	from, err := n.mark()
	return n.step(name+": the captures are read", err) && n.quiet(name, from, at)
}

// onNetwork judges what was sent since from: at least one announcement with
// an ID on s, from its address, none on the other network, no ID seen before.
func onNetwork(sent, other []testnet.Announcement, s nbSide, seen map[string]bool) (map[string]bool, error) {
	ids := map[string]bool{}
	for _, a := range sent {
		if a.Src != s.addr || seen[a.ID] {
			return nil, fmt.Errorf("on %s: from %s with an ID already used=%t", s.name, a.Src, seen[a.ID])
		}
		if a.ID != "" {
			ids[a.ID] = true
		}
	}
	if len(other) != 0 {
		return nil, fmt.Errorf("%d mDNS packets on the other network", len(other))
	}
	if len(ids) != 1 {
		return nil, fmt.Errorf("%d IDs announced on %s", len(ids), s.name)
	}
	return ids, nil
}

// awaitSent waits until a1 has sent at least count mDNS frames on s.
func (n *nbRun) awaitSent(s nbSide, count int) error {
	deadline := time.Now().Add(time.Minute)
	for {
		sent, err := n.sent(s)
		if err == nil && len(sent) >= count {
			return nil
		}
		if time.Now().After(deadline) {
			return fmt.Errorf("no two announcements on %s: %v", s.name, err)
		}
		time.Sleep(3 * time.Second)
	}
}

// sincemark is what a1 sent on s and on the other network since from.
func (n *nbRun) sinceMark(s nbSide, from nbMark) (sent, others []testnet.Announcement, err error) {
	other, skip, otherSkip := n.b, from.a, from.b
	if s.name == n.b.name {
		other, skip, otherSkip = n.a, from.b, from.a
	}
	if err = n.awaitSent(s, skip+2); err != nil {
		return nil, nil, err
	}
	if sent, err = n.sent(s); err != nil {
		return nil, nil, err
	}
	if others, err = n.sent(other); err != nil {
		return nil, nil, err
	}
	return sent[skip:], others[otherSkip:], nil
}

// announced waits for two announcements on s after from (one interval), and
// records their ID as used.
func (n *nbRun) announced(name string, s nbSide, from nbMark) bool {
	sent, others, err := n.sinceMark(s, from)
	var ids map[string]bool
	if err == nil {
		ids, err = onNetwork(sent, others, s, n.seen)
	}
	if !n.step(fmt.Sprintf("%s: announced on %s only, with an ID never used before", name, s.name), err) {
		return false
	}
	for id := range ids {
		n.seen[id] = true
	}
	return true
}

// dialogSays: a1's Find Nearby dialog holds want and lists no one.
func (n *nbRun) dialogSays(name, want string) bool {
	text, err := n.terms["a1"].NearbyText()
	if err == nil && (!strings.Contains(text, want) || strings.Contains(text, "Found: ")) {
		err = fmt.Errorf("the dialog says %q", text)
	}
	return n.step(name+": a1 lists no one and says why", err)
}

// panelNames: the Privacy panel names the interface and address in use.
func (n *nbRun) panelNames(s nbSide) bool {
	return n.step("the Privacy panel names "+s.name+"'s interface and address",
		panelShowing(n.terms["a1"], "On "+s.nic+" ", s.addr+":"))
}

// move takes a1 from one network to the other.
func (n *nbRun) move(from, to nbSide) bool {
	return n.ctl("a1", "a1 moves from "+from.name+" to "+to.name, strings.Join([]string{"set -e",
		"ip link set " + from.nic + " down",
		"ip addr flush dev " + from.nic,
		"ip link set " + to.nic + " up",
		"ip addr add " + to.addr + "/24 dev " + to.nic,
		"ip route replace default via " + to.gateway + " dev " + to.nic,
	}, "\n"))
}

// moved takes a1 from one network to the other and returns a mark under
// which everything sent to the new one counts, and on the old one only what
// came after its link was down.
func (n *nbRun) moved(from, to nbSide) (nbMark, bool) {
	before, err := n.mark()
	if !n.step("the captures are read before the move to "+to.name, err) || !n.move(from, to) {
		return nbMark{}, false
	}
	after, err := n.mark()
	mark := nbMark{a: after.a, b: before.b}
	if to.name == n.a.name {
		mark = nbMark{a: before.a, b: after.b}
	}
	return mark, n.step("the captures are read after the move to "+to.name, err)
}

// internetOn (i): Internet discovery is what the user left it.
func (n *nbRun) internetOn(when string) bool {
	return n.step("Internet discovery is still ON "+when, panelShowing(n.terms["a1"], testnet.PanelDHT, "ON "))
}

// (a)
func (n *nbRun) onAtA() bool {
	from, err := n.mark()
	return n.step("a: the captures are read", err) && n.lanOn("a2") && n.lanOn("a1") &&
		n.announced("a: turned on at A", n.a, from) && n.panelNames(n.a) &&
		n.step("a: a1 lists a2", n.nearbyShows("a1", tnClientAddr["a2"], true, time.Minute))
}

// (b)
func (n *nbRun) restartAtA() bool {
	if !n.restartApp("a1", "") {
		return false
	}
	from, err := n.mark()
	return n.step("b: the captures are read", err) && n.announced("b: on again after a restart, no key pressed", n.a, from)
}

// (c)
func (n *nbRun) moveToB() bool {
	from, ok := n.moved(n.a, n.b)
	return ok && n.quiet("c: moved to B while running", from, n.b) && n.dialogSays("c", nbOffHere) &&
		n.internetOn("after the move")
}

func (n *nbRun) lockAndUnlock() bool {
	t := n.terms["a1"]
	return n.step("d: a1 locks", t.Type(testnet.KeyCtrlL)) &&
		n.step("d: a1 shows it is locked", t.WaitText("unlock with the passphrase", time.Minute)) &&
		n.step("d: a1 asks for the passphrase", askUnlock(t)) &&
		n.step("d: a1 gets the passphrase", t.Send(tnPass+"\r")) &&
		n.step("d: a1 is unlocked", t.WaitFor("the main screen", 2*time.Minute, uatMainScreen))
}

// offlineRow presses o in the Privacy panel until its row shows want.
func (n *nbRun) offlineRow(want string) bool {
	t := n.terms["a1"]
	err := t.OpenPrivacy()
	if err == nil {
		err = t.PanelSetting("[o] ", want, "o")
	}
	if err == nil {
		err = t.Type(testnet.KeyEsc)
	}
	return n.step("d: a1's Privacy panel shows "+want, err)
}

// (d)
func (n *nbRun) silentAtB() bool {
	return nbSteps(n.restartedAtB, n.lockedAtB, n.offlineAtB)
}

func (n *nbRun) restartedAtB() bool {
	return n.restartApp("a1", "") && n.quietNow("d: restarted at B", n.b) && n.dialogSays("d: restarted", nbOffHere)
}

func (n *nbRun) lockedAtB() bool {
	return n.lockAndUnlock() && n.quietNow("d: locked and unlocked at B", n.b) && n.dialogSays("d: unlocked", nbOffHere)
}

func (n *nbRun) offlineAtB() bool {
	return n.offlineRow("Go online") && n.quietNow("d: offline at B", n.b) && n.offlineRow("Go offline") &&
		n.quietNow("d: online again at B", n.b) && n.dialogSays("d: online", nbOffHere)
}

// (e)
func (n *nbRun) onAtB() bool {
	from, err := n.mark()
	if !n.step("e: the captures are read", err) || !n.lanOn("a1") || !n.announced("e: turned on at B", n.b, from) ||
		!n.panelNames(n.b) {
		return false
	}
	back, ok := n.moved(n.b, n.a)
	return ok && n.announced("e: back on A, on again by itself", n.a, back) && n.internetOn("back on A")
}

// (f); then A, forgotten, is turned on again for what follows.
func (n *nbRun) offAtA() bool {
	return nbSteps(n.turnedOffAtA, n.rememberedB, n.turnedOnAtAAgain)
}

func (n *nbRun) turnedOffAtA() bool {
	return n.lanOff("a1") && n.quietNow("f: turned off at A", n.a) && n.restartApp("a1", "") &&
		n.quietNow("f: restarted at A", n.a)
}

// rememberedB: B comes on by itself; A stays off afterwards.
func (n *nbRun) rememberedB() bool {
	atB, ok := n.moved(n.a, n.b)
	return ok && n.announced("f: moved to B, still remembered", n.b, atB) && n.move(n.b, n.a) &&
		n.quietNow("f: back on A, which was forgotten", n.a)
}

func (n *nbRun) turnedOnAtAAgain() bool {
	from, err := n.mark()
	return n.step("f: the captures are read", err) && n.lanOn("a1") && n.announced("turned on at A again", n.a, from)
}

// came: a1 received packets from outside the subnet (rule i of its input
// chain), so that ignoring them is the client's doing.
func (n *nbRun) came(name string, rule int) bool {
	c, err := n.counters(nbInChain)
	if err == nil && c[rule] == 0 {
		err = fmt.Errorf("no packet from %s arrived", nbOutside)
	}
	return n.step(name, err)
}

const nbFirstNIC = `i=$(ls /sys/class/net | grep -v '^lo$' | head -1)`

// (h), the nearby request: from outside the subnet a1 takes none; the same
// from inside, next, is the control.
func (n *nbRun) outsideRefused() bool {
	return nbSteps(n.takesRequests, n.dialFromOutside, n.requestRefused, n.insideAccepted)
}

func (n *nbRun) takesRequests() bool {
	t1 := n.terms["a1"]
	return n.step("h: a2 lists a1", n.nearbyShows("a2", n.a.addr, true, time.Minute)) &&
		n.step("h: a1 opens the Privacy panel", t1.OpenPrivacy()) &&
		n.step("h: a1 turns nearby requests on", t1.PanelSetting(panelNearbyAt, "ON,", "n")) &&
		n.step("h: a1 closes the panel", t1.Type(testnet.KeyEsc))
}

func (n *nbRun) dialFromOutside() bool {
	outside := strings.Join([]string{"set -e", nbFirstNIC,
		`ip addr add ` + nbOutside + `/32 dev "$i"`,
		`ip route add ` + n.a.addr + `/32 dev "$i" src ` + nbOutside}, "\n")
	return n.ctl("a1", "h: a1 can answer the outside address", "ip route add "+nbOutside+"/32 dev "+n.a.nic) &&
		n.ctl("a2", "h: a2 will dial a1 from outside the subnet", outside)
}

func (n *nbRun) requestRefused() bool {
	t1, t2 := n.terms["a1"], n.terms["a2"]
	return n.step("h: a2 sends a request from outside the subnet", sendNearby(t2)) &&
		n.step("h: a2 reports the request failed", t2.WaitText("Request failed", 4*time.Minute)) &&
		n.came("h: a2's connection from outside arrived at a1", 1) &&
		n.step("h: a1 has no request", contactsDialog(t1, "Contact Requests", "No contact requests."))
}

func (n *nbRun) insideAccepted() bool {
	t1, t2 := n.terms["a1"], n.terms["a2"]
	inside := strings.Join([]string{"set -e", nbFirstNIC,
		"ip route del " + n.a.addr + `/32 dev "$i"`, "ip addr del " + nbOutside + `/32 dev "$i"`}, "\n")
	return n.ctl("a2", "h: a2 dials from inside again", inside) &&
		n.step("h: a2 sends the same request from inside", sendNearby(t2)) &&
		n.step("h: a1 sees it (control)", t1.WaitText("Contact request from ", 4*time.Minute)) &&
		n.acceptRequest("a2", "a1", n.fps)
}

// forge sends from a2 an announcement with that source and an ID of one
// repeated byte.
func (n *nbRun) forge(name, src, prefix string, b byte) bool {
	var id [32]byte
	for i := range id {
		id[i] = b
	}
	script := strings.Join([]string{"set -e", nbFirstNIC,
		"printf '" + testnet.PrintfBytes(testnet.NearbyAnnouncement(id, nbForgePort)) + "' > /tmp/nb.bin",
		`ip addr replace ` + src + prefix + ` dev "$i"`,
		`ip route replace 224.0.0.251/32 dev "$i" src ` + src,
		`for k in 1 2 3; do dd if=/tmp/nb.bin bs=1500 count=1 2>/dev/null > /dev/udp/224.0.0.251/5353; sleep 1; done`,
		`ip route del 224.0.0.251/32 dev "$i"`,
	}, "\n")
	return n.ctl("a2", name, script)
}

// lists: whether a1's dialog shows the forged ID of byte b. The client puts
// what it heard on the screen at its next look (5 s): a wanted ID is awaited,
// an unwanted one must still be missing after nbNotice.
func (n *nbRun) lists(name string, b byte, want bool) bool {
	id := "ID " + strings.Repeat(fmt.Sprintf("%02x", b), 8)
	if !want {
		time.Sleep(nbNotice)
	}
	deadline := time.Now().Add(2 * nbNotice)
	for {
		err := n.listed(id, want)
		if err == nil || !want || time.Now().After(deadline) {
			return n.step(name, err)
		}
		time.Sleep(time.Second)
	}
}

// listed looks once whether a1's dialog shows id.
func (n *nbRun) listed(id string, want bool) error {
	text, err := n.terms["a1"].NearbyText()
	if err == nil && (!strings.Contains(text, "Found: ") || strings.Contains(text, id) != want) {
		err = fmt.Errorf("expected listed=%t, the dialog says %q", want, text)
	}
	return err
}

// (h), the announcement.
func (n *nbRun) outsideAnnouncement() bool {
	return n.forge("h: a2 announces from outside the subnet", nbOutside, "/32", 0xcd) &&
		n.came("h: the outside announcement arrived at a1", 0) &&
		n.lists("h: a1 does not list the outside announcement", 0xcd, false) &&
		n.forge("h: a2 sends the same from inside", tnClientAddr["a2"], "/24", 0xab) &&
		n.lists("h: a1 lists the inside announcement (control)", 0xab, true) &&
		n.ctl("a2", "h: a2 drops the outside address", nbFirstNIC+"\nip addr del "+nbOutside+`/32 dev "$i"`)
}

// still (i): the open chat carries text both ways without a new session, and
// Internet discovery is as it was.
func (n *nbRun) still(when, mark string) bool {
	return n.exchange(when+": ", mark+" ", "a2", "a1", n.terms["a1"]) && n.internetOn(when)
}

// tunnelTakesOver (g): the tunnel carries the default route, and so the
// multicast route.
func (n *nbRun) tunnelTakesOver() bool {
	script := strings.Join([]string{"set -e",
		"ip tuntap add dev " + nbTun + " mode tun",
		"ip addr add 10.99.0.1 peer 10.99.0.2 dev " + nbTun,
		"ip link set " + nbTun + " up",
		"ip route replace default dev " + nbTun,
		"ping -c 1 -W 1 10.99.0.2 >/dev/null || true"}, "\n")
	if !n.ctl("a1", "g: only the tunnel carries the default route", script) {
		return false
	}
	c, err := n.counters(nbOutChain)
	if err == nil && c[nbTunPing] == 0 {
		err = fmt.Errorf("the ping into the tunnel was not counted")
	}
	if !n.step("g: the tunnel counter sees a packet (control)", err) {
		return false
	}
	// The tunnel's own counter runs from the start, so nothing is missed there.
	time.Sleep(nbNotice)
	return n.quietNow("g: tunnel is the route", n.a) && n.dialogSays("g", nbVPN)
}

// switchRefused (g): turning it on over the tunnel is refused.
func (n *nbRun) switchRefused() bool {
	t := n.terms["a1"]
	const off = "3. Find Nearby:   [OFF]"
	ok := n.step("g: a1 opens Settings", t.PrefsMenu(testnet.MenuSettings)) &&
		n.step("g: the switch shows off", t.WaitText(off, 15*time.Second)) &&
		n.step("g: a1 presses the switch", t.Type("3")) &&
		n.step("g: it is refused with the reason", t.WaitText(nbVPN, 15*time.Second)) &&
		n.step("g: the switch stays off", t.WaitText(off, 15*time.Second))
	_ = t.Type(testnet.KeyEsc)
	return ok
}

func (n *nbRun) tunnelGone() bool {
	if !n.ctl("a1", "g: the route goes back to A", "set -e\nip route replace default via "+n.a.gateway+" dev "+n.a.nic) {
		return false
	}
	c, err := n.counters(nbOutChain)
	if err == nil && (c[nbTunMDNS] != 0 || c[nbTunUDP] != 0) {
		err = fmt.Errorf("%d mDNS, %d UDP packets went into the tunnel", c[nbTunMDNS], c[nbTunUDP])
	}
	if !n.step("g: no UDP at all went into the tunnel", err) ||
		!n.ctl("a1", "g: the tunnel is removed", "ip link del "+nbTun) {
		return false
	}
	from, err := n.mark()
	return n.step("g: the captures are read", err) && n.announced("g: without the tunnel, on again", n.a, from)
}

// (i) with (g): an open chat through all of it.
func (n *nbRun) untouchedAndTunnel() bool {
	return nbSteps(n.chatOpen, n.chatThroughSwitch, n.chatThroughTunnel)
}

func (n *nbRun) chatOpen() bool {
	return n.connectAndChat("a2", "a1", n.fps["a1"]) && n.internetOn("with the chat open")
}

func (n *nbRun) chatThroughSwitch() bool {
	return n.lanOff("a1") && n.still("i: Find Nearby off", "off") && n.lanOn("a1") && n.still("i: Find Nearby on", "on")
}

func (n *nbRun) chatThroughTunnel() bool {
	return n.tunnelTakesOver() && n.still("i: over the tunnel route", "tun") && n.switchRefused() && n.tunnelGone() &&
		n.still("i: after the tunnel", "end")
}
