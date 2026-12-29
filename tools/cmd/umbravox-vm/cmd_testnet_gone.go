// SPDX-License-Identifier: Apache-2.0
package main

// ./uv vm testnet all-servers-gone (doc/recovery/STEP-2.md, F): one server,
// as the network begins, two apps that help, two apps behind NATs and one new
// user. The server is switched off for good and people go on talking and new
// ones get in. Every time is the shipped one; only the days of use of r2 are
// made by setting its clock forward.

import (
	"fmt"
	"slices"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

const (
	uiConnection = "Connection" // F4 menu item and page title
	uiHelpOn     = "Helping others: turn on"
	uiHelpTitle  = "Helping others"
	uiHelpAll    = "Help everyone"
	uiHelpLineOn = "Helping others: on"
	goneMovedTo  = "14.1.0.20" // r1's second address
)

// The shipped bounds the waits are made of: the question needs an hour of
// running; a helper child starts 10 to 60 minutes after the app; a helper is
// listed every 30 minutes and HELPERS asked every hour; the standby takes the
// place of a relay that failed for 3 hours.
const (
	goneQuestionWait = 80 * time.Minute
	goneStartWait    = 65 * time.Minute
	goneLearnWait    = 100 * time.Minute
	goneTakeover     = 3*time.Hour + 5*time.Minute
	goneAskWait      = 75 * time.Minute
	goneChatWait     = 30 * time.Minute
)

func init() {
	tnScenarios["all-servers-gone"] = goneScenario()
}

func goneTopology() testnet.Topology {
	routed := func(name string, index int, prefix string) testnet.LAN {
		return testnet.LAN{Name: name, Index: index, Prefix: prefix}
	}
	return testnet.Topology{
		LANs: []testnet.LAN{
			routed("h", 1, "11.1.0"), routed("r", 2, "14.1.0"), routed("s", 3, "15.1.0"),
			{Name: "b", Index: 4, NAT: true}, {Name: "c", Index: 5, NAT: true}, {Name: "d", Index: 6, NAT: true},
		},
		Clients: []testnet.Client{
			{Name: "h1", LAN: "h", Host: 10}, {Name: "r1", LAN: "r", Host: 10}, {Name: "r2", LAN: "s", Host: 10},
			{Name: "b1", LAN: "b", Host: 10}, {Name: "c1", LAN: "c", Host: 10}, {Name: "d1", LAN: "d", Host: 10},
		},
	}
}

func goneScenario() tnScenario {
	return tnScenario{
		topo:     goneTopology(),
		clients:  goneClient,
		run:      tnGone,
		deadline: 14 * time.Hour,
		links:    []string{"r1", "r2", "b1", "c1", "d1"},
	}
}

// goneClient: no app starts at boot and none advertises an address.
func goneClient(c testnet.Client) testnet.ClientOptions {
	o := tnCountedClient(c)
	delete(o.Config, "advertised_endpoint")
	return o
}

type tnGoneRun struct {
	*tnRun
	code string // h1's entry code
	fps  map[string]string
}

func tnGone(r *tnRun) {
	defer r.dumpScreens()
	g := &tnGoneRun{tnRun: r}
	_ = g.meet() && g.serverGone() && g.takenBoth() && g.restartAll() && g.newUser() && g.moved() && g.helperQuits()
	g.noStrangers()
}

// meet: step 1.
func (g *tnGoneRun) meet() bool {
	return g.startServer() && g.startHelpers() && g.turnOnByHand("r1") && g.turnOnByQuestion("r2") &&
		g.learnEachOther() && g.pairNATs()
}

func (g *tnGoneRun) startServer() bool {
	if !g.helperStart("at first") {
		return false
	}
	var ok bool
	g.code, ok = g.helperCode()
	return ok
}

// startHelpers: r1 and r2 come in by h1's code and chat once; r2 is asked
// only after a chat was connected.
func (g *tnGoneRun) startHelpers() bool {
	return g.startClients("r1", "r2") && g.enterCode("r1", g.code) && g.enterCode("r2", g.code) &&
		g.inviteBy("r1", "r2") && g.exchange("helpers: ", "r"+g.nonce+" ", "r1", "r2", g.terms["r2"])
}

// linkOf copies an invitation of n, who may have chats already.
func (g *tnGoneRun) linkOf(n string) (string, bool) {
	t := g.terms[n]
	_ = t.Type(testnet.KeyEsc)
	if !g.step(n+" opens Invite Someone", t.ContactsMenu("Invite Someone")) ||
		!g.step(n+" copies the link", t.Press(uiInviteTitle, uiCopyLink)) {
		return "", false
	}
	link, err := copiedLink(t)
	_ = t.Type(testnet.KeyEsc)
	return link, g.step(n+"'s invitation is read", err)
}

func (g *tnGoneRun) inviteBy(from, to string) bool {
	link, ok := g.linkOf(from)
	tf, tt := g.terms[from], g.terms[to]
	return ok && g.step(to+" pastes the link", pasteLink(tt, link)) &&
		g.step(to+" is asked to connect", tt.WaitText(uiAccept, time.Minute)) &&
		g.step(to+" connects", tt.Type(testnet.KeyEnter)) &&
		g.step(to+" is connected", tt.WaitText(uiConnected, 5*time.Minute)) &&
		g.step(from+" is connected", tf.WaitText(uiAnswered, 2*time.Minute))
}

func (g *tnGoneRun) turnOnByHand(n string) bool {
	t := g.terms[n]
	return g.step(n+" opens Connection", t.ContactsMenu(uiConnection)) &&
		g.step(n+" turns helping on", t.Press(uiConnection, uiHelpOn)) &&
		g.step(n+" says Help everyone", t.Press(uiHelpTitle, uiHelpAll)) &&
		g.helps(n, 3*time.Minute)
}

// helps reopens the Connection page until it says the helper is on.
func (g *tnGoneRun) helps(n string, limit time.Duration) bool {
	t := g.terms[n]
	end := time.Now().Add(limit)
	for {
		err := t.Type(testnet.KeyEsc)
		if err == nil {
			err = t.ContactsMenu(uiConnection)
		}
		if err == nil {
			err = t.WaitModal(uiConnection, uiHelpLineOn, 20*time.Second)
		}
		if err == nil || time.Now().After(end) {
			_ = t.Type(testnet.KeyEsc)
			return g.step(n+" says it is helping", err)
		}
		_ = t.Type(testnet.KeyEsc)
		time.Sleep(30 * time.Second)
	}
}

// turnOnByQuestion: two more days of use by the guest's clock, then the hour
// of running and the question itself.
func (g *tnGoneRun) turnOnByQuestion(n string) bool {
	_ = g.terms[n].Type(testnet.KeyEsc)
	for day := 2; day <= 3; day++ {
		time.Sleep(20 * time.Second)
		if !g.expectCtl(g.clients[n], fmt.Sprintf("%s's clock moves to day %d of use", n, day),
			`date -s "@$(($(date +%s) + 86400))"`, 0, 30*time.Second) {
			return false
		}
	}
	t := g.terms[n]
	return g.step(n+" is asked after an hour", t.WaitModal(uiHelpTitle, "This computer can help", goneQuestionWait)) &&
		g.step(n+" says Help everyone", t.Press(uiHelpTitle, uiHelpAll)) && g.helps(n, 3*time.Minute)
}

// learnEachOther restarts both helpers once, so that each asks its relay
// again and its child is given what it heard of.
func (g *tnGoneRun) learnEachOther() bool {
	time.Sleep(2 * time.Minute)
	return g.restartApp("r1", "") && g.restartApp("r2", "") &&
		g.helps("r1", goneStartWait) && g.helps("r2", goneStartWait)
}

// pairNATs: b1 and c1 come in by h1's entry code, chat, and restart once so
// that they ask their standby.
func (g *tnGoneRun) pairNATs() bool {
	return g.inviteNATs() && g.askStandbys()
}

func (g *tnGoneRun) inviteNATs() bool {
	ok := g.startClients("b1", "c1") && g.enterCode("b1", g.code) && g.enterCode("c1", g.code) &&
		g.inviteBy("b1", "c1")
	if !ok {
		return false
	}
	g.fps, ok = g.fingerprints("b1", "c1")
	return ok && g.exchange("first: ", "one"+g.nonce+" ", "b1", "c1", g.terms["c1"])
}

func (g *tnGoneRun) askStandbys() bool {
	time.Sleep(3 * time.Minute)
	return g.restartApp("b1", "") && g.restartApp("c1", "") && g.talk("two", goneStartWait)
}

func (g *tnGoneRun) startClients(names ...string) bool {
	for _, n := range names {
		if !g.expectCtl(g.clients[n], n+" starts the client", "app_start", 0, time.Minute) || !g.launch(n) {
			return false
		}
	}
	return true
}

// talk opens b1's chat with c1, again until it is connected, and sends both ways.
func (g *tnGoneRun) talk(mark string, limit time.Duration) bool {
	t := g.terms["b1"]
	start := time.Now()
	var err error
	for {
		_ = t.Type(testnet.KeyEsc)
		if err = openChat(t, g.fps["c1"]); err == nil {
			err = t.WaitFor("the connection", 3*time.Minute, tnConnected)
		}
		if err == nil || time.Since(start) > limit {
			break
		}
	}
	name := fmt.Sprintf("%s: b1 is connected to c1 (after %s)", mark, time.Since(start).Round(time.Second))
	return g.step(name, err) && g.exchange(mark+": ", mark+g.nonce+" ", "b1", "c1", g.terms["c1"])
}

// serverGone: step 2, the chat is back within 5 minutes.
func (g *tnGoneRun) serverGone() bool {
	if !g.expectCtl(g.clients["h1"], "h1 is switched off for good", "systemctl stop "+helperUnit, 0, time.Minute) {
		return false
	}
	gone := time.Now()
	if !g.lost("b1", "c1") || !g.again("gone", "b1", "c1") {
		return false
	}
	return g.step("the chat is back within 5 minutes", within(time.Since(gone), 5*time.Minute))
}

// takenBoth waits, with no app restarted (the 3 hours are not stored), until
// the standby has taken h1's place, and then for b1 and c1 to dial both
// helpers again.
func (g *tnGoneRun) takenBoth() bool {
	time.Sleep(goneTakeover)
	names := []string{"b1", "c1"}
	before := map[string]map[string]int{}
	for _, n := range names {
		before[n] = g.openings(n, tnClientAddr[n])
	}
	err := tnUntil(goneAskWait, func() error {
		for _, n := range names {
			if h := notDialledAgain(before[n], g.openings(n, tnClientAddr[n]), "r1", "r2"); h != "" {
				return fmt.Errorf("%s has not dialled %s again", n, h)
			}
		}
		return nil
	})
	return g.step("b1 and c1 use r1 and r2", err)
}

// notDialledAgain names the first of helpers with no new opening, or "".
func notDialledAgain(before, now map[string]int, helpers ...string) string {
	for _, h := range helpers {
		if dialsOf(now, tnClientAddr[h]) <= dialsOf(before, tnClientAddr[h]) {
			return h
		}
	}
	return ""
}

// restartAll: step 3.
func (g *tnGoneRun) restartAll() bool {
	for _, n := range []string{"r1", "r2", "b1", "c1"} {
		if !g.restartApp(n, "") {
			return false
		}
	}
	return g.talk("restart", goneStartWait) && g.helps("r1", goneStartWait) && g.helps("r2", goneStartWait)
}

// newUser: step 4, d1 has b1's link and nothing else.
func (g *tnGoneRun) newUser() bool {
	link, ok := g.linkOf("b1")
	return ok && g.comeIn(link)
}

func (g *tnGoneRun) comeIn(link string) bool {
	tb, td := g.terms["b1"], g.terms["d1"]
	return g.startClients("d1") &&
		g.step("d1 pastes the link", pasteLink(td, link)) &&
		g.step("d1 is asked to connect", td.WaitText(uiAccept, time.Minute)) &&
		g.step("d1 connects", td.Type(testnet.KeyEnter)) &&
		g.step("d1 is connected", td.WaitText(uiConnected, 5*time.Minute)) &&
		g.exchange("new user: ", "new"+g.nonce+" ", "d1", "b1", tb) &&
		g.restartApp("d1", "") && g.opened("d1", goneLearnWait, "r1", "r2")
}

// readdressScript gives the guest's link another address in its own network.
const readdressScript = `set -e
i=$(ls /sys/class/net | grep -v '^lo$' | head -1)
ip addr flush dev "$i"
ip addr add ` + goneMovedTo + `/24 dev "$i"
ip route add default via 14.1.0.1`

// moved: step 5, somebody dials r1 at its new address, which only r2 can
// have told.
func (g *tnGoneRun) moved() bool {
	if !g.expectCtl(g.clients["r1"], "r1 changes its address", readdressScript, 0, time.Minute) {
		return false
	}
	port := ""
	err := tnUntil(goneLearnWait, func() error {
		for _, n := range []string{"b1", "c1", "d1"} {
			for to := range g.openings(n, tnClientAddr[n]) {
				if strings.HasPrefix(to, goneMovedTo+":") {
					port = to
					return nil
				}
			}
		}
		return fmt.Errorf("no client dialled %s", goneMovedTo)
	})
	return g.step("a client dials r1 at its new address "+port, err) && g.talk("moved", goneChatWait)
}

// helperQuits: step 6.
func (g *tnGoneRun) helperQuits() bool {
	return g.expectCtl(g.clients["r2"], "r2 quits", "app_stop", 0, time.Minute) && g.talk("quit", goneChatWait)
}

// tnUntil tries check every 30 seconds until it succeeds or limit passes.
func tnUntil(limit time.Duration, check func() error) error {
	end := time.Now().Add(limit)
	for {
		err := check()
		if err == nil || time.Now().After(end) {
			return err
		}
		time.Sleep(30 * time.Second)
	}
}

// openings is what n's captured link shows it dialled from addr; a capture
// that cannot be read shows nothing, and noStrangers reports it.
func (g *tnGoneRun) openings(n, addr string) map[string]int {
	packets, err := testnet.ReadCapture(g.linkPath(n))
	if err != nil {
		return nil
	}
	return testnet.Openings(packets, addr)
}

// opened waits until n has dialled every helper of names.
func (g *tnGoneRun) opened(n string, limit time.Duration, names ...string) bool {
	err := tnUntil(limit, func() error {
		dialled := g.openings(n, tnClientAddr[n])
		for _, h := range names {
			if dialsOf(dialled, tnClientAddr[h]) == 0 {
				return fmt.Errorf("%s did not dial %s", n, h)
			}
		}
		return nil
	})
	return g.step(n+" has dialled "+strings.Join(names, " and "), err)
}

func dialsOf(dialled map[string]int, host string) int {
	total := 0
	for to, count := range dialled {
		if strings.HasPrefix(to, host+":") {
			total += count
		}
	}
	return total
}

// goneStrangers lists the destinations whose address is not one of allowed.
func goneStrangers(dialled map[string]int, allowed []string) []string {
	var out []string
	for to := range dialled {
		host, _, _ := strings.Cut(to, ":")
		if !slices.Contains(allowed, host) {
			out = append(out, to)
		}
	}
	slices.Sort(out)
	return out
}

// noStrangers: step 7, every connection an app or its helper opened went to a
// named helper. Capture without any is a failure.
func (g *tnGoneRun) noStrangers() {
	helpers := []string{goneMovedTo}
	for _, n := range []string{"h1", "r1", "r2"} {
		helpers = append(helpers, tnClientAddr[n])
	}
	for _, n := range []string{"r1", "r2", "b1", "c1", "d1"} {
		dialled := g.openings(n, tnClientAddr[n])
		if n == "r1" {
			for to, count := range g.openings(n, goneMovedTo) {
				dialled[to] += count
			}
		}
		var err error
		if len(dialled) == 0 {
			err = fmt.Errorf("the capture shows no connection at all")
		} else if s := goneStrangers(dialled, helpers); len(s) > 0 {
			err = fmt.Errorf("dialled %v", s)
		}
		g.check(n+" dials named helpers only", err)
	}
}
