// Command slackwatch tracks Slack posts made on a user's behalf and pushes
// replies to whoever owns each post. One binary is both the server
// (slackwatch serve) and the CLI.
package main

import (
	"context"
	"errors"
	"flag"
	"fmt"
	"io"
	"os"

	"github.com/jaeyeom/experimental/devtools/slackwatch"
)

func main() {
	os.Exit(run(os.Args[1:], os.Stdout, os.Stderr))
}

func run(args []string, stdout, stderr io.Writer) int {
	return runWithStdin(args, os.Stdin, stdout, stderr)
}

func runWithStdin(args []string, stdin io.Reader, stdout, stderr io.Writer) int {
	fs := flag.NewFlagSet("slackwatch", flag.ContinueOnError)
	fs.SetOutput(stderr)
	fs.Usage = func() { usage(stderr) }
	configFlag := fs.String("config", "", "config file (default $SLACKWATCH_CONFIG or ~/.config/slackwatch/config.json)")
	if err := fs.Parse(args); err != nil {
		if errors.Is(err, flag.ErrHelp) {
			return 0
		}
		return 2
	}
	args = fs.Args()
	if len(args) == 0 {
		usage(stderr)
		return 2
	}
	configPath := slackwatch.ConfigPath(*configFlag)
	switch args[0] {
	case "help", "-h", "--help":
		usage(stderr)
		return 0
	case "version", "update", "doctor":
		code, _ := newSlackwatchTool(configPath).Handle(context.Background(), args, stdout, stderr)
		return code
	case "skill":
		if len(args) == 2 && args[1] == "triage" {
			cfg, err := slackwatch.LoadConfig(configPath)
			if err != nil {
				return fail(stderr, err)
			}
			return renderTriage(cfg, stdout, stderr)
		}
		code, _ := newSlackwatchTool(configPath).Handle(context.Background(), args, stdout, stderr)
		return code
	case "post":
		return cmdPostWithStdin(configPath, args[1:], stdin, stdout, stderr)
	}
	cmd, ok := commands[args[0]]
	if !ok {
		fmt.Fprintf(stderr, "slackwatch: unknown command %q\n", args[0])
		usage(stderr)
		return 2
	}
	return cmd(configPath, args[1:], stdout, stderr)
}

var commands = map[string]func(configPath string, args []string, stdout, stderr io.Writer) int{
	"serve":         cmdServe,
	"reload-config": cmdReloadConfig,
	"add":           cmdAdd,
	"claim":         cmdClaim,
	"done":          cmdDone,
	"snooze":        cmdSnooze,
	"ack":           cmdAck,
	"ls":            cmdLs,
	"show":          cmdShow,
	"sub":           cmdSub,
	"unsub":         cmdUnsub,
	"subs":          cmdSubs,
	"status":        cmdStatus,
	"inbound":       cmdInbound,
	"notice":        cmdNotice,
	"digest":        cmdDigest,
	"post":          cmdPost,
	"outbox":        cmdOutbox,
	"canned":        cmdCanned,
	"pin":           cmdPin,
}

func usage(w io.Writer) {
	fmt.Fprint(w, `Usage:
  slackwatch [--config path] <command> [args]

Commands:
  slackwatch serve    run the watcher (Socket Mode, catch-up, sweep)
  slackwatch reload-config [--json]
                      revalidate and apply config changes without restarting serve;
                      reports changed restart-only keys as "needs restart" (same as SIGHUP)
  slackwatch add <post> [--owner T] [--purpose S] [--ref R ...] [--until DATE] [--source outbox|hook|manual] [--reopen-on any|addressed] [--owner-unchecked]
                      watch a post; a thread reply is watched on its parent thread
  slackwatch claim <post> --owner T [--purpose S] [--ref R ...]
                      take an unowned or orphaned watch
  slackwatch done <post> [--reason S] [--mute|--no-reopen] [--reopen-on any|addressed]
  slackwatch snooze <post> --until DATE
  slackwatch ack <post>
                      mark every stored reply acknowledged
  slackwatch ls [--owner T] [--state S] [--unacked] [--json]
  slackwatch show <post> [--json]
  slackwatch sub <channel> --owner T [--purpose S] [--until DATE] [--include-self] [--owner-unchecked]
                      notify T of every new message in a channel
  slackwatch unsub <channel> [--owner T]
  slackwatch subs [--json]
  slackwatch status [--json]
                      server heartbeat; exits 1 when down, stale, or undelivered
  slackwatch inbound [--since DUR|DATE] [--json]
                      recorded DMs and mentions
  slackwatch notice mark <notice-id> --no-action|--handled|--escalated [--note S]
                      record a triage outcome on an inbound notice (the id is in the notification)
  slackwatch digest --since DUR|DATE [--outcome no-action|handled|escalated] [--json]
                      marked notices in the window, grouped by channel
  slackwatch post --to <channel-id|#name|@name|user-id|thread-permalink> --text-file F | --stdin | --canned ID [--sha256 HEX] [--owner T] --purpose S [--ref R ...] [--supersedes ID] [--allow-duplicate] [--allow-plain-at] [--owner-unchecked] [--json]
  slackwatch post --forwarded [--json]
                      submit a draft; it is posted only after the user approves
                      the exact text and destination in decide (needs post.mode).
                      In hub mode, forwards the draft to the hub outbox without
                      storing locally. --canned posts a pre-approved text from
                      config without a decide item (thread permalink only).
  slackwatch canned ls [--json]
                      list configured canned responses, hashes, and use counts
  slackwatch outbox ls [--state S] [--json]
  slackwatch outbox show <id> [--json]
                      a submitted draft with its exact text
  slackwatch outbox posted [--manual] <id> <permalink>
                      report a handoff post; slackwatch reads it back and checks it;
                      --manual records a post made by hand (pending or
                      awaiting-handoff; still needs a decide UI approval)
  slackwatch outbox recheck <id>
                      read a mismatch post back again with the current config;
                      a deleted post cancels the record ("post deleted")
  slackwatch outbox poke <decide-id>
                      handle a decide answer now instead of at the next poll
  slackwatch outbox cancel <id> [reason | --reason S]
                      withdraw a draft, or close a mismatch record or a
                      posted record whose message is gone
  slackwatch outbox retry <id> [--force]
                      post a failed direct record once after the checks,
                      or return a handoff record to awaiting-handoff
  slackwatch outbox repair [--channel <id>=<D…> ...]
                      list records stored under a user id, or rewrite the named
                      ones onto those DM channels. Does not call Slack.
                      im:write is not required to post a user id
  slackwatch pin      check the write token with auth.test and pin it in config
  slackwatch skill [triage | install|uninstall|status ...]
                      print or install the agent skill (and slackwatch-triage when inbound is set)
  slackwatch version [--json]
  slackwatch update [--check] [--ref <ref>] [--json]
  slackwatch doctor [--json] [--offline]
  slackwatch help     show this help

<post> is a Slack permalink, a channel and ts, or a watch id.
<channel> is a channel id or #name.
DATE is YYYY-MM-DD (through the end of that day), RFC 3339, or a duration such as 72h.
`)
}

func fail(stderr io.Writer, err error) int {
	fmt.Fprintf(stderr, "slackwatch: %v\n", err)
	return 1
}
