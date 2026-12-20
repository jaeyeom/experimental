package main

import (
	"context"
	"crypto/rand"
	"encoding/hex"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"log/slog"
	"os"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"sync/atomic"
	"text/tabwriter"
	"time"

	"github.com/jaeyeom/experimental/devtools/slackwatch"
	"github.com/slack-go/slack"
)

// newDecider returns the decide client that runs cfg's decideCommand.
// Tests replace it with a fake so they never run the real decide.
var newDecider = func(cfg slackwatch.Config) slackwatch.Decider {
	return slackwatch.DecideCLI{
		Run:        slackwatch.ExecDecide(cfg.DecideArgv()),
		Owner:      cfg.Post.DecideOwnerOrDefault(),
		NotifyPane: cfg.Post.DecideNotifyPane,
	}
}

// slackAPIURL overrides the Slack Web API URL for the posting commands.
// Tests point it at a fake server.
var slackAPIURL = "" //nolint:pkgvar // tests assign it

func newSlackClient(token string) *slack.Client {
	if slackAPIURL != "" {
		return slack.New(token, slack.OptionAPIURL(slackAPIURL))
	}
	return slack.New(token)
}

// slackWriter is slackwatch.SlackWriter over the Slack Web API.
type slackWriter struct{}

func (slackWriter) AuthTest(ctx context.Context, token string) (slackwatch.AuthInfo, error) {
	res, err := newSlackClient(token).AuthTestContext(ctx)
	if err != nil {
		return slackwatch.AuthInfo{}, apiError("auth.test", err)
	}
	return slackwatch.AuthInfo{UserID: res.UserID, URL: res.URL}, nil
}

func (slackWriter) PostMessage(ctx context.Context, token, channel, threadTS, text string) (string, string, error) {
	opts := []slack.MsgOption{slack.MsgOptionText(text, false)}
	if threadTS != "" {
		opts = append(opts, slack.MsgOptionTS(threadTS))
	}
	got, ts, err := newSlackClient(token).PostMessageContext(ctx, channel, opts...)
	if err != nil {
		return "", "", apiError("chat.postMessage", err)
	}
	if got == "" {
		got = channel
	}
	return got, ts, nil
}

// readTokenReader is slackwatch.MessageReader with the read token, which
// it loads on first use.
type readTokenReader struct {
	cfg slackwatch.Config
}

func (r readTokenReader) Message(ctx context.Context, channel, ts, threadTS string) (slackwatch.Message, error) {
	api, err := readClient(r.cfg)
	if err != nil {
		return slackwatch.Message{}, err
	}
	return slackReader{api: api}.Message(ctx, channel, ts, threadTS)
}

func (r readTokenReader) Recent(ctx context.Context, channel, threadTS, oldest string) ([]slackwatch.Message, error) {
	api, err := readClient(r.cfg)
	if err != nil {
		return nil, err
	}
	return slackReader{api: api}.Recent(ctx, channel, threadTS, oldest)
}

func readClient(cfg slackwatch.Config) (*slack.Client, error) {
	if err := slackwatch.CheckTokenFile(cfg.TokenFile); err != nil {
		return nil, err //nolint:wrapcheck // Already descriptive.
	}
	tokens, err := slackwatch.LoadTokens(cfg.TokenFile)
	if err != nil {
		return nil, err //nolint:wrapcheck // Already descriptive.
	}
	return newSlackClient(tokens.UserToken), nil
}

// lookupChannelName returns #name for a channel id, or "" when it is
// unknown, such as without a token file or for a DM. A name it learns
// is stored in the channel cache.
func lookupChannelName(cfg slackwatch.Config, store *slackwatch.Store, id string) string {
	if cfg.TokenFile == "" {
		return ""
	}
	api, err := readClient(cfg)
	if err != nil {
		return ""
	}
	ch, err := api.GetConversationInfoContext(context.Background(), &slack.GetConversationInfoInput{ChannelID: id})
	if err != nil || ch.Name == "" {
		return ""
	}
	if store != nil {
		if err := store.PutChannel(ch.Name, id, time.Now()); err != nil {
			return "#" + ch.Name
		}
	}
	return "#" + ch.Name
}

// newOutbox builds the outbox engine for configPath. It rereads the
// config before posting, so a new slackwatch pin takes effect at once.
func newOutbox(configPath string, cfg slackwatch.Config, store *slackwatch.Store, logger *slog.Logger, stderr io.Writer) *slackwatch.Outbox {
	lookup := channelLookup(cfg, store, stderr)
	if stderr == nil && logger != nil {
		lookup.OnWait = func(d time.Duration) {
			logger.Info(fmt.Sprintf("rate limited, waiting %s…", d))
		}
	}
	var info slackwatch.UserInfoGetter
	if cfg.TokenFile != "" {
		info = tokenUserInfo{cfg: cfg}
	}
	return &slackwatch.Outbox{
		Store:    store,
		Config:   cfg,
		Reload:   func() (slackwatch.Config, error) { return slackwatch.LoadConfig(configPath) },
		Decide:   newDecider(cfg),
		Notifier: &slackwatch.Notifier{Store: store, Config: cfg, Logger: logger},
		Writer:   slackWriter{},
		Reader:   readTokenReader{cfg: cfg},
		Now:      time.Now,
		Logger:   logger,
		Channels: &lookup,
		Users:    userLookup(cfg, store, stderr),
		Names:    slackwatch.NewNames(cfg.Names, store, info, logger),
	}
}

// withOutbox opens the store and runs f with the outbox engine.
func withOutbox(configPath string, stderr io.Writer, f func(*slackwatch.Outbox) error) int {
	cfg, store, err := openStore(configPath)
	if err != nil {
		return fail(stderr, err)
	}
	defer store.Close()
	if err := f(newOutbox(configPath, cfg, store, slog.New(slog.NewTextHandler(stderr, nil)), stderr)); err != nil {
		var dup *slackwatch.DuplicatePostError
		var plainAt *slackwatch.PlainAtMentionError
		if errors.As(err, &dup) || errors.As(err, &plainAt) {
			return usageErr(stderr, err)
		}
		return fail(stderr, err)
	}
	return 0
}

// destination resolves --to: a channel id, a #name, an @name, a user
// id, or a message permalink, whose thread the post replies in.
// A user id is stored as itself and posted with chat.postMessage.
// The D… id comes back in that response. An @name that cannot be
// resolved returns before the caller stores a record.
func destination(cfg slackwatch.Config, store *slackwatch.Store, to string, stderr io.Writer) (slackwatch.Draft, error) {
	var d slackwatch.Draft
	d.RequestedTo = to
	switch {
	case strings.HasPrefix(to, "#"):
		id, err := resolveChannel(cfg, store, strings.TrimPrefix(to, "#"), stderr)
		if err != nil {
			return d, err
		}
		d.Channel, d.DestName = id, to
		return d, nil
	case strings.HasPrefix(to, "@"):
		return openNamedDM(cfg, store, to, stderr)
	case slackwatch.UserID(to):
		d.Channel = to
		return d, nil
	case strings.Contains(to, "://"):
		p, err := slackwatch.ParsePost([]string{to})
		if err != nil {
			return d, err //nolint:wrapcheck // Already descriptive.
		}
		d.Channel, d.ThreadTS, d.ParentLink = p.Channel, p.ThreadTS, to
		if d.ThreadTS == "" {
			d.ThreadTS = p.TS
		} else {
			teamURL, err := store.TeamURL()
			if err != nil {
				return d, err //nolint:wrapcheck // Already descriptive.
			}
			if link := slackwatch.Permalink(teamURL, p.Channel, p.ThreadTS, ""); link != "" {
				d.ParentLink = link
			}
		}
	case slackwatch.ValidChannel(to):
		d.Channel = to
	default:
		return d, fmt.Errorf("--to %q is not a channel id, #name, @name, user id, or thread permalink", to)
	}
	d.DestName = lookupChannelName(cfg, store, d.Channel)
	return d, nil
}

// openNamedDM resolves @name, or an email when the name contains @,
// to a user id. The post then uses that id the same way as --to U….
// A missing_scope from the lookup is refused with a hint to pass the id.
func openNamedDM(cfg slackwatch.Config, store *slackwatch.Store, to string, stderr io.Writer) (slackwatch.Draft, error) {
	var d slackwatch.Draft
	d.RequestedTo = to
	d.DestName = to
	name := strings.TrimPrefix(to, "@")
	var userID string
	var err error
	if strings.Contains(name, "@") {
		userID, err = lookupEmail(cfg, name)
	} else {
		userID, err = resolveUser(cfg, store, name, stderr)
	}
	if err != nil {
		return d, scopeHint(to, err)
	}
	d.Channel = userID
	return d, nil
}

// scopeHint replaces a missing_scope lookup error with the user-id hint.
func scopeHint(to string, err error) error {
	if err == nil || !strings.Contains(err.Error(), "missing_scope") {
		return err
	}
	return fmt.Errorf("cannot resolve %s without the im:write/users:read scope; pass the user id (U…) instead", to)
}

func resolveUser(cfg slackwatch.Config, store *slackwatch.Store, name string, stderr io.Writer) (string, error) {
	lookup := userLookup(cfg, store, stderr)
	if lookup == nil {
		return "", fmt.Errorf("resolving @%s needs tokenFile; pass the user id instead", name)
	}
	return lookup.UserID(context.Background(), name) //nolint:wrapcheck // Already names the user.
}

func userLookup(cfg slackwatch.Config, store *slackwatch.Store, stderr io.Writer) *slackwatch.UserLookup {
	if cfg.TokenFile == "" {
		return nil
	}
	lookup := slackwatch.UserLookup{
		Store: store, List: tokenUserList{cfg: cfg}, Now: time.Now,
		TTL: cfg.ChannelCacheTTL.Duration, MaxWait: cfg.ChannelLookupWait.Duration, Sleep: waitFor,
	}
	if stderr != nil {
		lookup.OnWait = func(d time.Duration) {
			fmt.Fprintf(stderr, "rate limited, waiting %s…\n", d)
		}
	}
	return &lookup
}

func lookupEmail(cfg slackwatch.Config, email string) (string, error) {
	api, err := readClient(cfg)
	if err != nil {
		return "", err
	}
	return slackReader{api: api}.UserByEmail(context.Background(), email)
}

// tokenUserList lists users with the user token.
type tokenUserList struct {
	cfg slackwatch.Config
}

func (t tokenUserList) ListUsers(ctx context.Context, cursor string) (slackwatch.UserPage, error) {
	api, err := readClient(t.cfg)
	if err != nil {
		return slackwatch.UserPage{}, err
	}
	return slackReader{api: api}.ListUsers(ctx, cursor)
}

// tokenUserInfo reads a single user with the user token.
type tokenUserInfo struct {
	cfg slackwatch.Config
}

func (t tokenUserInfo) UserInfo(ctx context.Context, id string) (slackwatch.NamedUser, error) {
	api, err := readClient(t.cfg)
	if err != nil {
		return slackwatch.NamedUser{}, err
	}
	return slackReader{api: api}.UserInfo(ctx, id)
}

type postFlags struct {
	to, textFile, canned, purpose, sha256                             string
	owner                                                             optString
	refs                                                              stringList
	supersedes                                                        int64
	stdin, forwarded, allowDuplicate, allowPlainAt, unchecked, asJSON bool
}

type submittedPost struct {
	to             string
	text           string
	canned         string
	owner          string
	ownerUnchecked bool
	purpose        string
	refs           []string
	supersedes     int64
	allowDuplicate bool
	allowPlainAt   bool
}

func parsePostFlags(args []string, stderr io.Writer) (postFlags, int) {
	var f postFlags
	fs := newFlagSet("post", stderr)
	fs.StringVar(&f.to, "to", "", "channel id, #name, @name, user id, or thread permalink (required)")
	fs.StringVar(&f.textFile, "text-file", "", "file holding the exact text to post (required unless --stdin or --canned)")
	fs.BoolVar(&f.stdin, "stdin", false, "read exact text to post from stdin")
	fs.StringVar(&f.canned, "canned", "", "id of a pre-approved canned response from config")
	fs.StringVar(&f.sha256, "sha256", "", "expected hex SHA-256 of the post text")
	fs.BoolVar(&f.forwarded, "forwarded", false, "read a forwarded JSON draft from stdin")
	fs.Var(&f.owner, "owner", "agent that gets the replies (default: caller's single held name)")
	fs.StringVar(&f.purpose, "purpose", "", "what the post is for (required)")
	fs.Var(&f.refs, "ref", "reference such as an issue or PR (repeatable)")
	supersedes := fs.String("supersedes", "", "outbox id this draft replaces")
	fs.BoolVar(&f.allowDuplicate, "allow-duplicate", false, "submit even when an identical pending, awaiting-handoff, or recently posted draft exists")
	fs.BoolVar(&f.allowPlainAt, "allow-plain-at", false, "submit even when text contains plain-text @mentions without a <@U…> token")
	fs.BoolVar(&f.unchecked, "owner-unchecked", false, "accept --owner without checking caller's held names (requires --owner)")
	fs.BoolVar(&f.asJSON, "json", false, "print the outbox record as JSON")
	pos, err := parseInterspersed(fs, args)
	if err != nil {
		return f, 2
	}
	if len(pos) != 0 {
		return f, usageErr(stderr, errors.New("post takes no arguments"))
	}
	if f.forwarded {
		return validateForwardedFlags(f, *supersedes, stderr)
	}
	return validateRegularPostFlags(&f, *supersedes, stderr)
}

func validateForwardedFlags(f postFlags, supersedes string, stderr io.Writer) (postFlags, int) {
	if f.to != "" || f.textFile != "" || f.stdin || f.canned != "" || f.sha256 != "" ||
		f.owner.set || f.purpose != "" || len(f.refs) > 0 || supersedes != "" ||
		f.allowDuplicate || f.allowPlainAt || f.unchecked {
		return f, usageErr(stderr, errors.New("--forwarded reads all draft fields from stdin and cannot be combined with draft flags"))
	}
	return f, 0
}

func validateRegularPostFlags(f *postFlags, supersedes string, stderr io.Writer) (postFlags, int) {
	sources := 0
	for _, set := range []bool{f.textFile != "", f.stdin, f.canned != ""} {
		if set {
			sources++
		}
	}
	switch {
	case sources > 1:
		return *f, usageErr(stderr, errors.New("post takes only one of --text-file, --stdin, or --canned"))
	case f.canned != "" && f.sha256 != "":
		return *f, usageErr(stderr, errors.New("--sha256 cannot be used with --canned"))
	case f.to == "", sources == 0, f.purpose == "":
		return *f, usageErr(stderr, errors.New("post needs --to, --text-file or --stdin or --canned, and --purpose"))
	case f.unchecked && (!f.owner.set || strings.TrimSpace(f.owner.v) == ""):
		return *f, usageErr(stderr, errors.New("--owner is required when --owner-unchecked is set"))
	case f.owner.set && strings.TrimSpace(f.owner.v) == "":
		return *f, usageErr(stderr, errors.New("--owner must not be empty"))
	}
	f.sha256 = strings.ToLower(strings.TrimSpace(f.sha256))
	if supersedes != "" {
		id, err := outboxID(supersedes)
		if err != nil {
			return *f, usageErr(stderr, err)
		}
		f.supersedes = id
	}
	return *f, 0
}

func cmdPost(configPath string, args []string, stdout, stderr io.Writer) int {
	return cmdPostWithStdin(configPath, args, os.Stdin, stdout, stderr)
}

func cmdPostWithStdin(configPath string, args []string, stdin io.Reader, stdout, stderr io.Writer) int {
	f, code := parsePostFlags(args, stderr)
	if code != 0 {
		return code
	}
	cfg, err := slackwatch.LoadConfig(configPath)
	if err != nil {
		return fail(stderr, err)
	}
	if err := cfg.CheckPost(); err != nil {
		return fail(stderr, err)
	}
	if f.forwarded {
		return cmdPostForwarded(configPath, cfg, f, stdin, stdout, stderr)
	}
	if cfg.Post.Mode == slackwatch.PostModeHub {
		return forwardPostFromSatellite(cfg, f, stdin, stdout, stderr)
	}
	owner, _, code := resolveCallerOwner(cfg, f.owner.v, f.owner.set, f.unchecked, true, stderr)
	if code != 0 {
		return code
	}
	text, code := loadPostTextWithCheck(cfg, f, stdin, stderr)
	if code != 0 {
		return code
	}
	return submitToOutbox(configPath, cfg, submittedPost{
		to: f.to, text: text, canned: f.canned, owner: owner, ownerUnchecked: f.unchecked,
		purpose: f.purpose, refs: f.refs, supersedes: f.supersedes,
		allowDuplicate: f.allowDuplicate, allowPlainAt: f.allowPlainAt,
	}, f.asJSON, stdout, stderr)
}

func cmdPostForwarded(configPath string, cfg slackwatch.Config, f postFlags, stdin io.Reader, stdout, stderr io.Writer) int {
	if cfg.Post.Mode == slackwatch.PostModeHub {
		return fail(stderr, errors.New("post --forwarded cannot run when post.mode is hub"))
	}
	req, err := slackwatch.DecodeForwardedDraft(stdin)
	if err != nil {
		return usageErr(stderr, err)
	}
	if req.Canned != "" {
		if err := validateCannedDestination(cfg, req.To, req.Canned); err != nil {
			return fail(stderr, err)
		}
	}
	return submitToOutbox(configPath, cfg, submittedPost{
		to: req.To, text: req.Text, canned: req.Canned, owner: req.Owner, ownerUnchecked: req.OwnerUnchecked,
		purpose: req.Purpose, refs: req.Refs, supersedes: req.Supersedes,
		allowDuplicate: req.AllowDuplicate, allowPlainAt: req.AllowPlainAt,
	}, f.asJSON, stdout, stderr)
}

func forwardPostFromSatellite(cfg slackwatch.Config, f postFlags, stdin io.Reader, stdout, stderr io.Writer) int {
	owner, _, code := resolveCallerOwner(cfg, f.owner.v, f.owner.set, f.unchecked, true, stderr)
	if code != 0 {
		return code
	}
	req := slackwatch.ForwardedDraft{
		To: f.to, Canned: f.canned, Owner: owner, OwnerUnchecked: f.unchecked,
		Purpose: f.purpose, Refs: f.refs, Supersedes: f.supersedes,
		AllowDuplicate: f.allowDuplicate, AllowPlainAt: f.allowPlainAt,
	}
	if f.canned == "" {
		text, code := loadPlainPostText(f, stdin, stderr)
		if code != 0 {
			return code
		}
		req.Text = text
		req.SHA256 = slackwatch.TextHash(text)
	}
	rec, err := slackwatch.ForwardDraft(context.Background(), cfg.Post.HubCommand, req)
	if err != nil {
		if hubErr, ok := errors.AsType[*slackwatch.HubError](err); ok {
			if hubErr.Stderr != "" {
				fmt.Fprintln(stderr, hubErr.Stderr)
			} else {
				fmt.Fprintf(stderr, "slackwatch: %v\n", err)
			}
			return hubErr.ExitCode
		}
		return fail(stderr, err)
	}
	return printPostResult(stdout, stderr, rec, f.asJSON)
}

func submitToOutbox(configPath string, cfg slackwatch.Config, in submittedPost, asJSON bool, stdout, stderr io.Writer) int {
	var created slackwatch.OutboxRecord
	if code := withOutbox(configPath, stderr, func(o *slackwatch.Outbox) error {
		d, err := destination(cfg, o.Store, in.to, stderr)
		if err != nil {
			return err
		}
		d.Text, d.CannedID, d.Owner, d.Purpose, d.Refs = in.text, in.canned, in.owner, in.purpose, in.refs
		d.Supersedes, d.AllowDuplicate, d.AllowPlainAt, d.OwnerUnchecked = in.supersedes, in.allowDuplicate, in.allowPlainAt, in.ownerUnchecked
		r, err := o.Submit(context.Background(), d)
		if err != nil {
			return err //nolint:wrapcheck // Already descriptive.
		}
		created = r
		return nil
	}); code != 0 {
		return code
	}
	return printPostResult(stdout, stderr, created, asJSON)
}

func printPostResult(stdout, stderr io.Writer, r slackwatch.OutboxRecord, asJSON bool) int {
	if asJSON {
		return writeJSON(stdout, stderr, r)
	}
	if r.CannedID != "" {
		printCannedSubmit(stdout, r)
		return 0
	}
	fmt.Fprintf(stdout, "outbox %d pending approval in decide item %s\n", r.ID, r.DecideID)
	return 0
}

func loadPostTextWithCheck(cfg slackwatch.Config, f postFlags, stdin io.Reader, stderr io.Writer) (string, int) {
	if f.canned != "" {
		if err := validateCannedDestination(cfg, f.to, f.canned); err != nil {
			return "", fail(stderr, err)
		}
		return "", 0
	}
	return loadPlainPostText(f, stdin, stderr)
}

func validateCannedDestination(cfg slackwatch.Config, to, canned string) error {
	entry, ok := cfg.CannedByID(canned)
	if !ok {
		return fmt.Errorf("unknown canned response %q", canned)
	}
	if !strings.Contains(to, "://") {
		return fmt.Errorf("canned response %q (%s) requires a thread permalink, not a channel, DM, or user", entry.ID, entry.Scope)
	}
	return nil
}

func loadPlainPostText(f postFlags, stdin io.Reader, stderr io.Writer) (string, int) {
	var (
		raw []byte
		err error
	)
	if f.stdin {
		raw, err = io.ReadAll(stdin)
		if err != nil {
			return "", fail(stderr, fmt.Errorf("read --stdin: %w", err))
		}
	} else {
		raw, err = os.ReadFile(f.textFile)
		if err != nil {
			return "", fail(stderr, fmt.Errorf("read --text-file: %w", err))
		}
	}
	text := string(raw)
	if err := slackwatch.ValidatePostText(text); err != nil {
		return "", usageErr(stderr, err)
	}
	if f.sha256 != "" {
		if got := slackwatch.TextHash(text); got != f.sha256 {
			return "", usageErr(stderr, fmt.Errorf("sha256 mismatch: expected %q, got %q", f.sha256, got))
		}
	}
	return text, 0
}

func printCannedSubmit(stdout io.Writer, r slackwatch.OutboxRecord) {
	switch r.State {
	case slackwatch.OutboxPosted:
		fmt.Fprintf(stdout, "outbox %d posted (canned %s); watch %d\n", r.ID, r.CannedID, r.WatchID)
	case slackwatch.OutboxAwaitingHandoff:
		fmt.Fprintf(stdout, "outbox %d awaiting-handoff (canned %s)\n", r.ID, r.CannedID)
	default:
		if r.Reason != "" {
			fmt.Fprintf(stdout, "outbox %d %s (canned %s): %s\n", r.ID, r.State, r.CannedID, r.Reason)
			return
		}
		fmt.Fprintf(stdout, "outbox %d %s (canned %s)\n", r.ID, r.State, r.CannedID)
	}
}

func cmdCanned(configPath string, args []string, stdout, stderr io.Writer) int {
	if len(args) == 0 {
		return usageErr(stderr, errors.New("canned needs ls"))
	}
	if args[0] != "ls" {
		return usageErr(stderr, fmt.Errorf("unknown canned command %q; want ls", args[0]))
	}
	return cmdCannedLs(configPath, args[1:], stdout, stderr)
}

type cannedListItem struct {
	ID       string `json:"id"`
	Scope    string `json:"scope"`
	TextHash string `json:"textHash"`
	Uses     int    `json:"uses"`
}

func cmdCannedLs(configPath string, args []string, stdout, stderr io.Writer) int {
	fs := newFlagSet("canned ls", stderr)
	asJSON := fs.Bool("json", false, "print JSON")
	pos, err := parseInterspersed(fs, args)
	if err != nil {
		return 2
	}
	if len(pos) != 0 {
		return usageErr(stderr, errors.New("canned ls takes no arguments"))
	}
	cfg, store, err := openStore(configPath)
	if err != nil {
		return fail(stderr, err)
	}
	defer store.Close()
	uses, err := store.CannedUseCounts()
	if err != nil {
		return fail(stderr, err)
	}
	items := make([]cannedListItem, 0, len(cfg.Canned))
	for _, c := range cfg.Canned {
		items = append(items, cannedListItem{
			ID:       c.ID,
			Scope:    c.Scope,
			TextHash: slackwatch.TextHash(c.Text),
			Uses:     uses[c.ID],
		})
	}
	if *asJSON {
		return writeJSON(stdout, stderr, items)
	}
	tw := tabwriter.NewWriter(stdout, 0, 0, 2, ' ', 0)
	fmt.Fprintln(tw, "ID\tSCOPE\tSHA256\tUSES")
	for _, it := range items {
		fmt.Fprintf(tw, "%s\t%s\t%s\t%d\n", it.ID, it.Scope, it.TextHash, it.Uses)
	}
	if err := tw.Flush(); err != nil {
		return fail(stderr, err)
	}
	return 0
}

func cmdOutbox(configPath string, args []string, stdout, stderr io.Writer) int {
	if len(args) == 0 {
		return usageErr(stderr, errors.New("outbox needs ls, show, posted, recheck, poke, cancel, retry, or repair"))
	}
	sub, ok := map[string]func(string, []string, io.Writer, io.Writer) int{
		"ls":      cmdOutboxLs,
		"show":    cmdOutboxShow,
		"posted":  cmdOutboxPosted,
		"recheck": cmdOutboxRecheck,
		"poke":    cmdOutboxPoke,
		"cancel":  cmdOutboxCancel,
		"retry":   cmdOutboxRetry,
		"repair":  cmdOutboxRepair,
	}[args[0]]
	if !ok {
		return usageErr(stderr, fmt.Errorf("unknown outbox command %q; want ls, show, posted, recheck, poke, cancel, retry, or repair", args[0]))
	}
	return sub(configPath, args[1:], stdout, stderr)
}

func outboxID(s string) (int64, error) {
	id, err := strconv.ParseInt(s, 10, 64)
	if err != nil || id <= 0 {
		return 0, fmt.Errorf("invalid outbox id %q", s)
	}
	return id, nil
}

func cmdOutboxLs(configPath string, args []string, stdout, stderr io.Writer) int {
	fs := newFlagSet("outbox ls", stderr)
	state := fs.String("state", "", "only records in this state: "+strings.Join(slackwatch.OutboxStates, ", "))
	asJSON := fs.Bool("json", false, "print JSON")
	pos, err := parseInterspersed(fs, args)
	if err != nil {
		return 2
	}
	if len(pos) != 0 {
		return usageErr(stderr, errors.New("outbox ls takes no arguments"))
	}
	if *state != "" && !slices.Contains(slackwatch.OutboxStates, *state) {
		return usageErr(stderr, fmt.Errorf("--state must be one of %s", strings.Join(slackwatch.OutboxStates, ", ")))
	}
	_, store, err := openStore(configPath)
	if err != nil {
		return fail(stderr, err)
	}
	defer store.Close()
	recs, err := store.ListOutbox(*state)
	if err != nil {
		return fail(stderr, err)
	}
	if *asJSON {
		return writeJSON(stdout, stderr, recs)
	}
	tw := tabwriter.NewWriter(stdout, 0, 0, 2, ' ', 0)
	fmt.Fprintln(tw, "ID\tSTATE\tOWNER\tPURPOSE\tDESTINATION\tDECIDE\tWATCH\tREASON")
	for _, r := range recs {
		watch := ""
		if r.WatchID != 0 {
			watch = strconv.FormatInt(r.WatchID, 10)
		}
		approval := r.DecideID
		if r.CannedID != "" {
			approval = "canned:" + r.CannedID
		}
		fmt.Fprintf(tw, "%d\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n", r.ID, r.State, r.Owner, r.Purpose, dest(r), approval, watch, r.Reason)
	}
	if err := tw.Flush(); err != nil {
		return fail(stderr, err)
	}
	return 0
}

func dest(r slackwatch.OutboxRecord) string {
	d := r.Channel
	if r.DestName != "" {
		d = r.DestName
	}
	if r.ThreadTS != "" {
		d += " thread " + r.ThreadTS
	}
	return d
}

func cmdOutboxShow(configPath string, args []string, stdout, stderr io.Writer) int {
	fs := newFlagSet("outbox show", stderr)
	asJSON := fs.Bool("json", false, "print JSON")
	pos, err := parseInterspersed(fs, args)
	if err != nil {
		return 2
	}
	if len(pos) != 1 {
		return usageErr(stderr, errors.New("outbox show needs one outbox id"))
	}
	id, err := outboxID(pos[0])
	if err != nil {
		return usageErr(stderr, err)
	}
	_, store, err := openStore(configPath)
	if err != nil {
		return fail(stderr, err)
	}
	defer store.Close()
	r, err := store.GetOutbox(id)
	if err != nil {
		return fail(stderr, err)
	}
	r.SupersededBy, err = store.SupersededBy(id)
	if err != nil {
		return fail(stderr, err)
	}
	r.DuplicatedBy, err = store.DuplicatedBy(r)
	if err != nil {
		return fail(stderr, err)
	}
	if *asJSON {
		return writeJSON(stdout, stderr, r)
	}
	printOutbox(stdout, r)
	return 0
}

func printOutbox(stdout io.Writer, r slackwatch.OutboxRecord) {
	fmt.Fprintf(stdout, "outbox %d  %s\n", r.ID, r.State)
	printOutboxRelations(stdout, r)
	fmt.Fprintf(stdout, "destination: %s (channel %s)\n", dest(r), r.Channel)
	if r.RequestedTo != "" && r.RequestedTo != r.Channel && r.RequestedTo != r.DestName {
		fmt.Fprintf(stdout, "requested: %s\n", r.RequestedTo)
	}
	if r.ParentLink != "" {
		fmt.Fprintf(stdout, "thread: %s\n", r.ParentLink)
	}
	fmt.Fprintf(stdout, "owner: %s\npurpose: %s\nrefs: %s\ndecide: %s\n",
		r.Owner, r.Purpose, strings.Join(r.Refs, ", "), r.DecideID)
	if r.CannedID != "" {
		fmt.Fprintf(stdout, "canned: %s\n", r.CannedID)
	}
	fmt.Fprintf(stdout, "sha256: %s\n", r.TextHash)
	if r.Answer != "" {
		fmt.Fprintf(stdout, "answer: %s\n", r.Answer)
	}
	if r.Permalink != "" {
		fmt.Fprintf(stdout, "posted: %s\n", r.Permalink)
	}
	if r.WatchID != 0 {
		fmt.Fprintf(stdout, "watch: %d\n", r.WatchID)
	}
	if r.Manual {
		fmt.Fprintln(stdout, "manual: true")
	}
	if r.AllowDuplicate {
		fmt.Fprintln(stdout, "allow-duplicate: true")
	}
	if r.OwnerUnchecked {
		fmt.Fprintln(stdout, "owner-unchecked: true")
	}
	fmt.Fprintln(stdout, "text (post it verbatim):")
	fmt.Fprint(stdout, r.Text)
	if !strings.HasSuffix(r.Text, "\n") {
		fmt.Fprintln(stdout)
	}
}

func printOutboxRelations(stdout io.Writer, r slackwatch.OutboxRecord) {
	if r.Reason != "" {
		fmt.Fprintf(stdout, "reason: %s\n", r.Reason)
	}
	if r.Supersedes != 0 {
		fmt.Fprintf(stdout, "supersedes %d\n", r.Supersedes)
	}
	if r.SupersededBy != 0 {
		fmt.Fprintf(stdout, "superseded by %d\n", r.SupersededBy)
	}
	for _, d := range r.DuplicatedBy {
		fmt.Fprintf(stdout, "duplicated by %d (%s)\n", d.ID, d.State)
	}
}

func cmdOutboxPosted(configPath string, args []string, stdout, stderr io.Writer) int {
	fs := newFlagSet("outbox posted", stderr)
	manual := fs.Bool("manual", false, "record a post made by hand; a pending record needs a decide UI approval")
	pos, err := parseInterspersed(fs, args)
	if err != nil {
		return 2
	}
	if len(pos) != 2 {
		return usageErr(stderr, errors.New("outbox posted needs an outbox id and a permalink"))
	}
	id, err := outboxID(pos[0])
	if err != nil {
		return usageErr(stderr, err)
	}
	return withOutbox(configPath, stderr, func(o *slackwatch.Outbox) error {
		posted := o.Posted
		if *manual {
			posted = o.PostedManual
		}
		r, err := posted(context.Background(), id, pos[1])
		if err != nil {
			return err //nolint:wrapcheck // Already descriptive.
		}
		if r.State == slackwatch.OutboxMismatch {
			fmt.Fprintf(stdout, "outbox %d mismatch: %s; watch %d flagged\n", r.ID, r.Reason, r.WatchID)
			return nil
		}
		fmt.Fprintf(stdout, "outbox %d posted; watch %d\n", r.ID, r.WatchID)
		return nil
	})
}

func cmdOutboxRecheck(configPath string, args []string, stdout, stderr io.Writer) int {
	pos, err := parseInterspersed(newFlagSet("outbox recheck", stderr), args)
	if err != nil {
		return 2
	}
	if len(pos) != 1 {
		return usageErr(stderr, errors.New("outbox recheck needs one outbox id"))
	}
	id, err := outboxID(pos[0])
	if err != nil {
		return usageErr(stderr, err)
	}
	return withOutbox(configPath, stderr, func(o *slackwatch.Outbox) error {
		r, err := o.Recheck(context.Background(), id)
		if err != nil {
			return err //nolint:wrapcheck // Already descriptive.
		}
		if r.State == slackwatch.OutboxCancelled {
			fmt.Fprintf(stdout, "outbox %d cancelled: %s\n", r.ID, r.Reason)
			return nil
		}
		fmt.Fprintf(stdout, "outbox %d posted\n", r.ID)
		return nil
	})
}

func cmdOutboxPoke(configPath string, args []string, stdout, stderr io.Writer) int {
	pos, err := parseInterspersed(newFlagSet("outbox poke", stderr), args)
	if err != nil {
		return 2
	}
	if len(pos) != 1 {
		return usageErr(stderr, errors.New("outbox poke needs one decide id"))
	}
	return withOutbox(configPath, stderr, func(o *slackwatch.Outbox) error {
		if err := o.Poke(context.Background(), pos[0]); err != nil {
			return err //nolint:wrapcheck // Already descriptive.
		}
		r, err := o.Store.ListOutbox("")
		if err != nil {
			return err //nolint:wrapcheck // Already descriptive.
		}
		for _, rec := range r {
			if rec.DecideID == pos[0] {
				fmt.Fprintf(stdout, "outbox %d %s\n", rec.ID, rec.State)
			}
		}
		return nil
	})
}

func cmdOutboxCancel(configPath string, args []string, stdout, stderr io.Writer) int {
	fs := newFlagSet("outbox cancel", stderr)
	reason := fs.String("reason", "", "why the draft is withdrawn")
	pos, err := parseInterspersed(fs, args)
	if err != nil {
		return 2
	}
	if len(pos) < 1 || len(pos) > 2 {
		return usageErr(stderr, errors.New("outbox cancel needs one outbox id and an optional reason"))
	}
	if len(pos) == 2 {
		if *reason != "" {
			return usageErr(stderr, errors.New("outbox cancel takes the reason once, as an argument or --reason"))
		}
		*reason = pos[1]
	}
	id, err := outboxID(pos[0])
	if err != nil {
		return usageErr(stderr, err)
	}
	return withOutbox(configPath, stderr, func(o *slackwatch.Outbox) error {
		r, err := o.Cancel(context.Background(), id, *reason)
		if err != nil {
			return err //nolint:wrapcheck // Already descriptive.
		}
		fmt.Fprintf(stdout, "outbox %d cancelled\n", r.ID)
		return nil
	})
}

func cmdOutboxRetry(configPath string, args []string, stdout, stderr io.Writer) int {
	fs := newFlagSet("outbox retry", stderr)
	force := fs.Bool("force", false, "retry even when a newer item to the same destination has the same or similar text")
	pos, err := parseInterspersed(fs, args)
	if err != nil {
		return 2
	}
	if len(pos) != 1 {
		return usageErr(stderr, errors.New("outbox retry needs one outbox id"))
	}
	id, err := outboxID(pos[0])
	if err != nil {
		return usageErr(stderr, err)
	}
	return withOutbox(configPath, stderr, func(o *slackwatch.Outbox) error {
		r, err := o.Retry(context.Background(), id, *force)
		var dup *slackwatch.DuplicateError
		if errors.As(err, &dup) {
			for _, d := range dup.Dups {
				if d.Similar {
					fmt.Fprintf(stderr, "warning: outbox %d (%s) has a similar text, possibly an edit\n", d.ID, d.State)
				}
			}
		}
		if err != nil {
			return err //nolint:wrapcheck // Already descriptive.
		}
		fmt.Fprintf(stdout, "outbox %d %s\n", r.ID, r.State)
		return nil
	})
}

func cmdOutboxRepair(configPath string, args []string, stdout, stderr io.Writer) int {
	fs := newFlagSet("outbox repair", stderr)
	var channels stringList
	fs.Var(&channels, "channel", "outbox id and DM channel, as <id>=<D…> (repeatable)")
	pos, err := parseInterspersed(fs, args)
	if err != nil {
		return 2
	}
	if len(pos) != 0 {
		return usageErr(stderr, errors.New("outbox repair takes no arguments"))
	}
	if len(channels) == 0 {
		return withOutbox(configPath, stderr, func(o *slackwatch.Outbox) error {
			return listDMRepairs(stdout, o)
		})
	}
	items, err := repairMappings(channels)
	if err != nil {
		return usageErr(stderr, err)
	}
	return withOutbox(configPath, stderr, func(o *slackwatch.Outbox) error {
		return applyDMRepairs(stdout, o, items)
	})
}

func listDMRepairs(stdout io.Writer, o *slackwatch.Outbox) error {
	rows, err := o.ListDMRepairs()
	if err != nil {
		return err //nolint:wrapcheck // Already descriptive.
	}
	for _, row := range rows {
		if row.Ignored {
			fmt.Fprintf(stdout, "%d %s skipped (ignored channel)\n", row.ID, row.Channel)
			continue
		}
		fmt.Fprintf(stdout, "%d %s\n", row.ID, row.Channel)
	}
	return nil
}

type dmMapping struct {
	id int64
	dm string
}

func repairMappings(channels []string) ([]dmMapping, error) {
	items := make([]dmMapping, 0, len(channels))
	for _, c := range channels {
		idPart, dm, ok := strings.Cut(c, "=")
		if !ok || idPart == "" || dm == "" {
			return nil, fmt.Errorf("outbox repair --channel %q wants <id>=<D…>", c)
		}
		id, err := outboxID(idPart)
		if err != nil {
			return nil, err
		}
		items = append(items, dmMapping{id: id, dm: dm})
	}
	return items, nil
}

func applyDMRepairs(stdout io.Writer, o *slackwatch.Outbox, items []dmMapping) error {
	var errs []error
	for _, it := range items {
		err := o.RepairDM(it.id, it.dm)
		if errors.Is(err, slackwatch.ErrIgnoredDM) {
			r, gerr := o.Store.GetOutbox(it.id)
			channel := ""
			if gerr == nil {
				channel = r.Channel
			}
			fmt.Fprintf(stdout, "%d %s skipped (ignored channel)\n", it.id, channel)
			continue
		}
		if err != nil {
			errs = append(errs, err)
			continue
		}
		fmt.Fprintf(stdout, "repaired %d to %s\n", it.id, it.dm)
	}
	return errors.Join(errs...)
}

// cmdPin checks the write token with auth.test and writes its pin to
// the config. It also re-enables posting.
func cmdPin(configPath string, args []string, stdout, stderr io.Writer) int {
	if len(args) != 0 {
		return usageErr(stderr, errors.New("pin takes no arguments"))
	}
	cfg, err := slackwatch.LoadConfig(configPath)
	if err != nil {
		return fail(stderr, err)
	}
	if cfg.Post.Mode == slackwatch.PostModeHub {
		return fail(stderr, errors.New("pin is not used in hub mode: the hub daemon holds the write token"))
	}
	if cfg.Post.ExpectUser == "" || cfg.Post.WriteTokenFile == "" {
		return fail(stderr, errors.New("pin needs post.expectUser and post.writeTokenFile in slackwatch config"))
	}
	token, err := slackwatch.LoadWriteToken(cfg.Post.WriteTokenFile)
	if err != nil {
		return fail(stderr, err)
	}
	auth, err := slackWriter{}.AuthTest(context.Background(), token)
	if err != nil {
		return fail(stderr, err)
	}
	if auth.UserID != cfg.Post.ExpectUser {
		return fail(stderr, fmt.Errorf("the write token belongs to %s, not post.expectUser %s; config unchanged", auth.UserID, cfg.Post.ExpectUser))
	}
	salt := cfg.Post.PinSalt
	if salt == "" {
		b := make([]byte, 16)
		if _, err := rand.Read(b); err != nil {
			return fail(stderr, err)
		}
		salt = hex.EncodeToString(b)
	}
	if err := writePin(configPath, salt, slackwatch.Pin(salt, token)); err != nil {
		return fail(stderr, err)
	}
	store, err := slackwatch.OpenStore(cfg.DBPath)
	if err != nil {
		return fail(stderr, err)
	}
	defer store.Close()
	if err := store.SetPostingDisabled(""); err != nil {
		return fail(stderr, err)
	}
	notifyPinReload(cfg.DBPath, stderr)
	fmt.Fprintf(stdout, "pinned the write token of %s; posting enabled\n", auth.UserID)
	return 0
}

// writePin sets post.pinSalt and post.tokenPin in the config file and
// keeps every other setting. Keys are rewritten in sorted order.
func writePin(path, salt, pin string) error {
	data, err := os.ReadFile(path)
	if err != nil {
		return fmt.Errorf("read slackwatch config: %w", err)
	}
	var top map[string]json.RawMessage
	if err := json.Unmarshal(data, &top); err != nil {
		return fmt.Errorf("parse slackwatch config: %w", err)
	}
	post := map[string]json.RawMessage{}
	if raw, ok := top["post"]; ok {
		if err := json.Unmarshal(raw, &post); err != nil {
			return fmt.Errorf("parse post in slackwatch config: %w", err)
		}
	}
	for k, v := range map[string]string{"pinSalt": salt, "tokenPin": pin} {
		b, err := json.Marshal(v)
		if err != nil {
			return fmt.Errorf("encode %s: %w", k, err)
		}
		post[k] = b
	}
	b, err := json.Marshal(post)
	if err != nil {
		return fmt.Errorf("encode post: %w", err)
	}
	top["post"] = b
	out, err := json.MarshalIndent(top, "", "  ")
	if err != nil {
		return fmt.Errorf("encode slackwatch config: %w", err)
	}
	info, err := os.Stat(path)
	if err != nil {
		return fmt.Errorf("stat slackwatch config: %w", err)
	}
	tmp, err := os.CreateTemp(filepath.Dir(path), ".config-*.json")
	if err != nil {
		return fmt.Errorf("write slackwatch config: %w", err)
	}
	defer os.Remove(tmp.Name()) //nolint:errcheck // Gone after a successful rename.
	if _, err := tmp.Write(append(out, '\n')); err != nil {
		tmp.Close()
		return fmt.Errorf("write slackwatch config: %w", err)
	}
	if err := tmp.Chmod(info.Mode().Perm()); err != nil {
		tmp.Close()
		return fmt.Errorf("write slackwatch config: %w", err)
	}
	if err := tmp.Close(); err != nil {
		return fmt.Errorf("write slackwatch config: %w", err)
	}
	if err := os.Rename(tmp.Name(), path); err != nil {
		return fmt.Errorf("write slackwatch config: %w", err)
	}
	return nil
}

// pollOutbox runs poll every interval until ctx ends and passes each
// result to done. Errors are logged; the next poll retries.
func pollOutbox(ctx context.Context, poll func(context.Context) error, interval time.Duration, done func(error), logger *slog.Logger) {
	tick := time.NewTicker(interval)
	defer tick.Stop()
	for {
		err := poll(ctx)
		if ctx.Err() != nil {
			return
		}
		if err != nil {
			logger.Error("slackwatch serve: outbox poll", "error", err)
		}
		done(err)
		select {
		case <-ctx.Done():
			return
		case <-tick.C:
		}
	}
}

// startOutbox starts posting in serve when post.mode is set. A config
// that does not allow posting is logged and posting stays off; watching
// continues. Each poll first resolves decideCommand, so a missing decide
// fails the first poll at startup and every poll after it, even with
// nothing pending. polled receives each poll result.
func startOutbox(ctx context.Context, configPath string, cfg slackwatch.Config, store *slackwatch.Store, logger *slog.Logger, polled func(error)) {
	live := slackwatch.NewLiveConfig(cfg)
	var liveNames atomic.Pointer[slackwatch.Names]
	var info slackwatch.UserInfoGetter
	if cfg.TokenFile != "" {
		info = tokenUserInfo{cfg: cfg}
	}
	liveNames.Store(slackwatch.NewNames(cfg.Names, store, info, logger))
	startOutboxLive(ctx, configPath, live, &liveNames, store, logger, polled)
}

func startOutboxLive(ctx context.Context, configPath string, live *slackwatch.LiveConfig, liveNames *atomic.Pointer[slackwatch.Names], store *slackwatch.Store, logger *slog.Logger, polled func(error)) {
	cfg := live.Get()
	if cfg.Post.Mode == "" || cfg.Post.Mode == slackwatch.PostModeHub {
		return
	}
	if err := cfg.CheckPost(); err != nil {
		logger.Error("slackwatch serve: posting not started", "error", err)
		return
	}
	o := newOutbox(configPath, cfg, store, logger, nil)
	o.Reload = func() (slackwatch.Config, error) { return live.Get(), nil }
	o.Decide = liveDecider{get: live.Get}
	o.Notifier = &slackwatch.Notifier{
		Store:     store,
		Config:    cfg,
		GetConfig: live.Get,
		GetNames:  liveNames.Load,
		Logger:    logger,
	}
	if cfg.Post.Mode == slackwatch.PostModeDirect {
		if err := o.CheckIdentity(ctx); err != nil {
			logger.Error("slackwatch serve: write token identity check", "error", err)
		}
	}
	logger.Info("slackwatch serve: posting", "mode", cfg.Post.Mode)
	poll := func(ctx context.Context) error {
		cur := live.Get()
		if o.Channels != nil {
			o.Channels.TTL = cur.ChannelCacheTTL.Duration
			o.Channels.MaxWait = cur.ChannelLookupWait.Duration
		}
		if o.Users != nil {
			o.Users.TTL = cur.ChannelCacheTTL.Duration
			o.Users.MaxWait = cur.ChannelLookupWait.Duration
		}
		if liveNames != nil {
			o.Names = liveNames.Load()
		}
		if _, err := cur.ResolveDecide(); err != nil {
			return err //nolint:wrapcheck // Already names decideCommand.
		}
		return o.Poll(ctx) //nolint:wrapcheck // Already descriptive.
	}
	go pollOutbox(ctx, poll, slackwatch.DefaultOutboxPoll, polled, logger)
}
