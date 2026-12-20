package slackwatch

import (
	"encoding/json"
	"errors"
	"fmt"
	"io/fs"
	"log/slog"
	"net"
	"os"
	"path/filepath"
	"sync"
	"time"

	"golang.org/x/sys/unix"
)

const (
	controlSocketName    = "control.sock"
	controlCommandReload = "reload-config"
	controlTimeout       = 5 * time.Second
	controlProbeTimeout  = 200 * time.Millisecond
)

// ErrDaemonNotRunning indicates no slackwatch serve instance is listening
// on the control socket.
var ErrDaemonNotRunning = errors.New("slackwatch serve is not running")

type controlRequest struct {
	Command string `json:"command"`
}

// ControlSocketPath returns the Unix control socket path for the daemon
// using dbPath.
func ControlSocketPath(dbPath string) string {
	return filepath.Join(filepath.Dir(dbPath), controlSocketName)
}

// ControlServer accepts local control commands for a running serve
// process over a mode-0600 Unix domain socket.
type ControlServer struct {
	path   string
	ln     net.Listener
	reload func() ReloadResult
	logger *slog.Logger
	wg     sync.WaitGroup
}

// StartControlServer binds sockPath and starts handling control requests
// until Close is called.
func StartControlServer(sockPath string, reload func() ReloadResult, logger *slog.Logger) (*ControlServer, error) {
	if logger == nil {
		logger = slog.Default()
	}
	if err := ensureSocketAvailable(sockPath); err != nil {
		return nil, err
	}
	if err := os.MkdirAll(filepath.Dir(sockPath), 0o700); err != nil {
		return nil, fmt.Errorf("create control socket directory: %w", err)
	}
	ln, err := net.Listen("unix", sockPath)
	if err != nil {
		return nil, fmt.Errorf("listen on control socket %s: %w", sockPath, err)
	}
	if err := os.Chmod(sockPath, 0o600); err != nil {
		ln.Close()
		os.Remove(sockPath) //nolint:errcheck // Best-effort cleanup on failed start.
		return nil, fmt.Errorf("chmod control socket %s: %w", sockPath, err)
	}
	cs := &ControlServer{path: sockPath, ln: ln, reload: reload, logger: logger}
	cs.wg.Add(1)
	go cs.acceptLoop()
	return cs, nil
}

func ensureSocketAvailable(sockPath string) error {
	conn, err := net.DialTimeout("unix", sockPath, controlProbeTimeout)
	if err == nil {
		conn.Close()
		return fmt.Errorf("another slackwatch serve is already listening on %s", sockPath)
	}
	if err := os.Remove(sockPath); err != nil && !errors.Is(err, fs.ErrNotExist) {
		return fmt.Errorf("remove stale control socket %s: %w", sockPath, err)
	}
	return nil
}

func (cs *ControlServer) acceptLoop() {
	defer cs.wg.Done()
	for {
		conn, err := cs.ln.Accept()
		if err != nil {
			if errors.Is(err, net.ErrClosed) {
				return
			}
			cs.logger.Warn("slackwatch serve: control socket accept failed", "error", err)
			return
		}
		cs.wg.Add(1)
		go cs.handleConn(conn)
	}
}

func (cs *ControlServer) handleConn(conn net.Conn) {
	defer cs.wg.Done()
	defer conn.Close()
	if err := conn.SetDeadline(time.Now().Add(controlTimeout)); err != nil {
		cs.logger.Warn("slackwatch serve: control socket deadline failed", "error", err)
		return
	}
	var req controlRequest
	if err := json.NewDecoder(conn).Decode(&req); err != nil {
		cs.writeResult(conn, ReloadResult{
			OK:           false,
			Applied:      []string{},
			NeedsRestart: []string{},
			Error:        fmt.Sprintf("invalid control request: %v", err),
		})
		return
	}
	if req.Command != controlCommandReload {
		cs.writeResult(conn, ReloadResult{
			OK:           false,
			Applied:      []string{},
			NeedsRestart: []string{},
			Error:        fmt.Sprintf("unknown control command %q", req.Command),
		})
		return
	}
	res := cs.reload()
	cs.writeResult(conn, res)
}

func (cs *ControlServer) writeResult(conn net.Conn, res ReloadResult) {
	if err := json.NewEncoder(conn).Encode(res); err != nil {
		cs.logger.Warn("slackwatch serve: control socket write failed", "error", err)
	}
}

// Close stops accepting new connections, removes the socket file, and
// waits for in-flight handlers to finish.
func (cs *ControlServer) Close() error {
	lnErr := cs.ln.Close()
	rmErr := os.Remove(cs.path)
	if errors.Is(rmErr, fs.ErrNotExist) {
		rmErr = nil
	}
	cs.wg.Wait()
	if lnErr != nil {
		return fmt.Errorf("close control socket %s: %w", cs.path, lnErr)
	}
	if rmErr != nil {
		return fmt.Errorf("remove control socket %s: %w", cs.path, rmErr)
	}
	return nil
}

// SendReload asks the daemon listening on sockPath to reload its config.
// Transport failures when no daemon is listening wrap ErrDaemonNotRunning.
func SendReload(sockPath string) (ReloadResult, error) {
	conn, err := net.DialTimeout("unix", sockPath, controlTimeout)
	if err != nil {
		if errors.Is(err, fs.ErrNotExist) || errors.Is(err, unix.ECONNREFUSED) {
			return ReloadResult{}, fmt.Errorf("%w (cannot connect to %s): %w", ErrDaemonNotRunning, sockPath, err)
		}
		return ReloadResult{}, fmt.Errorf("connect to control socket %s: %w", sockPath, err)
	}
	defer conn.Close()
	if err := conn.SetDeadline(time.Now().Add(controlTimeout)); err != nil {
		return ReloadResult{}, fmt.Errorf("set control socket deadline: %w", err)
	}
	if err := json.NewEncoder(conn).Encode(controlRequest{Command: controlCommandReload}); err != nil {
		return ReloadResult{}, fmt.Errorf("send reload-config request: %w", err)
	}
	var res ReloadResult
	if err := json.NewDecoder(conn).Decode(&res); err != nil {
		return ReloadResult{}, fmt.Errorf("read reload-config response: %w", err)
	}
	if res.Applied == nil {
		res.Applied = []string{}
	}
	if res.NeedsRestart == nil {
		res.NeedsRestart = []string{}
	}
	return res, nil
}
