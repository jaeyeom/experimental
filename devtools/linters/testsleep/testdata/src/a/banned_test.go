package a

import (
	"testing"
	"time"
)

func ready() bool { return false }
func retry() bool { return false }
func ping()       {}

const rounds = 3

func TestFixedSleeps(t *testing.T) {
	var d time.Duration
	time.Sleep(time.Second)           // want `^time\.Sleep waits a fixed time in a test; .*testing/synctest.*//nolint:testsleep // <reason>$`
	time.Sleep(d)                     // want `time\.Sleep waits a fixed time`
	time.Sleep(10 * time.Millisecond) // want `time\.Sleep waits a fixed time`
	time.Sleep(1)                     // want `time\.Sleep waits a fixed time`
}

func TestBareTimerReceives(t *testing.T) {
	<-time.After(time.Second)          // want `^<-time\.After waits a fixed time`
	<-time.Tick(time.Second)           // want `^<-time\.Tick waits a fixed time`
	<-time.NewTimer(time.Second).C     // want `^<-time\.NewTimer waits a fixed time`
	_ = <-time.After(time.Millisecond) // want `^<-time\.After waits a fixed time`
}

func TestSelectOnlyOnTimers(t *testing.T) {
	select { // want `^select on timers only waits a fixed time`
	case <-time.After(time.Second):
	}
	select { // want `^select on timers only waits a fixed time`
	case <-time.After(time.Second):
	case <-time.NewTimer(time.Minute).C:
	}
}

func TestLoopsThatAreNotPolls(t *testing.T) {
	for i := 0; ; i++ {
		ping()
		time.Sleep(time.Second) // want `time\.Sleep`
	}
}

func TestRangeIsNotAPoll(t *testing.T) {
	for range 3 {
		time.Sleep(time.Second) // want `time\.Sleep`
	}
}

func TestCountedLoopsAreNotPolls(t *testing.T) {
	for i := 0; i < 3; i++ {
		time.Sleep(time.Second) // want `time\.Sleep`
	}
	for i := 0; i < rounds; i++ {
		time.Sleep(time.Second) // want `time\.Sleep`
	}
	for i := 0; i < rounds*2+1; i++ {
		time.Sleep(time.Second) // want `time\.Sleep`
	}
	var i int
	for i = 0; i < 3; i++ {
		time.Sleep(time.Second) // want `time\.Sleep`
	}
}

func TestEnclosingLoopDoesNotCoverAClosure(t *testing.T) {
	for !ready() {
		go func() {
			time.Sleep(time.Second) // want `time\.Sleep`
		}()
	}
}

func TestBreakInClosureDoesNotEndTheLoop(t *testing.T) {
	for {
		func() {
			for {
				break
			}
		}()
		time.Sleep(time.Second) // want `time\.Sleep`
	}
}

func TestBreakOutOfInnerStatementsDoesNotEndTheLoop(t *testing.T) {
	c := make(chan int)
	for {
		switch <-c {
		case 1:
			break
		}
		time.Sleep(time.Second) // want `time\.Sleep`
	}
}

func TestBreakOutOfInnerSelectDoesNotEndTheLoop(t *testing.T) {
	c := make(chan int)
	for {
		select {
		case <-c:
			break
		default:
		}
		time.Sleep(time.Second) // want `time\.Sleep`
	}
}

func TestBreakOutOfInnerLoopDoesNotEndTheLoop(t *testing.T) {
	for {
		for {
			break
		}
		time.Sleep(time.Second) // want `time\.Sleep`
	}
}

func TestGotoInsideTheLoopDoesNotEndIt(t *testing.T) {
	for {
	again:
		ping()
		if retry() {
			goto again
		}
		time.Sleep(time.Second) // want `time\.Sleep`
	}
}

func TestSleepInsideASelectCase(t *testing.T) {
	done := make(chan bool)
	select {
	case <-done:
		<-time.After(time.Second) // want `<-time\.After`
		time.Sleep(time.Second)   // want `time\.Sleep`
	}
}

func helperOutsideTest() {
	time.Sleep(time.Second) // want `time\.Sleep`
}
