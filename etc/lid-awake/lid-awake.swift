// lid-awake: keep a MacBook awake with the lid closed while it is on AC power.
//
// Runs as root (LaunchDaemon). On every power-source change:
//   AC      -> pmset disablesleep 1
//   battery -> pmset disablesleep 0, and sleep now if the lid is closed
// On SIGTERM/SIGINT it restores disablesleep 0 before exiting.

import Foundation
import IOKit
import IOKit.ps

let pmset = "/usr/bin/pmset"

let timestamp: ISO8601DateFormatter = {
    let formatter = ISO8601DateFormatter()
    formatter.timeZone = .current
    return formatter
}()

func log(_ message: String) {
    let line = "\(timestamp.string(from: Date())) lid-awake: \(message)\n"
    FileHandle.standardError.write(line.data(using: .utf8)!)
}

@discardableResult
func run(_ args: [String]) -> Int32 {
    let task = Process()
    task.executableURL = URL(fileURLWithPath: pmset)
    task.arguments = args
    do {
        try task.run()
        task.waitUntilExit()
        if task.terminationStatus != 0 {
            log("pmset \(args.joined(separator: " ")) exited \(task.terminationStatus)")
        }
        return task.terminationStatus
    } catch {
        log("pmset \(args.joined(separator: " ")) failed: \(error)")
        return -1
    }
}

func onACPower() -> Bool {
    guard let info = IOPSCopyPowerSourcesInfo()?.takeRetainedValue(),
          let type = IOPSGetProvidingPowerSourceType(info)?.takeUnretainedValue()
    else { return false }
    return (type as String) == kIOPMACPowerKey
}

func rootDomainBool(_ key: String) -> Bool {
    let service = IOServiceGetMatchingService(kIOMainPortDefault, IOServiceMatching("IOPMrootDomain"))
    guard service != 0 else { return false }
    defer { IOObjectRelease(service) }
    let value = IORegistryEntryCreateCFProperty(service, key as CFString, kCFAllocatorDefault, 0)?
        .takeRetainedValue()
    return (value as? Bool) ?? false
}

func lidClosed() -> Bool { rootDomainBool("AppleClamshellState") }
func sleepDisabled() -> Bool { rootDomainBool("SleepDisabled") }

func apply() {
    if onACPower() {
        if !sleepDisabled() {
            log("AC power: disabling sleep")
            run(["-a", "disablesleep", "1"])
        }
    } else {
        if sleepDisabled() {
            log("battery: enabling sleep")
            run(["-a", "disablesleep", "0"])
        }
        if lidClosed() {
            log("battery with lid closed: sleeping now")
            run(["sleepnow"])
        }
    }
}

func restoreAndExit(_ signal: Int32) -> Never {
    log("signal \(signal): enabling sleep and exiting")
    run(["-a", "disablesleep", "0"])
    exit(0)
}

var signalSources: [DispatchSourceSignal] = []
for sig in [SIGTERM, SIGINT] {
    signal(sig, SIG_IGN)
    let source = DispatchSource.makeSignalSource(signal: sig, queue: .main)
    source.setEventHandler { restoreAndExit(sig) }
    source.resume()
    signalSources.append(source)
}

guard let loop = IOPSNotificationCreateRunLoopSource({ _ in apply() }, nil)?.takeRetainedValue() else {
    log("cannot subscribe to power-source notifications")
    exit(1)
}
CFRunLoopAddSource(CFRunLoopGetMain(), loop, .defaultMode)

log("started (\(onACPower() ? "AC" : "battery"))")
apply()
CFRunLoopRun()
