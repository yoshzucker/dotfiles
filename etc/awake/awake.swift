// awake: keep a MacBook from sleeping while it is on AC power, or on
// battery with enough charge on a registered Wi-Fi network.
//
// Power, network and charge decide whether to keep it awake; the lid never does:
//   keep  -> pmset disablesleep 1: it stays awake, lid open or closed
//   allow -> pmset disablesleep 0: with the lid open it sleeps when idle as
//            usual; with the lid closed it sleeps now
//
// Kept awake:
//   on AC power
//   on battery at minBattery% or more, on a registered network, and for
//   graceSeconds after leaving one, so that a brief drop does not sleep it
//
// By hand, without sudo (the daemon listens for Darwin notifications, and all
// they can do is let the Mac sleep or go back to the rules root set up):
//   awake sleep  sleep now; the rules return at the next full wake, when the
//                display comes on, and not at a dark wake the Mac makes alone
//   awake off    allow sleep as if the daemon were not there
//   awake on     back to the rules
// Every boot starts with the rules: off lasts until awake on or a restart.
//
// A network is known by the MAC address of the router the Wi-Fi interface
// uses: macOS hides the SSID from a process without Location access, and a
// router's address does not follow a network that only copies the name.
// Only the daemon reads the ARP table: a program the user built sees it empty
// unless Local Network access is granted, and launchd daemons do not need it.
// status and add use the router the daemon last wrote to its state file.
//
// Usage:
//   awake                      run as the daemon (root)
//   awake status               show each condition and the decision
//   awake list                 list the registered networks
//   sudo awake add NAME        register the network the Wi-Fi is on now
//   sudo awake remove NAME     forget a registered network
//   awake sleep | off | on     see above
//   awake --help               show how to use it

import CoreWLAN
import Foundation
import IOKit
import IOKit.ps
import IOKit.pwr_mgt
import SystemConfiguration
import notify

let minBattery = 30
let graceSeconds: UInt64 = 60
let networksPath = "/usr/local/etc/awake/networks"
let statePath = "/var/run/awake.state"
let sleepNotification = "local.awake.sleep"
let offNotification = "local.awake.off"
let onNotification = "local.awake.on"

// MARK: - Commands

let timestamp: ISO8601DateFormatter = {
    let formatter = ISO8601DateFormatter()
    formatter.timeZone = .current
    return formatter
}()

func log(_ message: String) {
    let line = "\(timestamp.string(from: Date())) awake: \(message)\n"
    FileHandle.standardError.write(line.data(using: .utf8)!)
}

func fail(_ message: String) -> Never {
    FileHandle.standardError.write("awake: \(message)\n".data(using: .utf8)!)
    exit(1)
}

/// Runs a program and returns its exit status and standard output.
@discardableResult
func capture(_ path: String, _ args: [String]) -> (status: Int32, output: String) {
    let task = Process()
    task.executableURL = URL(fileURLWithPath: path)
    task.arguments = args
    let pipe = Pipe()
    task.standardOutput = pipe
    task.standardError = FileHandle.nullDevice
    do {
        try task.run()
        let data = pipe.fileHandleForReading.readDataToEndOfFile()
        task.waitUntilExit()
        return (task.terminationStatus, String(decoding: data, as: UTF8.self))
    } catch {
        log("\(path) \(args.joined(separator: " ")) failed: \(error)")
        return (-1, "")
    }
}

func pmset(_ args: [String]) {
    let status = capture("/usr/bin/pmset", args).status
    if status != 0 {
        log("pmset \(args.joined(separator: " ")) exited \(status)")
    }
}

// MARK: - Power and lid

func onACPower() -> Bool {
    guard let info = IOPSCopyPowerSourcesInfo()?.takeRetainedValue(),
          let type = IOPSGetProvidingPowerSourceType(info)?.takeUnretainedValue()
    else { return false }
    return (type as String) == kIOPMACPowerKey
}

func batteryPercent() -> Int? {
    guard let info = IOPSCopyPowerSourcesInfo()?.takeRetainedValue(),
          let list = IOPSCopyPowerSourcesList(info)?.takeRetainedValue() as? [CFTypeRef]
    else { return nil }
    for source in list {
        guard let desc = IOPSGetPowerSourceDescription(info, source)?.takeUnretainedValue()
                as? [String: Any],
              desc[kIOPSTypeKey] as? String == kIOPSInternalBatteryType,
              let current = desc[kIOPSCurrentCapacityKey] as? Int,
              let max = desc[kIOPSMaxCapacityKey] as? Int, max > 0
        else { continue }
        return current * 100 / max
    }
    return nil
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

/// A full wake has the display; a dark wake, made for maintenance while the
/// Mac stays asleep to the user, has only the CPU and the network.
func displayAwake() -> Bool {
    let kIOPMSystemCapabilityGraphics = 0x2
    let service = IOServiceGetMatchingService(kIOMainPortDefault, IOServiceMatching("IOPMrootDomain"))
    guard service != 0 else { return true }
    defer { IOObjectRelease(service) }
    let value = IORegistryEntryCreateCFProperty(service, "System Capabilities" as CFString,
                                                kCFAllocatorDefault, 0)?.takeRetainedValue()
    return ((value as? Int) ?? kIOPMSystemCapabilityGraphics) & kIOPMSystemCapabilityGraphics != 0
}
func sleepDisabled() -> Bool { rootDomainBool("SleepDisabled") }

// MARK: - Network

/// arp prints octets without leading zeros ("0:1a:..."); registrations are
/// compared in the two-digit lowercase form.
func normalizeMAC(_ text: String) -> String? {
    let octets = text.lowercased().split(separator: ":")
    guard octets.count == 6,
          octets.allSatisfy({ (1...2).contains($0.count) && UInt8($0, radix: 16) != nil })
    else { return nil }
    return octets.map { $0.count == 1 ? "0" + $0 : String($0) }.joined(separator: ":")
}

func wifiInterface() -> String? { CWWiFiClient.shared().interfaceNames()?.first }

func routerIP(_ interface: String) -> String? {
    let ip = capture("/usr/sbin/ipconfig", ["getoption", interface, "router"]).output
        .trimmingCharacters(in: .whitespacesAndNewlines)
    return ip.isEmpty ? nil : ip
}

/// "? (192.0.2.1) at 0:1a:2b:3c:4d:5e on en0 ifscope [ethernet]"
func arpMAC(_ ip: String, on interface: String) -> String? {
    let fields = capture("/usr/sbin/arp", ["-n", ip]).output.split(separator: " ")
    guard let at = fields.firstIndex(of: "at"), at + 3 < fields.count,
          fields[at + 2] == "on", fields[at + 3] == Substring(interface)
    else { return nil }
    return normalizeMAC(String(fields[at + 1]))
}

/// The MAC address of the router the Wi-Fi interface uses, or nil when the
/// Wi-Fi is off, not joined, or the router does not answer.
func wifiRouterMAC() -> String? {
    guard let interface = wifiInterface(), let ip = routerIP(interface) else { return nil }
    if let mac = arpMAC(ip, on: interface) { return mac }
    capture("/sbin/ping", ["-c", "1", "-t", "1", "-q", ip])
    return arpMAC(ip, on: interface)
}

struct Network {
    let mac: String
    let name: String
}

/// One network a line: "MAC NAME".
func registeredNetworks() -> [Network] {
    guard let text = try? String(contentsOfFile: networksPath, encoding: .utf8) else { return [] }
    return text.split(separator: "\n").compactMap { line in
        let parts = line.split(separator: " ", maxSplits: 1)
        guard parts.count == 2, let mac = normalizeMAC(String(parts[0])) else { return nil }
        return Network(mac: mac, name: String(parts[1]))
    }
}

func saveNetworks(_ networks: [Network]) {
    let dir = (networksPath as NSString).deletingLastPathComponent
    do {
        try FileManager.default.createDirectory(
            atPath: dir, withIntermediateDirectories: true, attributes: [.posixPermissions: 0o755])
        let text = networks.map { "\($0.mac) \($0.name)\n" }.joined()
        try text.write(toFile: networksPath, atomically: true, encoding: .utf8)
        try FileManager.default.setAttributes([.posixPermissions: 0o644], ofItemAtPath: networksPath)
    } catch {
        fail("cannot write \(networksPath): \(error)")
    }
}

// MARK: - Decision

struct Conditions {
    let ac: Bool
    let battery: Int?
    let routerMAC: String?
    let network: String?

    static func read() -> Conditions {
        // The router is looked up on AC too, so that add can register the
        // network the Mac is charging on.
        let mac = wifiRouterMAC()
        let network = mac.flatMap { mac in registeredNetworks().first { $0.mac == mac }?.name }
        return Conditions(ac: onACPower(), battery: batteryPercent(), routerMAC: mac, network: network)
    }
}

/// Seconds since boot, sleep included, so that a grace period does not
/// stretch over the time the Mac was asleep.
func now() -> UInt64 { clock_gettime_nsec_np(CLOCK_MONOTONIC_RAW) / 1_000_000_000 }

struct Decision {
    let keep: Bool
    let reason: String
    /// Seconds left of the grace period, when the decision rests on it.
    let graceLeft: UInt64?
}

/// What was asked by hand, which comes before the rules.
struct Control {
    var off = false
    var sleepAsked = false
}

func decide(_ c: Conditions, lastOnNetwork: UInt64?, control: Control = Control()) -> Decision {
    if control.sleepAsked {
        return Decision(keep: false, reason: "asked to sleep, until the next full wake", graceLeft: nil)
    }
    if control.off {
        return Decision(keep: false, reason: "turned off (awake on turns it back on)", graceLeft: nil)
    }
    if c.ac {
        return Decision(keep: true, reason: "AC power", graceLeft: nil)
    }
    guard let battery = c.battery else {
        return Decision(keep: false, reason: "battery level unknown", graceLeft: nil)
    }
    if battery < minBattery {
        return Decision(keep: false, reason: "battery \(battery)% < \(minBattery)%", graceLeft: nil)
    }
    if let network = c.network {
        return Decision(keep: true, reason: "battery \(battery)% on \(network)", graceLeft: nil)
    }
    if let last = lastOnNetwork, now() - last < graceSeconds {
        let left = graceSeconds - (now() - last)
        return Decision(keep: true, reason: "battery \(battery)%, left a registered network (\(left)s grace)",
                        graceLeft: left)
    }
    return Decision(keep: false, reason: "battery \(battery)%, not on a registered network", graceLeft: nil)
}

// MARK: - State file

struct State: Codable {
    let time: String
    let keep: Bool
    let reason: String
    let router: String?
    let off: Bool
}

func writeState(_ state: State) {
    guard let data = try? JSONEncoder().encode(state) else { return }
    try? data.write(to: URL(fileURLWithPath: statePath), options: .atomic)
}

func readState() -> State? {
    guard let data = FileManager.default.contents(atPath: statePath) else { return nil }
    return try? JSONDecoder().decode(State.self, from: data)
}

// MARK: - Daemon

var lastOnNetwork: UInt64?
var lastReason: String?
var graceTimer: DispatchWorkItem?
var networkDebounce: DispatchWorkItem?
var control = Control()
/// After awake sleep the display still counts as on until the Mac is asleep,
/// and going to sleep changes the network, which applies the rules again.
/// So the request ends only once the Mac has gone to sleep, woken, and woken
/// with the display.
var sleptSinceAsked = false
var wokeSinceSleep = false

func apply() {
    if control.sleepAsked && sleptSinceAsked && wokeSinceSleep && displayAwake() {
        log("full wake: back to the rules")
        control.sleepAsked = false
        sleptSinceAsked = false
        wokeSinceSleep = false
    }
    let c = Conditions.read()
    if c.network != nil { lastOnNetwork = now() }
    let d = decide(c, lastOnNetwork: lastOnNetwork, control: control)

    // The reason names the charge, which changes every percent; log when
    // the decision or what it rests on changes.
    let reasonKind = d.reason.replacingOccurrences(of: "[0-9]+%|[0-9]+s", with: "",
                                                   options: .regularExpression)
    if reasonKind != lastReason {
        log("\(d.keep ? "keeping awake" : "allowing sleep"): \(d.reason)")
        lastReason = reasonKind
    }
    if d.keep != sleepDisabled() {
        pmset(["-a", "disablesleep", d.keep ? "1" : "0"])
    }
    if !d.keep && lidClosed() {
        log("lid closed: sleeping now")
        pmset(["sleepnow"])
    }

    graceTimer?.cancel()
    graceTimer = nil
    if let left = d.graceLeft {
        let item = DispatchWorkItem { apply() }
        graceTimer = item
        DispatchQueue.main.asyncAfter(deadline: .now() + .seconds(Int(left) + 1), execute: item)
    }

    writeState(State(time: timestamp.string(from: Date()), keep: d.keep, reason: d.reason,
                     router: c.routerMAC, off: control.off))
}

func askedToSleep() {
    log("asked to sleep")
    control.sleepAsked = true
    sleptSinceAsked = false
    wokeSinceSleep = false
    apply()
    pmset(["sleepnow"])
}

func setOff(_ off: Bool) {
    guard control.off != off else { return }
    log(off ? "turned off" : "turned on")
    control.off = off
    apply()
}

// iokit_common_msg() values from IOKit/IOMessage.h, a macro Swift cannot import.
let kIOMessageCanSystemSleep: UInt32 = 0xE000_0270
let kIOMessageSystemWillSleep: UInt32 = 0xE000_0280
let kIOMessageSystemHasPoweredOn: UInt32 = 0xE000_0300
var rootPort: io_connect_t = 0

/// Sleep must be acknowledged, or the system waits 30 seconds for this
/// process before it sleeps.
func subscribeToSleepAndWake() {
    var port: IONotificationPortRef?
    var notifier: io_object_t = 0
    rootPort = IORegisterForSystemPower(nil, &port, { _, _, message, argument in
        switch message {
        case kIOMessageCanSystemSleep:
            IOAllowPowerChange(rootPort, Int(bitPattern: argument))
        case kIOMessageSystemWillSleep:
            if control.sleepAsked {
                sleptSinceAsked = true
                wokeSinceSleep = false
            }
            IOAllowPowerChange(rootPort, Int(bitPattern: argument))
        case kIOMessageSystemHasPoweredOn:
            if sleptSinceAsked { wokeSinceSleep = true }
            DispatchQueue.main.async { apply() }
        default:
            break
        }
    }, &notifier)
    guard rootPort != 0, let port else { fail("cannot subscribe to sleep and wake") }
    CFRunLoopAddSource(CFRunLoopGetMain(), IONotificationPortGetRunLoopSource(port).takeUnretainedValue(),
                       .defaultMode)
}

func listen(_ name: String, _ handler: @escaping () -> Void) {
    var token: Int32 = 0
    let status = notify_register_dispatch(name, &token, .main) { _ in handler() }
    if status != NOTIFY_STATUS_OK { fail("cannot listen for \(name)") }
}

/// Network changes come in bursts, and the router's address reaches the ARP
/// table a moment after the interface gets its IP address.
func applyAfterNetworkSettles() {
    networkDebounce?.cancel()
    let item = DispatchWorkItem { apply() }
    networkDebounce = item
    DispatchQueue.main.asyncAfter(deadline: .now() + .seconds(2), execute: item)
}

func runDaemon() -> Never {
    guard getuid() == 0 else { fail("the daemon runs as root; see install.sh") }

    var signalSources: [DispatchSourceSignal] = []
    for sig in [SIGTERM, SIGINT] {
        signal(sig, SIG_IGN)
        let source = DispatchSource.makeSignalSource(signal: sig, queue: .main)
        source.setEventHandler {
            log("signal \(sig): enabling sleep and exiting")
            pmset(["-a", "disablesleep", "0"])
            try? FileManager.default.removeItem(atPath: statePath)
            exit(0)
        }
        source.resume()
        signalSources.append(source)
    }

    // Fires on plugging and unplugging, and on every change of the charge.
    guard let power = IOPSNotificationCreateRunLoopSource({ _ in apply() }, nil)?.takeRetainedValue()
    else { fail("cannot subscribe to power-source notifications") }
    CFRunLoopAddSource(CFRunLoopGetMain(), power, .defaultMode)

    guard let store = SCDynamicStoreCreate(nil, "awake" as CFString,
                                           { _, _, _ in applyAfterNetworkSettles() }, nil)
    else { fail("cannot subscribe to network notifications") }
    let patterns = ["State:/Network/Interface/.*/IPv4", "State:/Network/Interface/.*/Link"]
    SCDynamicStoreSetNotificationKeys(store, nil, patterns as CFArray)
    CFRunLoopAddSource(CFRunLoopGetMain(), SCDynamicStoreCreateRunLoopSource(nil, store, 0), .defaultMode)

    subscribeToSleepAndWake()
    listen(sleepNotification) { askedToSleep() }
    listen(offNotification) { setOff(true) }
    listen(onNotification) { setOff(false) }

    // A router that did not answer at the change is asked again, and a dark
    // wake that turns into a full one is noticed.
    let retry = Timer(timeInterval: 30, repeats: true) { _ in apply() }
    RunLoop.main.add(retry, forMode: .default)

    log("started (\(onACPower() ? "AC" : "battery"))")
    apply()
    withExtendedLifetime((signalSources, store, retry)) { CFRunLoopRun() }
    exit(0)
}

// MARK: - Subcommands

func requireRoot(_ command: String) {
    if getuid() != 0 { fail("\(command) writes \(networksPath); run it with sudo") }
}

func status() {
    let state = readState()
    let networks = registeredNetworks()
    print("power:    \(onACPower() ? "AC" : "battery")")
    print("battery:  \(batteryPercent().map { "\($0)%" } ?? "unknown") (kept awake from \(minBattery)%)")
    print("lid:      \(lidClosed() ? "closed" : "open")")
    print("sleep:    \(sleepDisabled() ? "disabled" : "allowed") (pmset disablesleep)")
    guard let state else {
        print("daemon:   not running")
        return
    }
    if let mac = state.router {
        let name = networks.first { $0.mac == mac }?.name
        print("wi-fi:    router \(mac)" + (name.map { " = \($0)" } ?? " (not registered)"))
    } else {
        print("wi-fi:    no router")
    }
    print("mode:     \(state.off ? "off (awake on turns it back on)" : "on")")
    print("daemon:   \(state.keep ? "keep" : "allow"): \(state.reason) (at \(state.time))")
}

func post(_ notification: String) {
    guard readState() != nil else { fail("the daemon is not running; see install.sh") }
    if notify_post(notification) != NOTIFY_STATUS_OK { fail("cannot notify the daemon") }
}

func sleepNow() {
    post(sleepNotification)
    print("sleeping; the rules return when the display next comes on")
}

/// Waits for the daemon to write the new mode, so that what is printed is
/// what the daemon did.
func turn(off: Bool) {
    post(off ? offNotification : onNotification)
    for _ in 0..<50 {
        if let state = readState(), state.off == off {
            print(off ? "off: sleep is allowed until awake on or a restart" : "on: \(state.reason)")
            return
        }
        usleep(100_000)
    }
    fail("the daemon did not answer; see /var/log/awake.log")
}

func list() {
    let networks = registeredNetworks()
    if networks.isEmpty { print("no registered networks") }
    for n in networks { print("\(n.mac) \(n.name)") }
}

func add(_ name: String) {
    requireRoot("add")
    guard let state = readState() else { fail("the daemon is not running; see install.sh") }
    guard let mac = state.router else {
        fail("the daemon sees no Wi-Fi router (as of \(state.time)); try again in a moment")
    }
    var networks = registeredNetworks()
    if let same = networks.first(where: { $0.mac == mac }) {
        fail("this network is already registered as \(same.name)")
    }
    if networks.contains(where: { $0.name == name }) {
        fail("the name \(name) is already used; remove it first or choose another")
    }
    networks.append(Network(mac: mac, name: name))
    saveNetworks(networks)
    print("registered \(mac) as \(name)")
}

func remove(_ name: String) {
    requireRoot("remove")
    let networks = registeredNetworks()
    guard networks.contains(where: { $0.name == name }) else { fail("no network named \(name)") }
    saveNetworks(networks.filter { $0.name != name })
    print("removed \(name)")
}

let usage = """
    usage: awake [status | list | add NAME | remove NAME | sleep | off | on | --help]

    Keeps this Mac from sleeping, lid open or closed, while it is:
      - on AC power, or
      - on battery at \(minBattery)% or more, on a registered Wi-Fi network,
        and for \(graceSeconds) seconds after leaving one.
    Otherwise sleep is allowed; with the lid closed it sleeps at once.
    Every boot starts with these rules.

    A network is known by its router's MAC address, not its name.

    commands:
      status                  show each condition and the daemon's decision
      list                    list the registered networks
      sudo awake add NAME     register the Wi-Fi network the Mac is on now
      sudo awake remove NAME  forget a registered network
      sleep                   sleep now; the rules return when the display
                              next comes on
      off                     allow sleep as usual, until awake on or a restart
      on                      back to the rules
      --help, -h, help        show this help

    A change of registration takes effect within 30 seconds.
    With no command it runs as the daemon; install.sh sets that up.

    files:
      \(networksPath)  registered networks
      \(statePath)           the daemon's last decision
      /var/log/awake.log             log

    """

let args = Array(CommandLine.arguments.dropFirst())
let name = args.dropFirst().joined(separator: " ")
switch args.first {
case nil: runDaemon()
case "status": status()
case "list": list()
case "add" where !name.isEmpty: add(name)
case "remove" where !name.isEmpty: remove(name)
case "sleep": sleepNow()
case "off": turn(off: true)
case "on": turn(off: false)
case "--help", "-h", "help": print(usage, terminator: "")
default:
    FileHandle.standardError.write(usage.data(using: .utf8)!)
    exit(2)
}
