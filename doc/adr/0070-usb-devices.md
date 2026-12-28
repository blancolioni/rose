# 70. USB devices

- **Status:** Accepted
- **Date:** 2026-12-19
- **Amended:** 2026-12-23 by #2012: controllers and class processes don't call `usb` back and aren't called by it; `usb` pulls changes from the controllers, and class processes pull their offers from `usb`. No process waits on a class process or on `usb`.
- **Related:** #1785 (the tracking issue), #1775 (this ADR), #1776 (`pci-memory`), #1777 (`input`), #1778 (`usb-uhci`), #1779 (`usb-hid`), #1780 (`usb-storage`), #1781 (restore), #1782 (`usb-ohci`), #1783 (hubs), #1784 (`usb-ehci`), #1773 (installing from a stick), [ADR 0001](0001-capability-revocation.md) (revocation), [ADR 0022](0022-display-server.md) (the screen holds the input), [ADR 0069](0069-the-x86-64-target.md) (x86_64)

## Context

Rose has no USB. A machine of the era it runs on usually has a USB keyboard and mouse, or a keyboard that works only because the BIOS emulates a PS/2 keyboard for it, and a USB stick is the easiest way to bring files to it. The tracking issue #1785 starts with a keyboard, a mouse and mass storage, on UHCI first, then OHCI and EHCI.

What Rose has that USB builds on:

- **Hardware caps.** A program in the install's `drivers` directory asks init for its hardware in its `.driver` file: `pci-device`, its I/O BARs (`pci-port-*`), `pci-interrupt`, and `device-pages` for DMA. Memory BARs are #1776. Init gives each piece of hardware to one program only.
- **Wiring at install.** `install.list` launches each persistent program once, and connects them with flags: `provides_network_device` on `virtio_net`, `requires_network_device` on `net`. There is one provider of each kind.
- **Input.** `ps2` serves `Devices.Input_Controller` (`Event_Source` and `Pointer_Source`), with the keyboard layout and dead keys in `PS2.Key_Codes`. The screen opens one `Input_Controller`; `vga-console` opens one `Event_Source`.
- **Storage.** `Storage.Block_Array` is what `isofs`, the store and `partition` read.
- **Revocation.** A server can derive a cap per grant and rescind it, which makes every copy invalid and leaves the rest alone (ADR 0001, layer 1).
- **Signals.** A process can signal another without waiting for it (named signals, #1075).

USB differs from Rose's other hardware in three ways:

1. **Devices come and go** while Rose runs. Nothing else in Rose does.
2. **The BIOS is using the controllers** when Rose starts. It emulates a PS/2 keyboard for USB keyboards, and that stops when Rose takes the controller over.
3. **A restore resets everything.** Every controller and every device has lost its state, including the addresses Rose gave the devices.

## Decision

### 1. Processes

| Process | Holds | Serves |
|---|---|---|
| `usb-uhci`, later `usb-ohci` and `usb-ehci` | Every controller of its kind on the machine | `Devices.USB_Device`, one object for each interface of each device, and `Devices.USB_Controller`, which it gives `usb` |
| `usb` | Nothing but the caps it is given | `Devices.USB_Registry`: controllers hand over their `USB_Controller`, class processes register what they accept; `Devices.USB_Offers` for each handler |
| `usb-hid` | A `USB_Device` for each keyboard and mouse | An `Input_Controller` for each, which it gives to `input` |
| `usb-storage` | A `USB_Device` for each stick or disk | A `Storage.Block_Array` for each |
| `input` | The sources it is given | `Input_Controller` to the screen and `Event_Source` to `vga-console` |

- **One process per kind of controller.** A machine often has two to four UHCI functions, and each program is launched once, so `usb-uhci` asks for all of them. Finding and setting up devices (descriptors, addresses, configurations, hubs) is a library that each controller process links.
- **`usb` is where class processes go**, however many controllers there are. It matches interfaces to class processes (section 3), and then is out of the way: the `USB_Device` cap it passes on is served by the controller process, so transfers go straight from the class process to the controller process.
- **`usb` calls only the controllers,** and only to take their changes when they signal it. It never calls a class process. Calls go one way: class processes call `usb` and the controllers, `usb` calls the controllers, and the controllers call no one.
- **Wiring** is two new flags in `install.list`: `provides_usb` on `usb`, and `requires_usb` on the controller and class processes. `input` provides the `Input_Controller` and `Event_Source` that the screen and `vga-console` require today, so they don't change (section 7).

### 2. `Devices.USB_Device`

A new interface in the `Devices` group, one object for one interface of one device:

- **Descriptors:** the device's, and the configuration that holds this interface, with its endpoints.
- **Control transfers** on endpoint 0, which a class process needs for class requests (`SET_PROTOCOL`, `SET_REPORT`, bulk-only reset).
- **Bulk transfers:** `Bulk_Read` and `Bulk_Write` on one of the interface's endpoints, returning when the transfer completes.
- **Interrupt IN endpoints:** `Start_Interrupt_In` gives the controller a signal cap. The controller polls the endpoint at its interval, queues what comes in, and signals; the class process takes the reports with `Take_Reports`.
- **Failure** raises, as every failable operation does: a stall, a timeout, a device that has gone.

**A controller process never calls a class process.** It answers calls and sends signals. A class process that hangs then holds up only itself, never the controller, and so never the keyboard on another port. This is why interrupt reports are queued and signalled rather than delivered by calling a listener, as `ps2` does.

The controller's library sets each device's address and configuration before reporting it, so a class process sees only its interface.

### 3. Matching

- **A controller hands `usb` its `Devices.USB_Controller`** once, when it starts, and is given a signal cap. After that it never calls `usb`. When an interface is set up or goes, the controller queues the change and signals. `usb` takes the changes with `Next_Change`, and the `USB_Device` cap of each new interface with `Get_Device`.
- **A class process registers a handler** with `usb`: a signal cap, and what it accepts, as class, subclass and protocol, or as vendor and product. It is given a `Devices.USB_Offers` for the handler.
- **`usb` offers each interface** to the handlers that match, in the order they registered, one at a time. It signals the handler, and the class process takes the offer from its `USB_Offers` with `Next_Event`, gets the cap with `Get_Device`, and answers with `Take` or `Decline`. A decline moves the offer to the next handler that matches. An offer that is neither taken nor declined stays with its handler. An interface that no handler takes is kept, and offered when a handler that matches registers.
- **`usb` never calls a class process.** A class process that hangs holds up only its own offers. A class process can register at any time, even while it has offers to take.

A class process holds a `USB_Device` cap for each interface it took, and the cap is all it knows about the device: it can't ask which controller or port is behind it.

### 4. Unplugging

Each `USB_Device` cap that a controller gives out is derived (ADR 0001, layer 1), one derivation for each interface of each device.

When a device goes away:

1. the controller rescinds the device's caps, so every call through any copy of them fails, in whichever process holds it;
2. it queues the removal for `usb` and signals it. `usb` drops any offer still waiting, and signals the handler that took the interface, or was given the offer, with the signal cap the handler registered. The class process takes the removal from its `USB_Offers`;
3. the class process revokes what it served from that device in the same way: `usb-storage` the `Block_Array`, `usb-hid` its source in `input`.

A process that holds a cap to a device that has gone finds out by calling it, and the call raises. Nothing waits on a device that will not answer.

### 5. Restore

A restore resets every controller and device, so the controller processes are `Restorable`. On restore each one takes its controllers from the BIOS again (section 6), resets them, and finds the devices from scratch.

Every device that was there at the checkpoint is treated as unplugged, then plugged in again, through sections 3 and 4. There is no protocol of its own for restore, so the paths that restore uses are the ones that hot plug tests every day.

- `usb-hid` gets its keyboards and mice back as new sources. A key held at the checkpoint is released.
- `usb-storage` serves a stick that it finds after a restore as a new `Block_Array`, never as the one it served before. The stick may have been changed while the machine was off, and a holder of the old `Block_Array` must not read another stick's blocks through it.
- A controller process touches no DMA page between the restore and its `Restored` (#2229). Its state still says that its controllers run, as they did at the checkpoint, but the DMA pages aren't saved, and are only mapped again by `Restored`. An interrupt on a line that a controller shares with another card, a poll or a client's call can come first. So `usb-uhci` reads its controllers' registers, which the restore has reset, to tell whether it has started them since: until then it touches none of their pages, and still acknowledges their interrupts, so that the shared line stays open for the other card.

### 6. Taking controllers from the BIOS

A controller is taken from the BIOS only by its controller process, and the install launches the controller processes after `usb`, `input` and `usb-hid`. When the BIOS stops emulating a PS/2 keyboard, there is a handler ready for the USB keyboard.

The install and update boots don't take USB controllers. Installing from a stick reads the install payload from a RAM disk that GRUB loaded (#1773), and the BIOS's keyboard emulation carries on through the install. Reading the stick through `usb-storage` during the install would need the whole USB stack (controllers, `usb`, `usb-hid`, `input`) in the install boot, because the keyboard is often on the stick's controller. That is left for later.

### 7. Input

- **`input`** is a persistent process that serves `Input_Controller` to the screen and `Event_Source` to `vga-console`, and takes any number of sources through `Devices.Input_Sources`: `ps2` gives it one at install, and `usb-hid` one for each keyboard and mouse it takes. Sources come and go while it runs.
- **Modifiers are per source.** Shift held on one keyboard doesn't change the keys of another.
- **One keyboard layout for both.** The layout, modifiers and dead keys move out of `PS2.Key_Codes` into a library keyed by key position. `ps2` maps scan code set 1 to positions, and `usb-hid` maps HID usages to them, so the same key gives the same `Rose.Keys` code from either (#1777).
- **The screen and `vga-console` don't change**: `install.list` gives them `input`'s caps instead of `ps2`'s.

### 8. DMA

Controllers' schedules and buffers are in `device-pages`, below 4 GB. UHCI, OHCI and EHCI (without its 64-bit option) address 32 bits, and ADR 0069 keeps physical memory to the first 4 GB on x86_64 as well.

### 9. Not in this ADR

- xHCI (USB 3), and isochronous transfers.
- Full HID report descriptors: `usb-hid` speaks the boot protocol, so absolute pointers and other HID devices wait.
- The persistent store or log on removable media.
- USB in the install and update boots (section 6).

## Consequences

- **New programs:** `usb`, `usb-uhci`, `usb-hid`, `usb-storage` and `input` in 0.6.0, and `usb-ohci` and `usb-ehci` in 0.7.0, each in `src/drivers` with its `.driver` file.
- **New interfaces** in the `Devices` group: `USB_Device`, `USB_Controller`, `USB_Registry`, `USB_Offers` and `Input_Sources`.
- **`install.list`** gains `provides_usb` and `requires_usb`, and `input` comes between `ps2` and the screen. `restore-install` learns the new flags.
- **`ps2`** gives its source to `input` instead of serving the screen and `vga-console` directly, and its layout code moves to the shared library.
- **Derivation records:** each attached interface uses one, of the kernel's 4,095, while it is attached.
- **Tests** run in QEMU with `usb-kbd`, `usb-mouse`, `usb-storage` and `usb-hub` on `piix3-usb-uhci`, `pci-ohci` and `ich9-usb-ehci1`. The typing tests can run against `usb-kbd`, which QEMU sends keys to when it is attached.
- **A machine with only a USB keyboard** depends on `usb-hid` for its keyboard once a controller is taken. A serial console is the way in if that fails.

## Alternatives considered

- **No `usb` process: a library in each controller process, matching for itself.** Then each class process has to be wired to every controller process, and `install.list` has one provider of each kind. With `usb`, a class process is wired once and gets devices from every controller.
- **`usb` on the data path,** owning the device tree and forwarding transfers. One more call on every transfer, and a stuck controller would hold up the others behind `usb`.
- **One process per controller function.** Each program is launched once; it would need numbered copies of each controller program in the install.
- **A listener that the controller calls with each report,** as `ps2` calls the screen. A class process that stops answering would then stop the controller, and every device on it.
- **Controllers that call `usb` to report, and `usb` that calls handlers to offer** (this ADR before #2012). A class process registering a second handler while `usb` offered it an interface waited for `usb` while `usb` waited for it, and a controller reporting while `usb` called it would do the same. Signals and pulls make every call one way.
- **Restore as a protocol of its own,** with controllers trying to give devices back their old addresses and caps. A restore resets the devices anyway, and treating it as unplug and plug again means one path, tested by hot plug.
- **Taking the controllers in the install boot,** so that `isofs` reads the stick directly. It needs the whole USB stack in the install boot to keep the keyboard (section 6).
