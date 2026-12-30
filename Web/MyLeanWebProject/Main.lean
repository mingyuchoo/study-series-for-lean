import MyLeanWebProject

open MyLeanWebProject

private def usage : String :=
  "Usage: myleanwebproject [--host IPV4] [--port PORT]   (default: 127.0.0.1 8080)"

private structure Options where
  host : Std.Net.IPv4Addr := .ofParts 127 0 0 1
  port : UInt16 := 8080

private def parseArgs (opts : Options) : List String → Option Options
  | [] => some opts
  | "--host" :: value :: rest => do
    parseArgs { opts with host := ← Std.Net.IPv4Addr.ofString value } rest
  | "--port" :: value :: rest => do
    let port ← value.toNat?
    guard (port < 65536)
    parseArgs { opts with port := port.toUInt16 } rest
  | _ => none

def main (args : List String) : IO UInt32 := do
  if args.contains "--help" then
    IO.println usage
    return 0
  let some opts := parseArgs {} args
    |
    IO.eprintln usage
    return 2
  Server.run opts.host opts.port
  return 0
