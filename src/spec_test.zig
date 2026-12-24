const std = @import("std");
const spec = @import("wasm-spec-test");

/// Main entry point for spec test runner
/// Supports both .wast/.wat text format and .json spec test format
pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const args = try parseArgs(io, try init.minimal.args.toSlice(init.arena.allocator()));

    var arena = std.heap.ArenaAllocator.init(std.heap.c_allocator);
    defer arena.deinit();
    const allocator = arena.allocator();

    if (args.file_name) |file_path| {
        var runner = try spec.SpecTestRunneer.new(allocator, args.verbose);
        try runner.execFromFile(io, file_path);
    } else {
        std.debug.print("Usage: spec_test [-s|-v] <file.wast|file.json>\n", .{});
        std.debug.print("  -s: silent mode\n", .{});
        std.debug.print("  -v: verbose mode\n", .{});
        std.process.exit(1);
    }
}

const Args = struct {
    verbose: u8,
    file_name: ?[]const u8,
};

fn parseArgs(io: std.Io, argv: []const [:0]const u8) !Args {
    var verbose: u8 = 1;
    var file_name: ?[]const u8 = null;

    var pos: usize = 1;
    while (pos < argv.len) : (pos += 1) {
        const arg: []const u8 = argv[pos];
        if (std.mem.eql(u8, arg, "-s")) {
            verbose = 0;
        } else if (std.mem.eql(u8, arg, "-v")) {
            verbose = 2;
        } else if (std.mem.eql(u8, arg, "-b")) {
            pos += 1;
            const base_dir = argv[pos];
            try std.process.setCurrentPath(io, base_dir);
        } else {
            file_name = arg;
        }
    }

    return Args{ .verbose = verbose, .file_name = file_name };
}
