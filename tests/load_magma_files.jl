# Load the files written by tests/test_roundtrip.m (or, with the argument
# magma_stress, by tests/test_stress.m) with Oscar.
# Run from the package directory:   julia tests/load_magma_files.jl [magma_stress]
using Oscar
dir = joinpath(@__DIR__, isempty(ARGS) ? "magma_files" : ARGS[1])
nok = 0; nfail = 0
for f in sort(readdir(dir))
  endswith(f, ".mrdi") || continue
  try
    Oscar.Serialization.reset_global_serializer_state()
    x = load(joinpath(dir, f))
    s = sprint(show, x; context = :compact => true)
    println("ok    ", rpad(f, 26), typeof(x), "  ", first(s, 100))
    global nok += 1
  catch e
    println("FAIL  ", rpad(f, 26), first(sprint(showerror, e), 200))
    global nfail += 1
  end
end
println("\n$nok files loaded, $nfail failed")
