// ---------------------------------------------------------------------------
// Init.m -- registration of all handlers and the user interface.
//
// The intrinsics below are the public interface (Magma CamelCase names, with
// the prefix MaRDI).  save_mardi_json / load_mardi_json are the names of the
// first prototype and are kept for compatibility.
// ---------------------------------------------------------------------------

import "Core.m": GlobalGet, GlobalSet, SaveRoot, LoadRoot, RegisterProfile, RegisterNamespace,
                 HRF, register_serialization_type, load_object_foreign;
import "Basic.m": RegisterBasicTypes;
import "Containers.m": RegisterContainerTypes;
import "Rings.m": RegisterRingTypes;
import "Fields.m": RegisterFieldTypes;
import "Combinatorics.m": RegisterCombinatoricsTypes;
import "Groups.m": RegisterGroupTypes;

// Register all handlers, once per session.  This cannot be done with
// top-level statements in the handler files: Magma runs the top-level code
// of a package file only when something in that file is used.
procedure EnsureInitialized()
  C := GlobalGet("cache");
  if IsDefined(C, "initialized") then
    return;
  end if;
  // profiles and namespaces (see Core.m): the Magma namespace uses Oscar's
  // type names and encodings for now
  // warnings (e.g. unknown namespaces) are shown unless switched off with
  // SetVerbose("MaRDI", 0)
  SetVerbose("MaRDI", 1);
  RegisterProfile("oscar", "");
  RegisterProfile("magma", "oscar");
  RegisterNamespace("Oscar", "oscar");
  RegisterNamespace("Magma", "magma");
  RegisterNamespace("mrdi", "magma");
  // objects of namespaces that are not known are loaded as associative arrays
  register_serialization_type(rec< HRF | key := "__foreign__", name := "__foreign__", uses_id := false,
    singleton := false, load_object := load_object_foreign >);
  RegisterBasicTypes();
  RegisterContainerTypes();
  RegisterRingTypes();
  RegisterFieldTypes();
  RegisterCombinatoricsTypes();
  RegisterGroupTypes();
  C := GlobalGet("cache");
  C["initialized"] := true;
  GlobalSet("cache", C);
end procedure;

intrinsic MaRDIToString(obj::Any : Namespace := "Magma") -> MonStgElt
{Serialize obj to a string in the MaRDI file format. Namespace is "Magma" (default: the shared mrdi namespace, Oscar's types for what is not in mrdi, and Magma's instances) or "Oscar" (a file for Oscar 1.8).}
  EnsureInitialized();
  return SaveRoot(obj, false, Namespace);
end intrinsic;

intrinsic MaRDIFromString(s::MonStgElt) -> Any
{Load an object from a string in the MaRDI file format (Magma or Oscar namespace).}
  EnsureInitialized();
  return LoadRoot(s);
end intrinsic;

intrinsic MaRDISave(filename::MonStgElt, obj::Any : Namespace := "Magma")
{Save obj to the file filename in the MaRDI file format. Namespace is "Magma" (default: the shared mrdi namespace, Oscar's types for what is not in mrdi, and Magma's instances; for Oscar 1.9 and later) or "Oscar" (a file for Oscar 1.8).}
  EnsureInitialized();
  require Namespace in ["Magma", "Oscar"]: "Namespace must be \"Magma\" or \"Oscar\"";
  // the file is written while the object is serialized (no string of the
  // whole file is built)
  F := Open(filename, "w");
  dummy := SaveRoot(obj, F, Namespace);
  delete F;
end intrinsic;

intrinsic MaRDILoad(filename::MonStgElt) -> Any
{Load an object from a file in the MaRDI file format (Magma or Oscar namespace, e.g. written by Oscar's save). Files ending in .gz are decompressed with gunzip.}
  EnsureInitialized();
  n := #filename;
  if n gt 3 and Substring(filename, n - 2, 3) eq ".gz" then
    str := Pipe("gunzip -c '" cat filename cat "'", "");
  else
    str := Read(filename);
  end if;
  return LoadRoot(str);
end intrinsic;

intrinsic save_mardi_json(filename::MonStgElt, obj::Any : Namespace := "Magma")
{Same as MaRDISave (name of the first prototype).}
  MaRDISave(filename, obj : Namespace := Namespace);
end intrinsic;

intrinsic load_mardi_json(filename::MonStgElt) -> Any
{Same as MaRDILoad (name of the first prototype).}
  return MaRDILoad(filename);
end intrinsic;

intrinsic MaRDIResetState()
{Forget all UUIDs assigned to or loaded for objects in this session.}
  GlobalSet("id_to_obj", AssociativeArray());
  GlobalSet("obj_refs", [* *]);
  C := AssociativeArray();
  ok, v := IsDefined(GlobalGet("cache"), "initialized");
  if ok then
    C["initialized"] := v;
  end if;
  GlobalSet("cache", C);
end intrinsic;

intrinsic MaRDISupportedTypes() -> SeqEnum
{The type names (with _instance where relevant) that can be loaded, over all profiles.}
  EnsureInitialized();
  HH := GlobalGet("handlers");
  return Sort(&cat[[k : k in Keys(HH[p])] : p in Keys(HH)]);
end intrinsic;
