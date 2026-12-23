# thirdparty

Libraries of the original (Delphi 6/7) KSLC build. They come from xoft's own repository
https://github.com/madmaxoft/KSLC (single commit "Initial code dump"), unchanged unless noted.
They are only needed for Delphi builds; Lazarus does not use any of them.

| folder | what | needed for | licence |
|---|---|---|---|
| `jcl/` | JEDI Code Library 1.x, only `jclDebug`, `JclHookExcept` and the units they use | Delphi 6/7 builds with stack traces for unhandled exceptions (`KS_JCL`) | MPL 1.1, see the header of each file |
| `png/` | `pngimage` 1.564 (TPNGObject) with the statically linked zlib 1.2.3 (`zlibpas.pas`, `obj\*.obj`, OMF format, Win32 only) | Delphi 6/7 (the VCL of Delphi 2009+ has its own `pngimage`; do NOT add this folder to its search path) | see `pngimage.pas` |
| `zlib/ZLib1Dll.pas` | the original wrapper of `zlib1.dll` (`gzOpen`, `gzRead`, ...) | optional `KS_GZ_DLL` build of `uKSGz` | public domain (`LICENSE.xoft-unlicense`); only change: `PAnsiChar`/`AnsiString` |

Newer Delphi versions (2009 and later): install JCL 2.x from GetIt / the JCL installer and define `KS_JCL2`;
the files in `jcl/` are too old for them, and `KS_JCL` is ignored there.

`zlib1.dll` itself is not in any repository. It was published on the KSLC page of xoft.cz
(`zlib1.zip`, 33 KB). `uKSGz` does not need it unless it is built with `KS_GZ_DLL`.
