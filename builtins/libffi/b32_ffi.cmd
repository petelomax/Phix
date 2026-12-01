gcc -m32 -shared -o E:\downloads\misc\libffi\libffi-3.8.0\dist32\bin\libffi-8.32.dll ^
-Wl,--no-undefined ^
-Wl,-subsystem,windows ^
E:\downloads\misc\libffi\libffi-3.8.0\i686-w64-mingw32\src\.libs\prep_cif.o ^
E:\downloads\misc\libffi\libffi-3.8.0\i686-w64-mingw32\src\.libs\types.o ^
E:\downloads\misc\libffi\libffi-3.8.0\i686-w64-mingw32\src\x86\.libs\sysv.o ^
E:\downloads\misc\libffi\libffi-3.8.0\i686-w64-mingw32\src\x86\.libs\ffi.o ^
-Os

strip --strip-all E:\downloads\misc\libffi\libffi-3.8.0\dist32\bin\libffi-8.32.dll
::strip --strip-all E:\downloads\misc\libffi\libffi-3.8.0\dist32\bin\libffi-8.dll

