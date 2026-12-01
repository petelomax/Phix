gcc -shared -o E:\downloads\misc\libffi\libffi-3.8.0\dist64\bin\libffi-8.64.dll ^
-Wl,--no-undefined ^
-Wl,-subsystem,windows ^
E:\downloads\misc\libffi\libffi-3.8.0\x86_64-w64-mingw32\src\.libs\prep_cif.o ^
E:\downloads\misc\libffi\libffi-3.8.0\x86_64-w64-mingw32\src\.libs\types.o ^
E:\downloads\misc\libffi\libffi-3.8.0\x86_64-w64-mingw32\src\x86\.libs\ffiw64.o ^
E:\downloads\misc\libffi\libffi-3.8.0\x86_64-w64-mingw32\src\x86\.libs\win64.o ^
-Os

strip --strip-all E:\downloads\misc\libffi\libffi-3.8.0\dist64\bin\libffi-8.64.dll
::strip --strip-all E:\downloads\misc\libffi\libffi-3.8.0\dist64\bin\libffi-8.dll

