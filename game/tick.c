/* The game's own clock, for repeatable games.
 *
 * StarCraft times speech and screen moves by GetTickCount, so scripts that wait for them went on sooner or later as the
 * machine was faster or slower. This library is loaded in place of BWAPI.dll, which it loads in turn. It makes each look
 * at the clock one millisecond later than the last (or as many as the variable TICK says), once the mission runs.
 *
 * Build it with build_tick.sh. */
#include <windows.h>
#include <string.h>
#include <stdlib.h>

#define FRAMES (*(volatile DWORD *)0x0057F23C) /* frames played, version 1.16.1 */

static DWORD now, owner, step = 1;
static volatile LONG on;

/* Takes the place of GetTickCount. Until the first frame it is the real clock. */
static DWORD WINAPI tick(void) {
    DWORD me = GetCurrentThreadId();
    if (!on) {
        if (!FRAMES) return now = GetTickCount();
        owner = me;
        on = 1;
    }
    return me == owner ? (now += step) : now; /* no other thread moves it */
}

/* Puts tick() in place of GetTickCount in the list of functions that StarCraft.exe imports from kernel32.dll. */
static void hook(void) {
    BYTE *base = (BYTE *)GetModuleHandleA(NULL);
    IMAGE_NT_HEADERS *header = (IMAGE_NT_HEADERS *)(base + ((IMAGE_DOS_HEADER *)base)->e_lfanew);
    IMAGE_IMPORT_DESCRIPTOR *library =
        (IMAGE_IMPORT_DESCRIPTOR *)(base + header->OptionalHeader.DataDirectory[1].VirtualAddress);
    for (; library->Name; library++) {
        DWORD names = library->OriginalFirstThunk ? library->OriginalFirstThunk : library->FirstThunk;
        IMAGE_THUNK_DATA *name = (IMAGE_THUNK_DATA *)(base + names);
        IMAGE_THUNK_DATA *address = (IMAGE_THUNK_DATA *)(base + library->FirstThunk);
        if (_stricmp((char *)base + library->Name, "kernel32.dll")) continue;
        for (; name->u1.AddressOfData; name++, address++) {
            IMAGE_IMPORT_BY_NAME *import = (IMAGE_IMPORT_BY_NAME *)(base + name->u1.AddressOfData);
            if (!(name->u1.Ordinal & IMAGE_ORDINAL_FLAG) && !strcmp((char *)import->Name, "GetTickCount")) {
                DWORD old;
                VirtualProtect(address, 4, PAGE_READWRITE, &old);
                address->u1.Function = (DWORD)tick;
                VirtualProtect(address, 4, old, &old);
            }
        }
    }
}

BOOL WINAPI DllMain(HINSTANCE self, DWORD why, LPVOID more) {
    char value[8];
    if (why == DLL_PROCESS_ATTACH) {
        if (GetEnvironmentVariableA("TICK", value, 8)) step = atoi(value);
        hook();
        return LoadLibraryA("bwapi-data\\BWAPI.dll") != NULL;
    }
    return TRUE;
}
