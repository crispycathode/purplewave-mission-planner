/* Films a game while it is played: one picture for every frame of it (play.py --film, film.sh).
 *
 * This library is loaded in place of BWAPI.dll, which it loads in turn. StarCraft draws its screen
 * after each step of the game, from one place in its code. The library puts its own function in
 * that place. The function lets the game draw, copies the finished picture into a pipe, and only
 * then lets the game go on. So a picture shows its own frame however busy the machine is, and
 * picture N (counted from 0) is frame N. If a frame was not drawn, the next picture is sent once
 * more for it, so that the count stays right, and film.txt says so.
 *
 * The library never changes anything that the game or the bot decides by. The pictures leave out
 * the mouse pointer, the shapes and texts that a bot draws, and the greetings of BWAPI and of the
 * launcher.
 *
 * /out/film.txt has a line for each picture: the frame, how many frames were missed before it, the
 * time of day in milliseconds, and the milliseconds that copying took.
 *
 * Build it with build_film.sh. */
#include <windows.h>
#include <stdio.h>
#include <string.h>

/* Places in the memory of StarCraft, version 1.16.1 */

#define FRAMES_PLAYED (*(volatile DWORD *)0x0057F23C)
#define GAME_RUNNING (*(volatile BYTE *)0x006D11EC)

/* The battlefield, one byte a pixel: without the console, and without the pointer */
#define FIELD_WIDTH (*(WORD *)0x006CEFF0)
#define FIELD_HEIGHT (*(WORD *)0x006CEFF2)
#define FIELD_PIXELS (*(BYTE **)0x006CEFF4)
/* The function that draws the battlefield: the game's own, or BWAPI's once that is there */
#define FIELD_DRAWING (*(BYTE **)0x006CEFC4)

#define PALETTE ((BYTE *)0x006CE320)                  /* 256 times red, green, blue, 0 */
#define TEXT_LINE(i) ((char *)0x00640B60 + 218 * (i)) /* the lines of text over the battlefield */
#define TEXT_LINES 13
#define POINTER ((short *)0x006CEF52) /* left, top, width, height */

/* The game's drawing, and the only instruction that calls it */
static void (*const draw_screen)(void) = (void (*)(void))0x0041E280;
#define DRAW_CALL ((BYTE *)0x0041CB23)

/* The game's own code lies between these */
#define GAME_CODE_START ((BYTE *)0x400000)
#define GAME_CODE_END ((BYTE *)0x700000)

/* Storm's SDrawLockSurface and SDrawUnlockSurface; surface 0 is the screen */
static BOOL(WINAPI *const lock_surface)(int, RECT *, BYTE **, int *, int) = (void *)0x00411E4E;
static BOOL(WINAPI *const unlock_surface)(int, void *, int, RECT *) = (void *)0x00411E48;

#define WIDTH 640
#define HEIGHT 480
#define PIXEL_COUNT (WIDTH * HEIGHT)
#define POINTER_LIMIT 300 /* a pointer that reaches below this line is left in the picture */

static BYTE picture[PIXEL_COUNT + 1024]; /* the pixels, then the palette */
static HANDLE film_pipe = INVALID_HANDLE_VALUE;
static FILE *notes;            /* film.txt, or NULL once filming has stopped */
static int last_frame = -1;    /* the last frame sent */
static int bot_drawings_known; /* 0 until BWAPI's drawing was looked at */

/* Overwrites a piece of the program in memory. */
static void patch(void *at, const void *code, int size) {
    DWORD old;
    VirtualProtect(at, size, PAGE_EXECUTE_READWRITE, &old);
    memcpy(at, code, size);
    VirtualProtect(at, size, old, &old);
    FlushInstructionCache(GetCurrentProcess(), at, size);
}

static void stop_filming(const char *why, int frame) {
    fprintf(notes, "# %s at frame %d\n", why, frame);
    fclose(notes);
    notes = NULL;
}

/* BWAPI 4.4 draws the battlefield and then the bot's texts and shapes over it. This takes out its
 * call for the second. */
static void leave_out_bot_drawings(void) {
    static const BYTE code_after_call[] = {0x0F, 0xB6, 0x0D};
    static const BYTE no_call[] = {0x31, 0xC0, 0x90, 0x90, 0x90}; /* xor eax, eax; three nops */
    BYTE *code = FIELD_DRAWING;
    if (!code || (code >= GAME_CODE_START && code < GAME_CODE_END)) return; /* not BWAPI's yet */

    bot_drawings_known = 1;
    if (code[0x47] == 0xE8 && !memcmp(code + 0x4C, code_after_call, sizeof code_after_call)) {
        patch(code + 0x47, no_call, sizeof no_call);
        if (notes) fprintf(notes, "# without the bot's drawings\n");
    } else if (notes) {
        fprintf(notes, "# another BWAPI: the bot's drawings are in the picture\n");
    }
}

/* Empties the lines of text with which BWAPI and the launcher greet. */
static void leave_out_greetings(void) {
    int i;
    for (i = 0; i < TEXT_LINES; i++) {
        char *line = TEXT_LINE(i);
        if (strstr(line, "BWAPI") || strstr(line, "iccup")) line[0] = 0;
    }
}

/* Copies the screen as the game has just drawn it. Where the pointer lies over the battlefield, the
 * pixels come from the battlefield in memory, which does not have it. Returns 0 on failure. */
static int copy_pixels(void) {
    BYTE *screen;
    int pitch, y;
    int left = max(POINTER[0], 0);
    int top = max(POINTER[1], 0);
    int width = min(POINTER[0] + POINTER[2], WIDTH) - left;
    int bottom = min(POINTER[1] + POINTER[3], HEIGHT);

    if (!lock_surface(0, NULL, &screen, &pitch, 0)) return 0;
    for (y = 0; y < HEIGHT; y++) memcpy(picture + WIDTH * y, screen + pitch * y, WIDTH);
    unlock_surface(0, screen, 0, NULL);

    if (width > 0 && bottom <= POINTER_LIMIT) {
        for (y = top; y < bottom; y++) {
            int start = WIDTH * y + left;
            memcpy(picture + start, FIELD_PIXELS + start, width);
        }
    }
    return 1;
}

/* Copies the palette in the order that ffmpeg reads: blue, green, red, opacity. */
static void copy_palette(void) {
    int i;
    for (i = 0; i < 256; i++) {
        BYTE *from = PALETTE + 4 * i;
        BYTE *to = picture + PIXEL_COUNT + 4 * i;
        to[0] = from[2];
        to[1] = from[1];
        to[2] = from[0];
        to[3] = 255;
    }
}

static int open_pipe(void) {
    if (film_pipe == INVALID_HANDLE_VALUE)
        film_pipe = CreateFileA("Z:\\tmp\\film", GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE,
                                NULL, OPEN_EXISTING, 0, NULL);
    return film_pipe != INVALID_HANDLE_VALUE;
}

/* Sends the picture so many times. Returns 0 if the pipe is broken. */
static int send_picture(int times) {
    DWORD at, sent;
    int i;
    for (i = 0; i < times; i++) {
        for (at = 0; at < sizeof picture; at += sent) {
            if (!WriteFile(film_pipe, picture + at, sizeof picture - at, &sent, NULL)) return 0;
            if (!sent) return 0;
        }
    }
    return 1;
}

static ULONGLONG time_of_day(void) {
    ULONGLONG now; /* in tenths of a microsecond, since 1601 */
    GetSystemTimeAsFileTime((FILETIME *)&now);
    return now / 10000 - 11644473600000ULL; /* in milliseconds, since 1970 */
}

/* The game calls this in place of its own drawing. */
static void draw_and_film(void) {
    int frame = FRAMES_PLAYED;
    int missed;
    ULONGLONG now;
    LARGE_INTEGER begun, done, ticks_a_second;

    if (GAME_RUNNING) {
        if (!bot_drawings_known) leave_out_bot_drawings();
        leave_out_greetings();
    }
    draw_screen();
    if (!GAME_RUNNING || frame <= last_frame || !notes) return;
    if (!FIELD_PIXELS || FIELD_WIDTH != WIDTH || FIELD_HEIGHT != HEIGHT) return;

    QueryPerformanceCounter(&begun);
    now = time_of_day();
    if (!open_pipe()) {
        stop_filming("no pipe", frame);
        return;
    }
    if (!copy_pixels()) return;
    copy_palette();
    missed = frame - last_frame - 1;
    if (!send_picture(missed + 1)) {
        stop_filming("the pipe broke", frame);
        return;
    }
    last_frame = frame;

    QueryPerformanceCounter(&done);
    QueryPerformanceFrequency(&ticks_a_second);
    fprintf(notes, "%d %d %I64u %.1f\n", frame, missed, now,
            1000.0 * (done.QuadPart - begun.QuadPart) / ticks_a_second.QuadPart);
    if (frame % 24 == 0) fflush(notes);
}

/* Lets the game call draw_and_film, if its code is the one we know. */
static void replace_draw_call(void) {
    static const BYTE known_call[] = {0xE8, 0x58, 0x17, 0x00, 0x00};
    BYTE new_call[5] = {0xE8}; /* a call, then how far away the function is */
    int distance = (BYTE *)draw_and_film - (DRAW_CALL + sizeof new_call);
    if (!memcmp(DRAW_CALL, known_call, sizeof known_call)) {
        memcpy(new_call + 1, &distance, sizeof distance);
        patch(DRAW_CALL, new_call, sizeof new_call);
    } else if (notes) {
        stop_filming("another StarCraft", 0);
    }
}

BOOL WINAPI DllMain(HINSTANCE self, DWORD why, LPVOID more) {
    BOOL counted;
    if (why != DLL_PROCESS_ATTACH) return TRUE;
    notes = fopen("Z:\\out\\film.txt", "w");
    replace_draw_call();
    /* A repeatable game also has its counted clock (tick.c), which loads BWAPI.dll in turn */
    counted = GetFileAttributesA("Z:\\count.dll") != INVALID_FILE_ATTRIBUTES;
    return LoadLibraryA(counted ? "Z:\\count.dll" : "bwapi-data\\BWAPI.dll") != NULL;
}
