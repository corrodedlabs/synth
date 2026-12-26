/* What Kotlin and the table say to each other. Commands come down as text lines. A card that is played,
 * raised by a first tap or refused goes up. */
#include <SDL3/SDL_system.h>
#include <jni.h>
#include <stdio.h>
#include <string.h>
#include <sys/system_properties.h>

#include "commands.h"
#include "core/log.h"
#include "diagnostics.h"
#include "gpu_desc.h"
#include "table.h"

static jclass bridge_class;
static jmethodID card_played_method;
static jmethodID card_unplayable_method;
static jmethodID card_raised_method;

JNIEXPORT void JNICALL Java_dev_synth_app_TableBridge_nativeAttach(JNIEnv *env, jclass cls)
{
    /* Kept here because a native thread's FindClass can't see the app's classes. */
    bridge_class = (*env)->NewGlobalRef(env, cls);
    card_played_method = (*env)->GetStaticMethodID(env, cls, "onCardPlayed", "(Ljava/lang/String;)V");
    card_unplayable_method = (*env)->GetStaticMethodID(env, cls, "onCardUnplayable", "(Ljava/lang/String;)V");
    card_raised_method = (*env)->GetStaticMethodID(env, cls, "onCardRaised", "(Ljava/lang/String;)V");
}

/* Null when this phone's GPU can run the table, else a short reason. The activity calls it before SDL
 * starts, so an unsupported phone gets a screen in place of closing. In debug builds,
 * `setprop debug.synth.force_unsupported 1` makes any phone fail it, to test that screen. */
JNIEXPORT jstring JNICALL Java_dev_synth_app_TableBridge_nativeGpuSupported(JNIEnv *env, jclass cls, jboolean debug)
{
    char why[256];
    bool ok = gpu_check_support(&synth_gpu_desc, why, sizeof why);
    char forced[PROP_VALUE_MAX] = "";
    if (debug)
        __system_property_get("debug.synth.force_unsupported", forced);
    if (!strcmp(forced, "1")) {
        ok = false;
        snprintf(why, sizeof why, "forced for testing (debug.synth.force_unsupported)");
    }
    return ok ? NULL : (*env)->NewStringUTF(env, why);
}

/* The table's diagnostics snapshot (diagnostics.h), "{}" until the table has started. */
JNIEXPORT jstring JNICALL Java_dev_synth_app_TableBridge_nativeDiagnostics(JNIEnv *env, jclass cls)
{
    char json[8192];
    synth_diagnostics(json, sizeof json);
    return (*env)->NewStringUTF(env, json);
}

/* Where the table puts the seats and our card for a view this size, in dp: the overlay draws the rings and
 * names there. x and y of seats 1, 2 and 3, then of our card, and the highest a raised card of the hand reaches.
 * Pure, so any thread may ask. */
JNIEXPORT jfloatArray JNICALL Java_dev_synth_app_TableBridge_nativeLayout(JNIEnv *env, jclass cls, jfloat width, jfloat height, jfloat top, jfloat side)
{
    TableLayout l = table_fitted_layout(width, height, top, side);
    jfloat out[9] = {l.seats[1].x, l.seats[1].y, l.seats[2].x, l.seats[2].y, l.seats[3].x, l.seats[3].y, l.played[0].x, l.played[0].y,
                     l.raised_top};
    jfloatArray array = (*env)->NewFloatArray(env, 9);
    if (array)
        (*env)->SetFloatArrayRegion(env, array, 0, 9, out);
    return array;
}

/* Left, top, right and bottom of each card of a hand of `count`, in dp (table_fan_bounds). Pure too. */
JNIEXPORT jfloatArray JNICALL Java_dev_synth_app_TableBridge_nativeFan(JNIEnv *env, jclass cls, jfloat width, jfloat height, jint count)
{
    float bounds[TABLE_MAX_HAND][4];
    int found = table_fan_bounds(width, height, count, bounds);
    jfloatArray array = (*env)->NewFloatArray(env, found * 4);
    if (array)
        (*env)->SetFloatArrayRegion(env, array, 0, found * 4, bounds[0]);
    return array;
}

JNIEXPORT void JNICALL Java_dev_synth_app_TableBridge_nativeCommand(JNIEnv *env, jclass cls, jstring line)
{
    const char *text = (*env)->GetStringUTFChars(env, line, NULL);
    commands_push(text);
    (*env)->ReleaseStringUTFChars(env, line, text);
}

static void bridge_call_string(jmethodID method, const char *card)
{
    JNIEnv *env = SDL_GetAndroidJNIEnv();
    if (!env || !bridge_class || !method)
        return;
    jstring text = (*env)->NewStringUTF(env, card);
    (*env)->CallStaticVoidMethod(env, bridge_class, method, text);
    (*env)->DeleteLocalRef(env, text);
    if ((*env)->ExceptionCheck(env)) {
        (*env)->ExceptionDescribe(env);
        (*env)->ExceptionClear(env);
    }
}

void bridge_card_played(const char *card)
{
    bridge_call_string(card_played_method, card);
}

void bridge_card_unplayable(const char *card)
{
    bridge_call_string(card_unplayable_method, card);
}

void bridge_card_raised(const char *card)
{
    bridge_call_string(card_raised_method, card);
}
