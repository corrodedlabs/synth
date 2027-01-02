plugins {
    id("com.android.application")
    id("org.jetbrains.kotlin.android")
    id("org.jetbrains.kotlin.plugin.compose")
    id("com.google.gms.google-services") apply false
}

// Invite notifications need Firebase's file for this app. Without it the app builds and runs, and offers none.
if (file("google-services.json").exists()) apply(plugin = "com.google.gms.google-services")

// A debug build beside the Play Store's app on one phone, with its own ID and name, on a server of ours: see android/README.md.
val testServer = project.findProperty("synth.testServer") as String?

// Release signing comes from the environment, so keys never enter the repo: see android/README.md.
val keystore: String? = System.getenv("SYNTH_KEYSTORE")

android {
    namespace = "dev.synth.app"
    compileSdk = 36
    ndkVersion = "27.1.12297006"

    defaultConfig {
        // The ID Play and the phone see. It can never change after the first upload. The Kotlin
        // package (namespace) stays dev.synth.app, which the JNI names in native/src/jni.c depend on.
        applicationId = "com.respawnfi.twentyeight"
        minSdk = 29
        targetSdk = 36
        versionCode = (System.getenv("SYNTH_VERSION_CODE") ?: "1").toInt()
        versionName = "0.9"
        // Phones are arm64. Add x86_64 with -Psynth.abis=x86_64 to test on an emulator.
        ndk { abiFilters += (project.findProperty("synth.abis") as String? ?: "arm64-v8a").split(",") }
        externalNativeBuild {
            cmake {
                arguments += listOf("-DANDROID_STL=c++_static", "-DANDROID_SUPPORT_FLEXIBLE_PAGE_SIZES=ON")
                targets += listOf("game", "SDL3-shared")
            }
        }
        buildConfigField("String", "SERVER_URL", "\"wss://twenty-eight-game.fly.dev/test\"")
        manifestPlaceholders["label"] = "28"
    }
    signingConfigs {
        if (keystore != null) {
            create("release") {
                storeFile = file(keystore)
                storePassword = System.getenv("SYNTH_KEYSTORE_PASSWORD")
                keyAlias = System.getenv("SYNTH_KEY_ALIAS")
                keyPassword = System.getenv("SYNTH_KEY_PASSWORD")
            }
        }
    }
    buildTypes {
        debug {
            if (testServer != null) {
                applicationIdSuffix = ".test"
                manifestPlaceholders["label"] = "28 Test"
                buildConfigField("String", "SERVER_URL", "\"$testServer\"")
            }
        }
        release {
            isMinifyEnabled = false
            // The native libraries' function names go in the bundle, so Play shows them in crashes.
            ndk { debugSymbolLevel = "SYMBOL_TABLE" }
            if (keystore != null) signingConfig = signingConfigs.getByName("release")
        }
    }
    buildFeatures {
        compose = true
        buildConfig = true
    }
    compileOptions {
        sourceCompatibility = JavaVersion.VERSION_17
        targetCompatibility = JavaVersion.VERSION_17
    }
    kotlinOptions { jvmTarget = "17" }
    externalNativeBuild {
        cmake {
            path = file("../../native/CMakeLists.txt")
            version = "3.22.1"
        }
    }
    sourceSets {
        getByName("main").assets.srcDir("build/generated/synth/assets")
        getByName("debug").jniLibs.srcDir("build/generated/synth/layers")
    }
    // Unit tests run on the computer, where Android's own classes are empty: they answer 0, false or null.
    testOptions { unitTests.isReturnDefaultValues = true }
    packaging {
        // The Vulkan loader looks for layers as files in the app's library folder.
        jniLibs.useLegacyPackaging = true
    }
}

// Assets and layers appear when CMake configures, so the merge steps have to wait for it.
afterEvaluate {
    listOf("Debug", "Release").forEach { variant ->
        tasks.matching { it.name == "merge${variant}Assets" || it.name == "merge${variant}JniLibFolders" }
            .configureEach { dependsOn("externalNativeBuild$variant") }
    }
}

dependencies {
    implementation(project(":core"))
    implementation(platform("androidx.compose:compose-bom:2025.06.01"))
    implementation("androidx.compose.ui:ui")
    implementation("androidx.compose.foundation:foundation")
    implementation("androidx.compose.material3:material3")
    implementation("androidx.lifecycle:lifecycle-runtime-ktx:2.9.1")
    implementation("androidx.savedstate:savedstate-ktx:1.3.0")
    implementation("com.squareup.okhttp3:okhttp:4.12.0")
    implementation("org.jetbrains.kotlinx:kotlinx-coroutines-android:1.10.2")
    implementation("androidx.core:core-ktx:1.16.0")
    implementation("androidx.core:core-splashscreen:1.0.1")
    implementation("androidx.browser:browser:1.8.0")
    implementation("com.google.android.play:app-update-ktx:2.1.0") // the start screen's "update" offer
    implementation("com.google.android.play:review-ktx:2.0.2") // native Play in-app review after match wins
    implementation("io.sentry:sentry-android:8.14.0") // JVM, ANR & C17/Vulkan NDK crash capture
    implementation("com.google.firebase:firebase-messaging:25.0.1") // invites as notifications (InvitePush.kt)
    testImplementation(kotlin("test"))
    testImplementation("com.squareup.okhttp3:mockwebserver:4.12.0")
}
