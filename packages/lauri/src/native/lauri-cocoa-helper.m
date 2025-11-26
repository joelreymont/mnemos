//
// lauri-cocoa-helper.m
// Helper functions for ARM64 NSRect struct passing
//
// On ARM64, structs > 16 bytes cannot be passed by value in registers.
// These wrapper functions take individual doubles and construct NSRect
// internally, avoiding the ABI issues with CFFI struct passing.
//

#import <Foundation/Foundation.h>
#import <AppKit/AppKit.h>
#import <WebKit/WebKit.h>
#include <fenv.h>

// Clear floating-point exceptions after Cocoa calls
// SBCL traps on FP exceptions, but AppKit may set exception flags during normal operation
static inline void clear_fp_exceptions(void) {
    feclearexcept(FE_ALL_EXCEPT);
}

// NSWindow initWithContentRect:styleMask:backing:defer:
id lauri_window_init_content_rect(id window, double x, double y, double w, double h,
                                   NSUInteger styleMask, NSBackingStoreType backing, BOOL defer) {
    NSRect rect = NSMakeRect(x, y, w, h);
    id result = [(NSWindow *)window initWithContentRect:rect styleMask:styleMask backing:backing defer:defer];
    clear_fp_exceptions();  // Clear FP exceptions set by AppKit
    return result;
}

// NSWindow setFrame:display:
void lauri_window_set_frame(id window, double x, double y, double w, double h, BOOL display) {
    NSRect rect = NSMakeRect(x, y, w, h);
    [(NSWindow *)window setFrame:rect display:display];
    clear_fp_exceptions();
}

// NSView initWithFrame:
id lauri_view_init_frame(id view, double x, double y, double w, double h) {
    NSRect rect = NSMakeRect(x, y, w, h);
    id result = [(NSView *)view initWithFrame:rect];
    clear_fp_exceptions();
    return result;
}

// WKWebView initWithFrame:configuration:
id lauri_webview_init_frame(id webview, double x, double y, double w, double h, id config) {
    NSRect rect = NSMakeRect(x, y, w, h);
    id result = [(WKWebView *)webview initWithFrame:rect configuration:(WKWebViewConfiguration *)config];
    clear_fp_exceptions();
    return result;
}

// NSWindow setMinSize:
void lauri_window_set_min_size(id window, double w, double h) {
    [(NSWindow *)window setMinSize:NSMakeSize(w, h)];
    clear_fp_exceptions();
}

// NSWindow setMaxSize:
void lauri_window_set_max_size(id window, double w, double h) {
    [(NSWindow *)window setMaxSize:NSMakeSize(w, h)];
    clear_fp_exceptions();
}

// NSWindow setContentSize:
void lauri_window_set_content_size(id window, double w, double h) {
    [(NSWindow *)window setContentSize:NSMakeSize(w, h)];
    clear_fp_exceptions();
}

// NSWindow frame getter (returns via out parameters)
void lauri_window_get_frame(id window, double *x, double *y, double *w, double *h) {
    NSRect rect = [(NSWindow *)window frame];
    *x = rect.origin.x;
    *y = rect.origin.y;
    *w = rect.size.width;
    *h = rect.size.height;
    clear_fp_exceptions();
}

// WKUserScript creation helper
// Takes a C string for the source and handles all the ObjC correctly
id lauri_create_user_script(const char *source, int injection_time, BOOL for_main_frame_only) {
    NSLog(@"[lauri_create_user_script] Called with injection_time=%d, for_main_frame_only=%d", injection_time, for_main_frame_only);
    if (source == NULL) {
        NSLog(@"[lauri_create_user_script] ERROR: source is NULL!");
        return nil;
    }
    NSLog(@"[lauri_create_user_script] Source length: %lu", strlen(source));
    NSLog(@"[lauri_create_user_script] First 100 chars: %.100s", source);

    NSString *sourceStr = [NSString stringWithUTF8String:source];
    NSLog(@"[lauri_create_user_script] NSString created, length=%lu", (unsigned long)[sourceStr length]);

    WKUserScript *script = [[WKUserScript alloc] initWithSource:sourceStr
                                                  injectionTime:(WKUserScriptInjectionTime)injection_time
                                               forMainFrameOnly:for_main_frame_only];
    NSLog(@"[lauri_create_user_script] WKUserScript created: %@", script);
    clear_fp_exceptions();
    return script;
}

// Add user script to content controller - handles all ObjC properly
void lauri_add_user_script(id controller, const char *source, int injection_time, BOOL for_main_frame_only) {
    NSLog(@"[lauri_add_user_script] Called");
    if (source == NULL) {
        NSLog(@"[lauri_add_user_script] ERROR: source is NULL!");
        return;
    }
    NSLog(@"[lauri_add_user_script] Source length: %lu", strlen(source));

    @autoreleasepool {
        NSString *sourceStr = [[NSString alloc] initWithUTF8String:source];
        NSLog(@"[lauri_add_user_script] NSString created, length=%lu", (unsigned long)[sourceStr length]);

        WKUserScript *script = [[WKUserScript alloc] initWithSource:sourceStr
                                                      injectionTime:(WKUserScriptInjectionTime)injection_time
                                                   forMainFrameOnly:for_main_frame_only];
        NSLog(@"[lauri_add_user_script] WKUserScript created: %@", script);

        WKUserContentController *contentController = (WKUserContentController *)controller;
        NSLog(@"[lauri_add_user_script] Content controller: %@", contentController);

        [contentController addUserScript:script];
        NSLog(@"[lauri_add_user_script] Script added successfully");

        // Release the string - the script should have retained it
        [sourceStr release];
    }
    clear_fp_exceptions();
}

// Add script message handler to content controller
// Takes the handler object and handler name as C string
void lauri_add_script_message_handler(id controller, id handler, const char *name) {
    NSLog(@"[lauri_add_script_message_handler] Called with name=%s", name);
    if (name == NULL) {
        NSLog(@"[lauri_add_script_message_handler] ERROR: name is NULL!");
        return;
    }

    @autoreleasepool {
        NSString *nameStr = [NSString stringWithUTF8String:name];
        WKUserContentController *contentController = (WKUserContentController *)controller;

        NSLog(@"[lauri_add_script_message_handler] Adding handler %@ for name %@", handler, nameStr);
        [contentController addScriptMessageHandler:handler name:nameStr];
        NSLog(@"[lauri_add_script_message_handler] Handler added successfully");
    }
    clear_fp_exceptions();
}

// Convert WKScriptMessage body to JSON string
// WKScriptMessage.body can be NSNull, NSNumber, NSString, NSDate, NSArray, or NSDictionary
// This function serializes it to a JSON string for Lisp to parse
const char* lauri_script_message_body_to_json(id scriptMessage) {
    @autoreleasepool {
        WKScriptMessage *message = (WKScriptMessage *)scriptMessage;
        id body = [message body];

        NSLog(@"[lauri_script_message_body_to_json] Body class: %@", [body class]);

        if (body == nil || [body isKindOfClass:[NSNull class]]) {
            return strdup("null");
        }

        if ([body isKindOfClass:[NSString class]]) {
            // Wrap string in JSON format
            NSData *jsonData = [NSJSONSerialization dataWithJSONObject:body options:0 error:nil];
            if (jsonData) {
                NSString *jsonStr = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
                const char *result = strdup([jsonStr UTF8String]);
                [jsonStr release];
                return result;
            }
            return strdup("null");
        }

        if ([body isKindOfClass:[NSNumber class]]) {
            // NSNumber - could be boolean or number
            NSNumber *num = (NSNumber *)body;
            if (strcmp([num objCType], @encode(BOOL)) == 0) {
                return strdup([num boolValue] ? "true" : "false");
            }
            return strdup([[num stringValue] UTF8String]);
        }

        if ([body isKindOfClass:[NSDictionary class]] || [body isKindOfClass:[NSArray class]]) {
            NSError *error = nil;
            NSData *jsonData = [NSJSONSerialization dataWithJSONObject:body options:0 error:&error];
            if (error) {
                NSLog(@"[lauri_script_message_body_to_json] JSON serialization error: %@", error);
                return strdup("{}");
            }
            NSString *jsonStr = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
            const char *result = strdup([jsonStr UTF8String]);
            [jsonStr release];
            NSLog(@"[lauri_script_message_body_to_json] JSON result: %s", result);
            return result;
        }

        // Fallback: try to serialize as string
        NSLog(@"[lauri_script_message_body_to_json] Unknown body type, returning empty object");
        return strdup("{}");
    }
}

// Free a string allocated by lauri_script_message_body_to_json
void lauri_free_string(const char *str) {
    if (str != NULL) {
        free((void *)str);
    }
}

// Screenshot helpers

// Capture an NSView to NSBitmapImageRep
// Returns an autoreleased NSBitmapImageRep, or nil on failure
id NSBitmapImageRepFromView(id view) {
    @autoreleasepool {
        NSView *nsView = (NSView *)view;
        if (nsView == nil) {
            NSLog(@"[NSBitmapImageRepFromView] ERROR: view is nil");
            return nil;
        }

        NSRect bounds = [nsView bounds];
        NSLog(@"[NSBitmapImageRepFromView] View bounds: %.0f x %.0f", bounds.size.width, bounds.size.height);

        if (bounds.size.width <= 0 || bounds.size.height <= 0) {
            NSLog(@"[NSBitmapImageRepFromView] ERROR: Invalid view bounds");
            return nil;
        }

        // Get the backing scale factor for Retina support
        CGFloat scale = 1.0;
        NSWindow *window = [nsView window];
        if (window) {
            scale = [window backingScaleFactor];
        }

        // Create bitmap with proper scale
        NSBitmapImageRep *bitmapRep = [nsView bitmapImageRepForCachingDisplayInRect:bounds];
        if (bitmapRep == nil) {
            NSLog(@"[NSBitmapImageRepFromView] ERROR: Failed to create bitmap rep");
            return nil;
        }

        // Clear the bitmap
        [bitmapRep setSize:bounds.size];

        // Draw the view into the bitmap
        [nsView cacheDisplayInRect:bounds toBitmapImageRep:bitmapRep];

        NSLog(@"[NSBitmapImageRepFromView] Created bitmap: %lu x %lu pixels",
              (unsigned long)[bitmapRep pixelsWide], (unsigned long)[bitmapRep pixelsHigh]);

        // Retain for caller (caller must release)
        [bitmapRep retain];
        clear_fp_exceptions();
        return bitmapRep;
    }
}

// Write an NSBitmapImageRep to a PNG file
// Returns YES on success, NO on failure
BOOL WriteBitmapRepToPNG(id bitmapRep, const char *path) {
    @autoreleasepool {
        if (bitmapRep == nil || path == NULL) {
            NSLog(@"[WriteBitmapRepToPNG] ERROR: Invalid arguments");
            return NO;
        }

        NSBitmapImageRep *rep = (NSBitmapImageRep *)bitmapRep;
        NSString *pathStr = [NSString stringWithUTF8String:path];

        NSLog(@"[WriteBitmapRepToPNG] Writing to: %@", pathStr);

        // Get PNG representation
        NSData *pngData = [rep representationUsingType:NSBitmapImageFileTypePNG properties:@{}];
        if (pngData == nil) {
            NSLog(@"[WriteBitmapRepToPNG] ERROR: Failed to create PNG data");
            return NO;
        }

        // Write to file
        NSError *error = nil;
        BOOL success = [pngData writeToFile:pathStr options:NSDataWritingAtomic error:&error];

        if (!success) {
            NSLog(@"[WriteBitmapRepToPNG] ERROR: Failed to write file: %@", error);
        } else {
            NSLog(@"[WriteBitmapRepToPNG] Successfully wrote %lu bytes", (unsigned long)[pngData length]);
        }

        clear_fp_exceptions();
        return success;
    }
}
