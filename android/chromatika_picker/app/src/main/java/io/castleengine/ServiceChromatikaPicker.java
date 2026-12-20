package io.castleengine;

import android.app.Activity;
import android.content.ActivityNotFoundException;
import android.content.ContentResolver;
import android.content.Context;
import android.content.Intent;
import android.graphics.Bitmap;
import android.graphics.BitmapFactory;
import android.graphics.ColorSpace;
import android.graphics.ImageDecoder;
import android.graphics.Matrix;
import android.media.ExifInterface;
import android.net.Uri;
import android.os.Build;
import android.provider.MediaStore;
import android.view.View;
import androidx.core.graphics.Insets;
import androidx.core.view.ViewCompat;
import androidx.core.view.WindowInsetsCompat;
import java.io.IOException;
import java.io.InputStream;

public final class ServiceChromatikaPicker extends ServiceAbstract {
    private static final int PICK_PHOTO = 3024;
    private static final int SAVE_PHOTO = 3025;
    private static final int MAX_SIDE = 1600;
    private Uri current, waiting;
    private boolean ready, loading;
    private PhotoExport export;

    public ServiceChromatikaPicker(MainActivity activity) {
        super(activity);
    }

    @Override public String getName() {
        return "chromatika_picker";
    }

    @Override public void onCreate() {
        super.onCreate();
        // Include cutouts and reserve space for transient navigation buttons
        // in the safe borders sent to Castle, even when the bars are hidden.
        View decor = getActivity().getWindow().getDecorView();
        ViewCompat.setOnApplyWindowInsetsListener(decor, (view, insets) -> {
            Insets bars = insets.getInsetsIgnoringVisibility(
                WindowInsetsCompat.Type.systemBars() | WindowInsetsCompat.Type.displayCutout());
            messageSend(new String[]{"safe-borders",
                Integer.toString(bars.top), Integer.toString(bars.right),
                Integer.toString(bars.bottom), Integer.toString(bars.left)
            });
            return WindowInsetsCompat.CONSUMED;
        });
        onNewIntent(getActivity().getIntent());
    }

    @Override public void onNewIntent(Intent intent) {
        if (intent == null) return;
        Uri uri;
        if (Intent.ACTION_VIEW.equals(intent.getAction())) uri = intent.getData();
        else if (Intent.ACTION_SEND.equals(intent.getAction())) {
            Object stream = intent.getParcelableExtra(Intent.EXTRA_STREAM);
            uri = stream instanceof Uri ? (Uri)stream : null;
            if (uri == null && intent.getClipData() != null && intent.getClipData().getItemCount() > 0)
                uri = intent.getClipData().getItemAt(0).getUri();
        } else return;
        if (uri == null || !"content".equals(uri.getScheme())) return;
        waiting = uri;
        openWaiting();
    }

    private void openWaiting() {
        if (!ready || waiting == null || loading || export != null) return;
        Uri uri = waiting;
        waiting = null;
        loading = true;
        messageSend(new String[]{"chromatika-loading"});
        load(uri);
    }

    @Override public boolean messageReceived(String[] parts) {
        if (parts.length == 1 && parts[0].equals("chromatika-ready")) {
            ready = true;
            openWaiting();
            return true;
        }
        if (parts.length == 4 && parts[0].equals("chromatika-export")) {
            if (loading || export != null) return true;
            export = new PhotoExport(getActivity().getApplicationContext(), current,
                parts[1], Integer.parseInt(parts[2]), parts[3].equals("share"));
            if (!export.share && Build.VERSION.SDK_INT < 29) {
                Intent save = new Intent(Intent.ACTION_CREATE_DOCUMENT)
                    .addCategory(Intent.CATEGORY_OPENABLE).setType("image/jpeg")
                    .putExtra(Intent.EXTRA_TITLE, export.name);
                try {
                    getActivity().startActivityForResult(save, SAVE_PHOTO);
                } catch (ActivityNotFoundException | SecurityException error) {
                    finishExport("chromatika-export-error");
                }
            } else render(null);
            return true;
        }
        if (parts.length != 1 || !parts[0].equals("chromatika-open")) return false;
        if (loading || export != null) return true;
        try {
            if (Build.VERSION.SDK_INT >= 33) {
                try {
                    getActivity().startActivityForResult(
                        new Intent(MediaStore.ACTION_PICK_IMAGES).setType("image/*"), PICK_PHOTO);
                    return true;
                } catch (ActivityNotFoundException unavailable) {
                    // Devices without a photo picker can use the document picker.
                }
            }
            Intent open = new Intent(Intent.ACTION_OPEN_DOCUMENT)
                .addCategory(Intent.CATEGORY_OPENABLE).setType("image/*");
            getActivity().startActivityForResult(open, PICK_PHOTO);
        } catch (ActivityNotFoundException | SecurityException error) {
            messageSend(new String[]{"chromatika-error"});
        }
        return true;
    }

    @Override public void onActivityResult(int requestCode, int resultCode, Intent intent) {
        if (requestCode == SAVE_PHOTO && export != null) {
            if (resultCode == Activity.RESULT_OK && intent != null && intent.getData() != null)
                render(intent.getData());
            else finishExport("chromatika-cancel");
            return;
        }
        if (requestCode != PICK_PHOTO) return;
        if (resultCode != Activity.RESULT_OK || intent == null || intent.getData() == null) {
            messageSend(new String[]{"chromatika-cancel"});
            return;
        }
        waiting = intent.getData();
        openWaiting();
    }

    private void finishExport(String result) {
        export = null;
        messageSend(new String[]{result});
        openWaiting();
    }

    private void render(Uri destination) {
        PhotoExport job = export;
        new Thread(() -> {
            try {
                Intent chooser = job.render(destination);
                getActivity().runOnUiThread(() -> {
                    try {
                        if (chooser != null) getActivity().startActivity(chooser);
                        finishExport(chooser == null ? "chromatika-saved" : "chromatika-cancel");
                    } catch (ActivityNotFoundException | SecurityException error) {
                        finishExport("chromatika-export-error");
                    }
                });
            } catch (IOException | RuntimeException | OutOfMemoryError error) {
                logWarning(getName(), "Export failed: " + error.getClass().getSimpleName());
                getActivity().runOnUiThread(() -> finishExport("chromatika-export-error"));
            }
        }, "Chromatika export").start();
    }

    private void load(Uri uri) {
        new Thread(() -> {
            Bitmap photo = null;
            try {
                photo = decode(getActivity(), uri, true);
                int w = photo.getWidth(), h = photo.getHeight();
                int[] row = new int[w];
                byte[] pixels = new byte[w * h * 4];
                int offset = 0;
                // Castle images store straight RGBA, starting with the bottom scanline.
                for (int y = h - 1; y >= 0; --y) {
                    photo.getPixels(row, 0, w, 0, y, w, 1);
                    for (int c : row) {
                        pixels[offset++] = (byte)(c >>> 16);
                        pixels[offset++] = (byte)(c >>> 8);
                        pixels[offset++] = (byte)c;
                        pixels[offset++] = (byte)(c >>> 24);
                    }
                }
                getActivity().runOnUiThread(() -> {
                    current = uri;
                    messageSend(new String[]{"chromatika-photo", Integer.toString(w),
                        Integer.toString(h)}, pixels);
                });
            } catch (IOException | RuntimeException | OutOfMemoryError error) {
                logWarning(getName(), "Photo decode failed: " + error.getClass().getSimpleName());
                messageSendFromThread(new String[]{"chromatika-error"});
            } finally {
                if (photo != null) photo.recycle();
                getActivity().runOnUiThread(() -> {
                    loading = false;
                    openWaiting();
                });
            }
        }, "Chromatika image decoder").start();
    }

    static Bitmap decode(Context context, Uri uri, boolean preview) throws IOException {
        if (uri == null) {
            BitmapFactory.Options options = new BitmapFactory.Options();
            options.inMutable = true;
            try (InputStream input = context.getAssets().open("plant.jpg")) {
                Bitmap image = BitmapFactory.decodeStream(input, null, options);
                if (image == null) throw new IOException("Missing sample photo");
                return image;
            }
        }
        ContentResolver resolver = context.getContentResolver();
        if (Build.VERSION.SDK_INT < 28) return decodeLegacy(resolver, uri, preview);
        return ImageDecoder.decodeBitmap(ImageDecoder.createSource(resolver, uri),
            (decoder, info, source) -> {
                int w = info.getSize().getWidth(), h = info.getSize().getHeight();
                float scale = (float)MAX_SIDE / Math.max(w, h);
                if (preview && scale < 1) decoder.setTargetSize(Math.max(1, Math.round(w * scale)),
                                                      Math.max(1, Math.round(h * scale)));
                decoder.setAllocator(ImageDecoder.ALLOCATOR_SOFTWARE);
                decoder.setMutableRequired(!preview);
                decoder.setTargetColorSpace(ColorSpace.get(ColorSpace.Named.SRGB));
            });
    }

    private static Bitmap decodeLegacy(ContentResolver resolver, Uri uri, boolean preview) throws IOException {
        BitmapFactory.Options options = new BitmapFactory.Options();
        options.inJustDecodeBounds = true;
        try (InputStream input = resolver.openInputStream(uri)) {
            BitmapFactory.decodeStream(input, null, options);
        }
        if (options.outWidth < 1 || options.outHeight < 1) throw new IOException("Invalid image");
        options.inJustDecodeBounds = false;
        options.inMutable = !preview;
        options.inSampleSize = 1;
        while (preview && Math.max(options.outWidth, options.outHeight) > (long)MAX_SIDE * options.inSampleSize)
            options.inSampleSize *= 2;
        int orientation = 1;
        if (Build.VERSION.SDK_INT >= 24) {
            try (InputStream input = resolver.openInputStream(uri)) {
                orientation = new ExifInterface(input).getAttributeInt(ExifInterface.TAG_ORIENTATION, 1);
            } catch (IOException ignored) {
                // Some formats supported by BitmapFactory have no readable EXIF.
            }
        }
        Bitmap image;
        try (InputStream input = resolver.openInputStream(uri)) {
            image = BitmapFactory.decodeStream(input, null, options);
        }
        if (image == null) throw new IOException("Invalid image");
        Matrix transform = new Matrix();
        switch (orientation) {
            case 2: transform.setScale(-1, 1); break;
            case 3: transform.setRotate(180); break;
            case 4: transform.setScale(1, -1); break;
            case 5: transform.setRotate(90); transform.postScale(-1, 1); break;
            case 6: transform.setRotate(90); break;
            case 7: transform.setRotate(270); transform.postScale(-1, 1); break;
            case 8: transform.setRotate(270); break;
            default: return image;
        }
        Bitmap result = Bitmap.createBitmap(image, 0, 0, image.getWidth(), image.getHeight(), transform, true);
        if (result != image) image.recycle();
        return result;
    }
}
