package io.castleengine;

import android.content.ClipData;
import android.content.ContentResolver;
import android.content.ContentValues;
import android.content.Context;
import android.content.Intent;
import android.graphics.Bitmap;
import android.graphics.BitmapFactory;
import android.graphics.Matrix;
import android.net.Uri;
import android.os.Build;
import android.provider.MediaStore;
import androidx.core.content.FileProvider;
import java.io.File;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;

final class PhotoExport {
    private final Context context;
    private final Uri source;
    private final String profile;
    private final int turns;
    final boolean share;
    final String name = "Chromatika-" + System.currentTimeMillis() + ".jpg";

    PhotoExport(Context context, Uri source, String profile, int turns, boolean share) {
        this.context = context;
        this.source = source;
        this.profile = profile;
        this.turns = turns;
        this.share = share;
    }

    private static int mix(int a, int b, int t) {
        return (a * (255 - t) + b * t + 127) / 255;
    }

    // Match HaldClut's rounding at each interpolation step, in Android ARGB order.
    private static int lerp(int a, int b, int t) {
        return (mix((a >> 16) & 255, (b >> 16) & 255, t) << 16)
             | (mix((a >> 8) & 255, (b >> 8) & 255, t) << 8)
             | mix(a & 255, b & 255, t);
    }

    static int map(int pixel, int[] cube) {
        int r = ((pixel >> 16) & 255) * 63;
        int g = ((pixel >> 8) & 255) * 63;
        int b = (pixel & 255) * 63;
        int p = r / 255 + 64 * (g / 255) + 4096 * (b / 255);
        int dx = r == 63 * 255 ? 0 : 1;
        int dy = g == 63 * 255 ? 0 : 64;
        int dz = b == 63 * 255 ? 0 : 4096;
        r %= 255;
        g %= 255;
        int low = lerp(lerp(cube[p], cube[p + dx], r),
                       lerp(cube[p + dy], cube[p + dy + dx], r), g);
        p += dz;
        int high = lerp(lerp(cube[p], cube[p + dx], r),
                        lerp(cube[p + dy], cube[p + dy + dx], r), g);
        return (pixel & 0xff000000) | lerp(low, high, b % 255);
    }

    private void apply(Bitmap photo) throws IOException {
        int[] cube = new int[512 * 512];
        try (InputStream input = context.getAssets().open(profile + ".png")) {
            Bitmap lut = BitmapFactory.decodeStream(input);
            if (lut == null || lut.getWidth() != 512 || lut.getHeight() != 512)
                throw new IOException("Invalid Hald profile");
            lut.getPixels(cube, 0, 512, 0, 0, 512, 512);
            lut.recycle();
        }
        int w = photo.getWidth();
        int[] row = new int[w];
        for (int y = 0; y < photo.getHeight(); y++) {
            photo.getPixels(row, 0, w, 0, y, w, 1);
            for (int x = 0; x < w; x++) row[x] = map(row[x], cube);
            photo.setPixels(row, 0, w, 0, y, w, 1);
        }
    }

    private static void write(Bitmap photo, OutputStream output) throws IOException {
        try (OutputStream out = output) {
            if (out == null || !photo.compress(Bitmap.CompressFormat.JPEG, 96, out))
                throw new IOException("JPEG write failed");
        }
    }

    private void save(Bitmap photo, Uri destination) throws IOException {
        ContentResolver resolver = context.getContentResolver();
        if (destination != null) {
            write(photo, resolver.openOutputStream(destination, "w"));
            return;
        }
        if (Build.VERSION.SDK_INT < 29) throw new IOException("Missing destination");
        ContentValues values = new ContentValues();
        values.put(MediaStore.Images.Media.DISPLAY_NAME, name);
        values.put(MediaStore.Images.Media.MIME_TYPE, "image/jpeg");
        values.put(MediaStore.Images.Media.RELATIVE_PATH, "Pictures/Chromatika");
        values.put(MediaStore.Images.Media.IS_PENDING, 1);
        Uri item = resolver.insert(MediaStore.Images.Media.EXTERNAL_CONTENT_URI, values);
        if (item == null) throw new IOException("Cannot create photo");
        boolean complete = false;
        try {
            write(photo, resolver.openOutputStream(item, "w"));
            values.clear();
            values.put(MediaStore.Images.Media.IS_PENDING, 0);
            if (resolver.update(item, values, null, null) != 1)
                throw new IOException("Cannot publish photo");
            complete = true;
        } finally {
            if (!complete) resolver.delete(item, null, null);
        }
    }

    private Intent share(Bitmap photo) throws IOException {
        File dir = new File(context.getCacheDir(), "shared-photos");
        if (!dir.isDirectory() && !dir.mkdirs()) throw new IOException("Cannot create share cache");
        File[] previous = dir.listFiles();
        long cutoff = System.currentTimeMillis() - 86400000L;
        if (previous != null) {
            for (File file : previous) if (file.lastModified() < cutoff) file.delete();
        }
        File file = new File(dir, name);
        write(photo, new FileOutputStream(file));
        Uri uri = FileProvider.getUriForFile(context, context.getPackageName() + ".photos", file);
        Intent send = new Intent(Intent.ACTION_SEND).setType("image/jpeg")
            .putExtra(Intent.EXTRA_STREAM, uri).addFlags(Intent.FLAG_GRANT_READ_URI_PERMISSION);
        send.setClipData(ClipData.newRawUri(name, uri));
        return Intent.createChooser(send, null);
    }

    Intent render(Uri destination) throws IOException {
        Bitmap image = ServiceChromatikaPicker.decode(context, source, false);
        try {
            if (!profile.equals("original")) apply(image);
            if (turns != 0) {
                Matrix matrix = new Matrix();
                matrix.setRotate(turns * 90);
                Bitmap rotated = Bitmap.createBitmap(image, 0, 0, image.getWidth(),
                    image.getHeight(), matrix, false);
                if (image != rotated) image.recycle();
                image = rotated;
            }
            if (share) return share(image);
            save(image, destination);
            return null;
        } finally {
            image.recycle();
        }
    }
}
