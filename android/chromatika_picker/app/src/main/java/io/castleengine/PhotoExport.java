package io.castleengine;

import android.content.ClipData;
import android.content.ContentResolver;
import android.content.ContentValues;
import android.content.Context;
import android.content.Intent;
import android.database.Cursor;
import android.graphics.Bitmap;
import android.graphics.BitmapFactory;
import android.graphics.Matrix;
import android.net.Uri;
import android.provider.MediaStore;
import androidx.core.content.FileProvider;
import androidx.exifinterface.media.ExifInterface;
import java.io.File;
import java.io.FileInputStream;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.text.ParsePosition;
import java.text.SimpleDateFormat;
import java.util.Date;
import java.util.Locale;
import java.util.TimeZone;

final class PhotoExport {
    private static final String EXIF_DATE_FORMAT = "yyyy:MM:dd HH:mm:ss";

    private final Context context;
    private final Uri source;
    private final String profile;
    private final int turns;
    final boolean share;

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

    static String mimeType(File file) {
        return file.getName().endsWith(".png") ? "image/png" : "image/jpeg";
    }

    private long indexedCaptureDate(ContentResolver resolver) {
        try (Cursor dates = resolver.query(source,
                new String[]{MediaStore.Images.Media.DATE_TAKEN}, null, null, null)) {
            if (dates != null && dates.moveToFirst()) return dates.getLong(0);
        } catch (RuntimeException ignored) {
            // Some document and photo picker providers do not expose this column.
        }
        return 0;
    }

    private String captureOffset(String date, ContentResolver resolver) {
        SimpleDateFormat format = new SimpleDateFormat(EXIF_DATE_FORMAT, Locale.ROOT);
        format.setTimeZone(TimeZone.getTimeZone("UTC"));
        Date wallTime = format.parse(date, new ParsePosition(0));
        if (wallTime == null) return null;
        long indexed = indexedCaptureDate(resolver);
        long minutes = Math.round((wallTime.getTime() - (double)indexed) / 60000);
        if (indexed <= 0 || Math.abs(minutes) > 14 * 60) {
            // MediaStore cannot reliably index an old EXIF date without an offset.
            TimeZone zone = TimeZone.getDefault();
            format.setTimeZone(zone);
            Date localTime = format.parse(date, new ParsePosition(0));
            if (localTime == null) return null;
            minutes = zone.getOffset(localTime.getTime()) / 60000;
        }
        long absolute = Math.abs(minutes);
        return String.format(Locale.ROOT, "%s%02d:%02d", minutes < 0 ? "-" : "+",
            absolute / 60, absolute % 60);
    }

    private void writeCaptureDate(File file) throws IOException {
        if (source == null) return;
        ContentResolver resolver = context.getContentResolver();
        ExifInterface input = null;
        try (InputStream stream = resolver.openInputStream(source)) {
            if (stream != null) input = new ExifInterface(stream);
        } catch (IOException | RuntimeException ignored) {
            // An image can decode even when its metadata is missing or unreadable.
        }
        String date = input == null ? null : input.getAttribute(ExifInterface.TAG_DATETIME_ORIGINAL);
        String offset, subseconds;
        if (date != null && date.matches("[0-9]{4}:[0-9]{2}:[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}")
                && !date.startsWith("0000:00:00")) {
            offset = input.getAttribute(ExifInterface.TAG_OFFSET_TIME_ORIGINAL);
            if (offset == null || !offset.matches("[+-][0-9]{2}:[0-9]{2}"))
                offset = captureOffset(date, resolver);
            subseconds = input.getAttribute(ExifInterface.TAG_SUBSEC_TIME_ORIGINAL);
            if (subseconds != null && !subseconds.matches("[0-9]+")) subseconds = null;
        } else {
            long indexed = indexedCaptureDate(resolver);
            if (indexed <= 0) return;
            SimpleDateFormat format = new SimpleDateFormat(EXIF_DATE_FORMAT + ".SSS", Locale.ROOT);
            format.setTimeZone(TimeZone.getTimeZone("UTC"));
            String[] parts = format.format(new Date(indexed)).split("\\.", 2);
            date = parts[0];
            subseconds = parts[1];
            offset = "+00:00";
        }
        // The output's pixels already have the correct orientation. Copy only capture time.
        ExifInterface output = new ExifInterface(file);
        output.setAttribute(ExifInterface.TAG_DATETIME_ORIGINAL, date);
        output.setAttribute(ExifInterface.TAG_OFFSET_TIME_ORIGINAL, offset);
        output.setAttribute(ExifInterface.TAG_SUBSEC_TIME_ORIGINAL, subseconds);
        output.saveAttributes();
    }

    private static void copy(File photo, OutputStream output) throws IOException {
        try (OutputStream out = output) {
            if (out == null) throw new IOException("Cannot open photo destination");
            try (InputStream input = new FileInputStream(photo)) {
                byte[] buffer = new byte[65536];
                int count;
                while ((count = input.read(buffer)) != -1) out.write(buffer, 0, count);
            }
        }
    }

    void save(File photo, Uri destination) throws IOException {
        ContentResolver resolver = context.getContentResolver();
        if (destination != null) {
            copy(photo, resolver.openOutputStream(destination, "wt"));
            return;
        }
        ContentValues values = new ContentValues();
        values.put(MediaStore.Images.Media.DISPLAY_NAME, photo.getName());
        values.put(MediaStore.Images.Media.MIME_TYPE, mimeType(photo));
        values.put(MediaStore.Images.Media.RELATIVE_PATH, "Pictures/Chromatika");
        values.put(MediaStore.Images.Media.IS_PENDING, 1);
        Uri item = resolver.insert(MediaStore.Images.Media.EXTERNAL_CONTENT_URI, values);
        if (item == null) throw new IOException("Cannot create photo");
        boolean complete = false;
        try {
            copy(photo, resolver.openOutputStream(item, "w"));
            values.clear();
            values.put(MediaStore.Images.Media.IS_PENDING, 0);
            if (resolver.update(item, values, null, null) != 1)
                throw new IOException("Cannot publish photo");
            complete = true;
        } finally {
            if (!complete) resolver.delete(item, null, null);
        }
    }

    Intent share(File file) {
        Uri uri = FileProvider.getUriForFile(context, context.getPackageName() + ".photos", file);
        Intent send = new Intent(Intent.ACTION_SEND).setType(mimeType(file))
            .putExtra(Intent.EXTRA_STREAM, uri).addFlags(Intent.FLAG_GRANT_READ_URI_PERMISSION);
        send.setClipData(ClipData.newRawUri(file.getName(), uri));
        return Intent.createChooser(send, null);
    }

    File prepare() throws IOException {
        File dir = new File(context.getCacheDir(), "shared-photos");
        if (!dir.isDirectory() && !dir.mkdirs()) throw new IOException("Cannot create photo cache");
        File[] previous = dir.listFiles();
        long cutoff = System.currentTimeMillis() - 86400000L;
        if (previous != null) {
            for (File file : previous) if (file.lastModified() < cutoff) file.delete();
        }
        Bitmap image = ServiceChromatikaPicker.decode(context, source, false);
        File file = null;
        boolean complete = false;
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
            boolean alpha = image.hasAlpha();
            file = new File(dir, "Chromatika-" + System.currentTimeMillis() + (alpha ? ".png" : ".jpg"));
            Bitmap.CompressFormat format = alpha ? Bitmap.CompressFormat.PNG : Bitmap.CompressFormat.JPEG;
            try (OutputStream out = new FileOutputStream(file)) {
                if (!image.compress(format, 96, out)) throw new IOException("Photo write failed");
            }
            writeCaptureDate(file);
            complete = true;
            return file;
        } finally {
            image.recycle();
            if (!complete && file != null) file.delete();
        }
    }
}
