package de.z0rdak.yawp.data;

import com.google.gson.Gson;
import com.google.gson.GsonBuilder;
import com.google.gson.JsonElement;
import com.google.gson.JsonParser;
import com.mojang.serialization.Codec;
import com.mojang.serialization.JsonOps;
import net.minecraft.resources.Identifier;

import java.io.IOException;
import java.io.Reader;
import java.io.Writer;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;

public final class JsonDataStorage {

    private static final Gson GSON = new GsonBuilder()
            .setPrettyPrinting()
            .create();

    private final Path directory;

    public JsonDataStorage(Path directory) {
        this.directory = directory;
    }

    private Path getPath(Identifier id) {
        String filename = id.toString().replace(Identifier.NAMESPACE_SEPARATOR, '_') + ".json";
        return directory.resolve(filename);
    }

    public static <T extends JsonSavedData> void save(Path path, Codec<T> codec, T data) throws IOException {
        try {
            JsonElement json = codec.encodeStart(JsonOps.INSTANCE, data)
                    .getOrThrow();
            Path parent = path.getParent();
            if (parent != null) {
                Files.createDirectories(parent);
            }
            Path tempPath = path.resolveSibling(path.getFileName() + ".tmp");
            try (Writer writer = Files.newBufferedWriter(tempPath)) {
                GSON.toJson(json, writer);
            }
            try {
                Files.move(tempPath, path, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
            } catch (AtomicMoveNotSupportedException exception) {
                Files.move(tempPath, path, StandardCopyOption.REPLACE_EXISTING);
            }
            data.setDirty(false);
        } catch (RuntimeException exception) {
            throw new IOException("Failed to encode JSON data: " + path, exception);
        }
    }

    public static <T> T load(Path path, Codec<T> codec) throws IOException {
        try (Reader reader = Files.newBufferedReader(path)) {
            JsonElement json = JsonParser.parseReader(reader);
            return codec.parse(JsonOps.INSTANCE, json)
                    .getOrThrow();
        }
    }
}