package de.z0rdak.yawp.data.region;


import com.google.gson.Gson;
import com.google.gson.GsonBuilder;
import com.google.gson.JsonElement;
import com.google.gson.JsonParser;
import com.mojang.serialization.Codec;
import com.mojang.serialization.JsonOps;
import com.mojang.serialization.codecs.RecordCodecBuilder;
import de.z0rdak.yawp.data.JsonSavedData;
import net.minecraft.resources.Identifier;
import net.minecraft.server.level.ServerLevel;

import java.io.IOException;
import java.io.Reader;
import java.io.Writer;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

public class LevelListData extends JsonSavedData {

    public static final String DIMENSIONS_FILE_NAME = "dimensions.json";

    private static final Gson GSON = new GsonBuilder()
            .setPrettyPrinting()
            .create();

    public static Codec<LevelListData> LEVEL_LIST_CODEC = RecordCodecBuilder.create(
            instance -> instance.group(
                    Codec.list(Identifier.CODEC).optionalFieldOf("levels", new ArrayList<>())
                            .forGetter(LevelListData::getLevels)
            ).apply(instance, LevelListData::new));

    private final Set<Identifier> dimensions;

    public LevelListData(List<Identifier> dims){
        this.dimensions = new HashSet<>(dims);
    }

    public LevelListData(){
        this.dimensions = new HashSet<>();
    }

    public boolean doesTrack(Identifier rl) {
        return this.hasDimEntry(rl);
    }

    public boolean doesTrack(ServerLevel level) {
        return this.doesTrack(level.dimension().identifier());
    }

    public List<Identifier> getLevels() {
        return new ArrayList<>(this.dimensions);
    }

    public void addTrackingFor(Identifier id) {
        if (this.dimensions.add(id)) {
            this.setDirty();
        }
    }

    public void removeTrackingFor(Identifier id) {
        if (this.dimensions.remove(id)) {
            this.setDirty();
        }
    }

    private boolean hasDimEntry(Identifier rl) {
        return this.dimensions.contains(rl);
    }

    public void save(Path path) throws IOException {
        JsonElement json = LEVEL_LIST_CODEC
                .encodeStart(JsonOps.INSTANCE, this)
                .getOrThrow();
        Files.createDirectories(path.getParent());
        Path tempPath = path.resolveSibling(path.getFileName() + ".tmp");
        try (Writer writer = Files.newBufferedWriter(tempPath)) {
            GSON.toJson(json, writer);
        }

        try {
            Files.move(tempPath, path, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
        } catch (AtomicMoveNotSupportedException exception) {
            Files.move(tempPath, path, StandardCopyOption.REPLACE_EXISTING);
        }

        this.setDirty(false);
    }

    public static LevelListData load(Path path) throws IOException {
        if (!Files.exists(path)) {
            return new LevelListData();
        }
        try (Reader reader = Files.newBufferedReader(path)) {
            JsonElement json = JsonParser.parseReader(reader);
            return LEVEL_LIST_CODEC
                    .parse(JsonOps.INSTANCE, json)
                    .getOrThrow();
        }
    }
}

