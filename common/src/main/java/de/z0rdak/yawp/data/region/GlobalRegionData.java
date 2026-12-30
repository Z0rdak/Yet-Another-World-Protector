package de.z0rdak.yawp.data.region;

import com.google.gson.Gson;
import com.google.gson.GsonBuilder;
import com.google.gson.JsonElement;
import com.google.gson.JsonParser;
import com.mojang.serialization.Codec;
import com.mojang.serialization.JsonOps;
import com.mojang.serialization.codecs.RecordCodecBuilder;
import de.z0rdak.yawp.core.region.GlobalRegion;
import de.z0rdak.yawp.data.JsonDataStorage;
import de.z0rdak.yawp.data.JsonSavedData;
import net.minecraft.resources.Identifier;

import java.io.IOException;
import java.io.Reader;
import java.io.Writer;
import java.nio.file.Files;
import java.nio.file.Path;

public class GlobalRegionData extends JsonSavedData {

    public static final String GLOBAL_REGION_FILE_NAME = "global.json";

    private static final Gson GSON = new GsonBuilder()
            .setPrettyPrinting()
            .create();

    public static final Codec<GlobalRegionData> CODEC = RecordCodecBuilder.create(
            instance -> instance.group(
                    Identifier.CODEC.fieldOf("id")
                            .forGetter(r -> GlobalRegion.GLOBAL),
                    GlobalRegion.CODEC.optionalFieldOf("global", new GlobalRegion())
                            .forGetter(GlobalRegionData::getGlobal))
                    .apply(instance, GlobalRegionData::new));

    private final Identifier id;
    private GlobalRegion globalRegion;

    public GlobalRegionData(){
       this.id = GlobalRegion.GLOBAL;
       this.globalRegion = new GlobalRegion();
    }

    public GlobalRegionData(Identifier id, GlobalRegion globalRegion) {
        this.globalRegion = globalRegion;
        this.id = id;
    }

    public GlobalRegion getGlobal() {
        return globalRegion;
    }

    public Identifier getId() {
        return id;
    }


    public void reset() {
        this.globalRegion = new GlobalRegion();
        setDirty();
    }

    public void save(Path path) throws IOException {
        JsonDataStorage.save(path, CODEC, this);
    }

    public static GlobalRegionData load(Path path) throws IOException {
        if (!Files.exists(path)) {
            return new GlobalRegionData();
        }
        return JsonDataStorage.load(path, CODEC);
    }
}

