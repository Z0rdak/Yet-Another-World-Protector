package de.z0rdak.yawp.data;

import java.io.IOException;
import java.nio.file.Path;

public abstract class JsonSavedData {

    private boolean dirty;

    public final void setDirty() {
        this.dirty = true;
    }

    public final void setDirty(boolean value) {
        this.dirty = value;
    }

    public final boolean isDirty() {
        return this.dirty;
    }

    public final void saveIfDirty(Path path) throws IOException {
        if (!this.dirty) {
            return;
        }

        save(path);
        this.dirty = false;
    }

    public abstract void save(Path path) throws IOException;
}