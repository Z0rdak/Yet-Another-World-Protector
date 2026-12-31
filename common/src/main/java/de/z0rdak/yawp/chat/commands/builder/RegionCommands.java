package de.z0rdak.yawp.chat.commands.builder;

import de.z0rdak.yawp.core.region.IProtectedRegion;

import static de.z0rdak.yawp.api.commands.CommandConstants.ADD;
import static de.z0rdak.yawp.api.commands.CommandConstants.REGION;
import static de.z0rdak.yawp.api.commands.CommandConstants.*;

public final class RegionCommands {

    private RegionCommands() {}

    public static String base(IProtectedRegion region) {
        return CommandBuilder.root(REGION.toString(), region.getId().toString());
    }

    public static String info(IProtectedRegion region) {
        return CommandBuilder.join(
                base(region),
                INFO.toString()
        );
    }






    public static String state(IProtectedRegion region) {
        return CommandBuilder.join(base(region), STATE.toString());
    }

    public static String toggleState(IProtectedRegion region) {
        return CommandBuilder.join(state(region), ENABLE.toString());
    }

    public static String toggleAlert(IProtectedRegion region) {
        return CommandBuilder.join(state(region), ALERT.toString());
    }

    public static String listFlags(IProtectedRegion region) {
        return CommandBuilder.join(
                base(region),
                LIST.toString(),
                FLAG.toString()
        );
    }

    public static String addFlag(IProtectedRegion region) {
        return CommandBuilder.join(base(region), ADD.toString(), FLAG.toString(), "");
    }

    public static String remove(IProtectedRegion region) {
        return CommandBuilder.join(base(region), REMOVE.toString());
    }
}