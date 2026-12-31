package de.z0rdak.yawp.chat.commands.builder;

import de.z0rdak.yawp.api.commands.CommandConstants;
import de.z0rdak.yawp.util.Constants;

import java.util.Arrays;

public final class CommandBuilder {

    public static final String ROOT = "/" + Constants.MOD_ID;

    private CommandBuilder() {}

    public static String root(String... tokens) {
        return ROOT + " " + String.join(" ", tokens);
    }

    public static String join(String... tokens) {
        return String.join(" ", tokens);
    }

    public static String join(CommandConstants... tokens) {
        return String.join(" ", Arrays.toString(tokens));
    }

}