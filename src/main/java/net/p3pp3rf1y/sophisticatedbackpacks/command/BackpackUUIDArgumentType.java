package net.p3pp3rf1y.sophisticatedbackpacks.command;

import com.mojang.brigadier.StringReader;
import com.mojang.brigadier.arguments.ArgumentType;
import com.mojang.brigadier.context.CommandContext;
import com.mojang.brigadier.exceptions.CommandSyntaxException;
import com.mojang.brigadier.suggestion.Suggestions;
import com.mojang.brigadier.suggestion.SuggestionsBuilder;
import net.minecraft.commands.CommandSourceStack;
import net.minecraft.commands.arguments.SerializableArgument;
import net.minecraft.commands.arguments.UuidArgument;
import net.minecraft.commands.suggestions.SuggestionContext;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackAccessLogger;

import java.util.Collection;
import java.util.UUID;
import java.util.concurrent.CompletableFuture;

public class BackpackUUIDArgumentType implements SerializableArgument.ContextFree<UUID> {
	private static final BackpackUUIDArgumentType INSTANCE = new BackpackUUIDArgumentType();
	static final SerializableArgument.Type<BackpackUUIDArgumentType> TYPE = SerializableArgument.singletonType(INSTANCE);

	@Override
	public SerializableArgument.Type<BackpackUUIDArgumentType> type() {
		return TYPE;
	}

	@Override
	public UUID parse(StringReader reader) throws CommandSyntaxException {
		return UuidArgument.INSTANCE.parse(reader);
	}

	@Override
	public Collection<String> getExamples() {
		return UuidArgument.INSTANCE.getExamples();
	}

	@Override
	public CompletableFuture<Suggestions> listSuggestions(CommandContext<? extends SuggestionContext> context, SuggestionsBuilder builder) {
		if (context.getSource() instanceof CommandSourceStack) {
			return SuggestionContext.suggest(BackpackAccessLogger.getBackpackUuids().stream().map(UUID::toString).toList(), builder);
		}
		return context.getSource().customSuggestion(context);
	}

	public static ArgumentType<UUID> backpackUuid() {
		return INSTANCE.toBrigadier();
	}
}
