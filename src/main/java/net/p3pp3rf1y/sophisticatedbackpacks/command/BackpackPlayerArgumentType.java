package net.p3pp3rf1y.sophisticatedbackpacks.command;

import com.mojang.brigadier.StringReader;
import com.mojang.brigadier.arguments.ArgumentType;
import com.mojang.brigadier.context.CommandContext;
import com.mojang.brigadier.exceptions.CommandSyntaxException;
import com.mojang.brigadier.suggestion.Suggestions;
import com.mojang.brigadier.suggestion.SuggestionsBuilder;
import net.minecraft.commands.CommandSourceStack;
import net.minecraft.commands.arguments.SerializableArgument;
import net.minecraft.commands.suggestions.SuggestionContext;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackAccessLogger;

import java.util.Collection;
import java.util.Collections;
import java.util.Comparator;
import java.util.concurrent.CompletableFuture;

public class BackpackPlayerArgumentType implements SerializableArgument.ContextFree<String> {
	private static final BackpackPlayerArgumentType INSTANCE = new BackpackPlayerArgumentType();
	static final SerializableArgument.Type<BackpackPlayerArgumentType> TYPE = SerializableArgument.singletonType(INSTANCE);

	@Override
	public SerializableArgument.Type<BackpackPlayerArgumentType> type() {
		return TYPE;
	}

	@Override
	public String parse(StringReader reader) throws CommandSyntaxException {
		return reader.readString();
	}

	@Override
	public CompletableFuture<Suggestions> listSuggestions(CommandContext<? extends SuggestionContext> context, SuggestionsBuilder builder) {
		if (context.getSource() instanceof CommandSourceStack) {
			return SuggestionContext.suggest(BackpackAccessLogger.getPlayerNames().stream().sorted(Comparator.naturalOrder()).toList(), builder);
		}
		return context.getSource().customSuggestion(context);
	}

	public static ArgumentType<String> playerName() {
		return INSTANCE.toBrigadier();
	}

	@Override
	public Collection<String> getExamples() {
		return Collections.singleton("Player");
	}
}
