package net.p3pp3rf1y.sophisticatedbackpacks.command;

import com.mojang.brigadier.StringReader;
import com.mojang.brigadier.arguments.ArgumentType;
import com.mojang.brigadier.context.CommandContext;
import com.mojang.brigadier.exceptions.CommandSyntaxException;
import com.mojang.brigadier.exceptions.DynamicCommandExceptionType;
import com.mojang.brigadier.suggestion.Suggestions;
import com.mojang.brigadier.suggestion.SuggestionsBuilder;
import com.mojang.serialization.Codec;
import net.minecraft.commands.CommandSourceStack;
import net.minecraft.commands.arguments.SerializableArgument;
import net.minecraft.commands.suggestions.SuggestionContext;
import net.minecraft.network.codec.ByteBufCodecs;
import net.minecraft.resources.Identifier;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackTemplates;

import java.util.Collection;
import java.util.Collections;
import java.util.Comparator;
import java.util.concurrent.CompletableFuture;
import java.util.regex.Matcher;

public class BackpackTemplateArgumentType implements SerializableArgument.ContextFree<Identifier> {
	static final SerializableArgument.Type<BackpackTemplateArgumentType> TYPE = new SerializableArgument.Type<>(
			Codec.BOOL.fieldOf("include_datapack_templates").xmap(BackpackTemplateArgumentType::new, argument -> argument.includeDatapackTemplates),
			ByteBufCodecs.BOOL.map(BackpackTemplateArgumentType::new, argument -> argument.includeDatapackTemplates));
	private static final DynamicCommandExceptionType ERROR_INVALID = new DynamicCommandExceptionType(BackpackTemplates.INVALID_CHARACTER::apply);

	private final boolean includeDatapackTemplates;

	public BackpackTemplateArgumentType(boolean includeDatapackTemplates) {
		this.includeDatapackTemplates = includeDatapackTemplates;
	}

	@Override
	public SerializableArgument.Type<BackpackTemplateArgumentType> type() {
		return TYPE;
	}

	@Override
	public Identifier parse(StringReader reader) throws CommandSyntaxException {
		Identifier templateName = Identifier.read(reader);

		Matcher matcher = BackpackTemplates.EXPORT_TEMPLATE_NAMESPACE_PATTERN.matcher(templateName.getNamespace());
		if (!matcher.matches()) {
			throw ERROR_INVALID.createWithContext(reader, BackpackTemplates.findNonMatchingCharacters(matcher, templateName.getNamespace()));
		}

		matcher = BackpackTemplates.EXPORT_TEMPLATE_PATH_PATTERN.matcher(templateName.getPath());
		if (!matcher.matches()) {
			throw ERROR_INVALID.createWithContext(reader, BackpackTemplates.findNonMatchingCharacters(matcher, templateName.getPath()));
		}

		return templateName;
	}

	public static Identifier getId(CommandContext<CommandSourceStack> context, String name) {
		return context.getArgument(name, Identifier.class);
	}

	@Override
	public CompletableFuture<Suggestions> listSuggestions(CommandContext<? extends SuggestionContext> context, SuggestionsBuilder builder) {
		if (context.getSource() instanceof CommandSourceStack) {
			return SuggestionContext.suggest(
					BackpackTemplates.getTemplateNames(includeDatapackTemplates).stream().map(Identifier::toString).sorted(Comparator.naturalOrder()).toList(),
					builder);
		}
		return context.getSource().customSuggestion(context);
	}

	public static ArgumentType<Identifier> templateName() {
		return templateName(true);
	}

	public static ArgumentType<Identifier> templateName(boolean includeDatapackTemplates) {
		return new BackpackTemplateArgumentType(includeDatapackTemplates).toBrigadier();
	}

	@Override
	public Collection<String> getExamples() {
		return Collections.singleton("Template");
	}
}
