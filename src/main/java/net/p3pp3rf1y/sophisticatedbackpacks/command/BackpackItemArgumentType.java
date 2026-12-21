package net.p3pp3rf1y.sophisticatedbackpacks.command;

import com.mojang.brigadier.StringReader;
import com.mojang.brigadier.arguments.ArgumentType;
import com.mojang.brigadier.context.CommandContext;
import com.mojang.brigadier.exceptions.CommandSyntaxException;
import com.mojang.brigadier.suggestion.Suggestions;
import com.mojang.brigadier.suggestion.SuggestionsBuilder;
import net.minecraft.commands.ParseContext;
import net.minecraft.commands.arguments.SerializableArgument;
import net.minecraft.commands.arguments.item.ItemInput;
import net.minecraft.commands.arguments.item.ItemParser;
import net.minecraft.commands.suggestions.SuggestionContext;
import net.minecraft.core.Holder;
import net.minecraft.core.HolderGetter;
import net.minecraft.core.HolderSet;
import net.minecraft.core.Registry;
import net.minecraft.core.registries.Registries;
import net.minecraft.resources.ResourceKey;
import net.minecraft.tags.TagKey;
import net.minecraft.world.item.Item;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;

import java.util.Arrays;
import java.util.Collection;
import java.util.Optional;
import java.util.concurrent.CompletableFuture;
import java.util.function.Predicate;

public class BackpackItemArgumentType implements SerializableArgument<ItemInput> {
	private static final BackpackItemArgumentType INSTANCE = new BackpackItemArgumentType();
	static final SerializableArgument.Type<BackpackItemArgumentType> TYPE = SerializableArgument.singletonType(INSTANCE);
	private static final Collection<String> EXAMPLES = Arrays.asList("backpack", "sophisticatedbackpacks:backpack", "sophisticatedbackpacks:backpack{foo=bar}");

	static ItemParser itemParser(ParseContext context, Predicate<Item> filter) {
		HolderGetter.Provider provider = context.holderGetters();
		return new ItemParser(new HolderGetter.Provider() {
			@Override
			public <T> Optional<? extends HolderGetter<T>> lookup(ResourceKey<? extends Registry<? extends T>> resourceKey) {
				Optional<? extends HolderGetter<T>> lookup = provider.lookup(resourceKey);
				if (!Registries.ITEM.equals(resourceKey)) {
					return lookup;
				}
				return lookup.map(items -> new HolderGetter<T>() {
					@Override
					public Optional<Holder.Reference<T>> get(ResourceKey<T> id) {
						return items.get(id).filter(holder -> holder.value() instanceof Item item && filter.test(item));
					}

					@Override
					public Optional<HolderSet.Named<T>> get(TagKey<T> id) {
						return items.get(id);
					}
				});
			}
		});
	}

	static CompletableFuture<Suggestions> suggestItems(CommandContext<? extends SuggestionContext> context, SuggestionsBuilder builder, Predicate<Item> filter)
			throws CommandSyntaxException {
		ItemParser parser = itemParser(context.getSource(), filter);
		String remaining = builder.getRemaining();
		if (remaining.indexOf(ItemParser.SYNTAX_START_COMPONENTS) < 0) {
			try {
				parser.parse(new StringReader(remaining));
			} catch (CommandSyntaxException e) {
				return context.getSource().suggestRegistryElements(context, Registries.ITEM, SuggestionContext.ElementSuggestionType.ELEMENTS, builder, filter);
			}
		}
		return parser.fillSuggestions(context, builder);
	}

	@Override
	public ItemInput parse(StringReader reader, ParseContext context) throws CommandSyntaxException {
		return itemParser(context, item -> item instanceof BackpackItem).parse(reader);
	}

	@Override
	public CompletableFuture<Suggestions> listSuggestions(CommandContext<? extends SuggestionContext> context, SuggestionsBuilder builder)
			throws CommandSyntaxException {
		return suggestItems(context, builder, item -> item instanceof BackpackItem);
	}

	@Override
	public SerializableArgument.Type<BackpackItemArgumentType> type() {
		return TYPE;
	}

	public static ArgumentType<ItemInput> item() {
		return INSTANCE.toBrigadier();
	}

	public Collection<String> getExamples() {
		return EXAMPLES;
	}
}
