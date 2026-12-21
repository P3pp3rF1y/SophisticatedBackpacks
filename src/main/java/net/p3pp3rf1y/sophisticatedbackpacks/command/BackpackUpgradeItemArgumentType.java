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
import net.minecraft.commands.suggestions.SuggestionContext;
import net.minecraft.world.item.Item;
import net.minecraft.world.item.ItemStack;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;

import java.util.Arrays;
import java.util.Collection;
import java.util.concurrent.CompletableFuture;

public class BackpackUpgradeItemArgumentType implements SerializableArgument<ItemInput> {
	private static final BackpackUpgradeItemArgumentType INSTANCE = new BackpackUpgradeItemArgumentType();
	static final SerializableArgument.Type<BackpackUpgradeItemArgumentType> TYPE = SerializableArgument.singletonType(INSTANCE);
	private static final Collection<String> EXAMPLES = Arrays.asList("stack_upgrade_tier_1", "sophisticatedbackpacks:stack_upgrade_tier_1");

	private static boolean isUpgrade(Item item) {
		return new ItemStack(item).is(ModItems.BACKPACK_UPGRADE_TAG);
	}

	@Override
	public ItemInput parse(StringReader reader, ParseContext context) throws CommandSyntaxException {
		return BackpackItemArgumentType.itemParser(context, BackpackUpgradeItemArgumentType::isUpgrade).parse(reader);
	}

	@Override
	public CompletableFuture<Suggestions> listSuggestions(CommandContext<? extends SuggestionContext> context, SuggestionsBuilder builder)
			throws CommandSyntaxException {
		return BackpackItemArgumentType.suggestItems(context, builder, BackpackUpgradeItemArgumentType::isUpgrade);
	}

	@Override
	public SerializableArgument.Type<BackpackUpgradeItemArgumentType> type() {
		return TYPE;
	}

	public static ArgumentType<ItemInput> item() {
		return INSTANCE.toBrigadier();
	}

	public Collection<String> getExamples() {
		return EXAMPLES;
	}
}
