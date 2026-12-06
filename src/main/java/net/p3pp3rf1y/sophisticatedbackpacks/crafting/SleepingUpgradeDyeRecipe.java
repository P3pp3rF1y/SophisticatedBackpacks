package net.p3pp3rf1y.sophisticatedbackpacks.crafting;

import com.mojang.serialization.MapCodec;
import net.minecraft.core.component.DataComponents;
import net.minecraft.network.codec.StreamCodec;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.DyeItem;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.crafting.CraftingInput;
import net.minecraft.world.item.crafting.CustomRecipe;
import net.minecraft.world.item.crafting.RecipeSerializer;
import net.minecraft.world.level.Level;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModDataComponents;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.util.ColorHelper;

import java.util.ArrayList;
import java.util.List;

public class SleepingUpgradeDyeRecipe extends CustomRecipe {
	public static final SleepingUpgradeDyeRecipe INSTANCE = new SleepingUpgradeDyeRecipe();
	public static final RecipeSerializer<SleepingUpgradeDyeRecipe> SERIALIZER = new RecipeSerializer<>(MapCodec.unit(INSTANCE), StreamCodec.unit(INSTANCE));

	@Override
	public boolean matches(CraftingInput input, Level level) {
		return !assemble(input).isEmpty();
	}

	@Override
	public ItemStack assemble(CraftingInput input) {
		ItemStack upgrade = ItemStack.EMPTY;
		List<DyeColor> dyes = new ArrayList<>();
		for (int slot = 0; slot < input.size(); slot++) {
			ItemStack stack = input.getItem(slot);
			if (stack.isEmpty()) {
				continue;
			}
			if (stack.getItem() instanceof SleepingUpgradeItem && !stack.has(ModDataComponents.SLEEPING_BAG_DEPLOYMENT)) {
				if (!upgrade.isEmpty()) {
					return ItemStack.EMPTY;
				}
				upgrade = stack;
			} else if (stack.getItem() instanceof DyeItem && stack.get(DataComponents.DYE) instanceof DyeColor dye) {
				dyes.add(dye);
			} else {
				return ItemStack.EMPTY;
			}
		}
		if (upgrade.isEmpty() || dyes.isEmpty()) {
			return ItemStack.EMPTY;
		}
		ItemStack result = upgrade.copyWithCount(1);
		SleepingUpgradeItem.setColor(result, ColorHelper.calculateColor(upgrade.getOrDefault(ModDataComponents.SLEEPING_BAG_COLOR, -1), -1, dyes));
		return result;
	}

	@Override
	public RecipeSerializer<SleepingUpgradeDyeRecipe> getSerializer() {
		return ModItems.SLEEPING_DYE_RECIPE_SERIALIZER.get();
	}
}
