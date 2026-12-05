package net.p3pp3rf1y.sophisticatedbackpacks.crafting;

import net.minecraft.core.RegistryAccess;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.world.inventory.CraftingContainer;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.DyeItem;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.crafting.CraftingBookCategory;
import net.minecraft.world.item.crafting.CustomRecipe;
import net.minecraft.world.item.crafting.RecipeSerializer;
import net.minecraft.world.level.Level;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.util.ColorHelper;

import java.util.ArrayList;
import java.util.List;

public class SleepingUpgradeDyeRecipe extends CustomRecipe {
	public SleepingUpgradeDyeRecipe(ResourceLocation id, CraftingBookCategory category) {
		super(id, category);
	}

	@Override
	public boolean matches(CraftingContainer input, Level level) {
		return !assemble(input, level.registryAccess()).isEmpty();
	}

	@Override
	public ItemStack assemble(CraftingContainer input, RegistryAccess registries) {
		ItemStack upgrade = ItemStack.EMPTY;
		List<DyeColor> dyes = new ArrayList<>();
		for (int slot = 0; slot < input.getContainerSize(); slot++) {
			ItemStack stack = input.getItem(slot);
			if (stack.isEmpty()) {
				continue;
			}
			if (stack.getItem() instanceof SleepingUpgradeItem && !SleepingUpgradeItem.isDeployed(stack)) {
				if (!upgrade.isEmpty()) {
					return ItemStack.EMPTY;
				}
				upgrade = stack;
			} else if (stack.getItem() instanceof DyeItem dye) {
				dyes.add(dye.getDyeColor());
			} else {
				return ItemStack.EMPTY;
			}
		}
		if (upgrade.isEmpty() || dyes.isEmpty()) {
			return ItemStack.EMPTY;
		}
		ItemStack result = upgrade.copyWithCount(1);
		SleepingUpgradeItem.setColor(result, ColorHelper.calculateColor(SleepingUpgradeItem.getCustomColor(upgrade).orElse(-1), -1, dyes));
		return result;
	}

	@Override
	public boolean canCraftInDimensions(int width, int height) {
		return width * height >= 2;
	}

	@Override
	public RecipeSerializer<?> getSerializer() {
		return ModItems.SLEEPING_DYE_RECIPE_SERIALIZER.get();
	}
}
