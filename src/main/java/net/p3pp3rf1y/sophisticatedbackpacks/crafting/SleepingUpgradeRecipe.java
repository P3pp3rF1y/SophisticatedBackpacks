package net.p3pp3rf1y.sophisticatedbackpacks.crafting;

import net.minecraft.core.HolderLookup;
import net.minecraft.tags.ItemTags;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.crafting.CraftingInput;
import net.minecraft.world.item.crafting.RecipeSerializer;
import net.minecraft.world.item.crafting.ShapedRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.crafting.IWrapperRecipe;
import net.p3pp3rf1y.sophisticatedcore.crafting.RecipeWrapperSerializer;

import java.util.List;

public class SleepingUpgradeRecipe extends ShapedRecipe implements IWrapperRecipe<ShapedRecipe> {
	private final ShapedRecipe compose;

	public SleepingUpgradeRecipe(ShapedRecipe compose) {
		super(compose.getGroup(), compose.category(), compose.pattern, compose.result, compose.showNotification());
		this.compose = compose;
	}

	@Override
	public ShapedRecipe getCompose() {
		return compose;
	}

	@Override
	public ItemStack assemble(CraftingInput input, HolderLookup.Provider registries) {
		ItemStack result = super.assemble(input, registries);
		List<ItemStack> wool = input.items().stream().filter(stack -> stack.is(ItemTags.WOOL)).toList();
		if (wool.size() != 3) {
			return result;
		}

		DyeColor matchingColor = null;
		for (DyeColor color : DyeColor.values()) {
			if (wool.stream().allMatch(stack -> stack.is(color.getDyedTag()))) {
				if (matchingColor != null) {
					return result;
				}
				matchingColor = color;
			}
		}
		if (matchingColor != null) {
			SleepingUpgradeItem.setColor(result, matchingColor.getTextureDiffuseColor());
		}
		return result;
	}

	@Override
	public RecipeSerializer<?> getSerializer() {
		return ModItems.SLEEPING_UPGRADE_RECIPE_SERIALIZER.get();
	}

	public static class Serializer extends RecipeWrapperSerializer<ShapedRecipe, SleepingUpgradeRecipe> {
		public Serializer() {
			super(SleepingUpgradeRecipe::new, SHAPED_RECIPE);
		}
	}
}
