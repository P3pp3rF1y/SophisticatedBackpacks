package net.p3pp3rf1y.sophisticatedbackpacks.crafting;

import net.minecraft.core.RegistryAccess;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.core.registries.Registries;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.tags.ItemTags;
import net.minecraft.tags.TagKey;
import net.minecraft.world.inventory.CraftingContainer;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.crafting.RecipeSerializer;
import net.minecraft.world.item.crafting.ShapedRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.crafting.IWrapperRecipe;
import net.p3pp3rf1y.sophisticatedcore.crafting.RecipeWrapperSerializer;
import net.p3pp3rf1y.sophisticatedcore.util.ColorHelper;

import java.util.List;

public class SleepingUpgradeRecipe extends ShapedRecipe implements IWrapperRecipe<ShapedRecipe> {
	private final ShapedRecipe compose;

	public SleepingUpgradeRecipe(ShapedRecipe compose) {
		super(compose.getId(), compose.getGroup(), compose.category(), compose.getRecipeWidth(), compose.getRecipeHeight(), compose.getIngredients(),
				compose.result, compose.showNotification());
		this.compose = compose;
	}

	@Override
	public ShapedRecipe getCompose() {
		return compose;
	}

	@Override
	public ItemStack assemble(CraftingContainer input, RegistryAccess registries) {
		ItemStack result = super.assemble(input, registries);
		List<ItemStack> wool = input.getItems().stream().filter(stack -> stack.is(ItemTags.WOOL)).toList();
		if (wool.size() != 3) {
			return result;
		}

		DyeColor matchingColor = null;
		for (DyeColor color : DyeColor.values()) {
			ResourceLocation vanillaWool = new ResourceLocation("minecraft", color.getName() + "_wool");
			if (wool.stream().allMatch(stack -> vanillaWool.equals(BuiltInRegistries.ITEM.getKey(stack.getItem()))
					|| stack.is(TagKey.create(Registries.ITEM, new ResourceLocation("c", "dyed/" + color.getName()))))) {
				if (matchingColor != null) {
					return result;
				}
				matchingColor = color;
			}
		}
		if (matchingColor != null) {
			SleepingUpgradeItem.setColor(result, ColorHelper.getColor(matchingColor.getTextureDiffuseColors()));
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
