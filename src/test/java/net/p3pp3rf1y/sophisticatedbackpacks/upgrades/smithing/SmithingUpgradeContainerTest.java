package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.smithing;

import net.minecraft.SharedConstants;
import net.minecraft.core.RegistryAccess;
import net.minecraft.core.component.DataComponents;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.server.Bootstrap;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Items;
import net.minecraft.world.item.crafting.Ingredient;
import net.minecraft.world.item.crafting.RecipeHolder;
import net.minecraft.world.item.crafting.RecipeManager;
import net.minecraft.world.item.crafting.SmithingTransformRecipe;
import net.minecraft.world.level.Level;
import net.p3pp3rf1y.sophisticatedcore.common.gui.UpgradeContainerType;
import net.p3pp3rf1y.sophisticatedcore.inventory.StatefulComponentItemHandler;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class SmithingUpgradeContainerTest {
	@BeforeAll
	static void bootstrap() {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
	}

	@Test
	void setUpgradeWrapperPreservesSyncedResultAndPickupPredictionWhenTemplateCountChanges() {
		Player player = mock(Player.class);
		Level level = mock(Level.class);
		RecipeManager recipes = new RecipeManager(RegistryAccess.EMPTY);
		SmithingTransformRecipe recipe = new SmithingTransformRecipe(Ingredient.of(Items.NETHERITE_UPGRADE_SMITHING_TEMPLATE),
				Ingredient.of(Items.DIAMOND_CHESTPLATE), Ingredient.of(Items.NETHERITE_INGOT), new ItemStack(Items.NETHERITE_CHESTPLATE));
		recipes.replaceRecipes(List.of(new RecipeHolder<>(ResourceLocation.withDefaultNamespace("netherite_chestplate_smithing"), recipe)));
		when(player.level()).thenReturn(level);
		when(level.isClientSide()).thenReturn(true);
		when(level.getRecipeManager()).thenReturn(recipes);

		SmithingUpgradeContainer container = new SmithingUpgradeContainer(player, 0, wrapperWithTemplates(1),
				new UpgradeContainerType<>(SmithingUpgradeContainer::new));
		ItemStack syncedResult = new ItemStack(Items.NETHERITE_CHESTPLATE);
		container.getResultSlot().set(syncedResult);
		Runnable previewChanged = mock(Runnable.class);
		container.setOnResultChangedHandler(previewChanged);

		container.setUpgradeWrapper(wrapperWithTemplates(2));

		assertEquals(2, container.getTemplateSlot().getItem().getCount());
		assertTrue(container.getResultSlot().mayPickup(player));
		assertSame(syncedResult, container.getResultSlot().getItem());
		assertTrue(ItemStack.matches(new ItemStack(Items.NETHERITE_CHESTPLATE), container.getResultSlot().getItem()));
		verify(previewChanged).run();
	}

	private static SmithingUpgradeWrapper wrapperWithTemplates(int count) {
		SmithingUpgradeWrapper wrapper = mock(SmithingUpgradeWrapper.class);
		StatefulComponentItemHandler inputs = new StatefulComponentItemHandler(new ItemStack(Items.CHEST), DataComponents.CONTAINER, 3);
		inputs.setStackInSlot(0, new ItemStack(Items.NETHERITE_UPGRADE_SMITHING_TEMPLATE, count));
		inputs.setStackInSlot(1, new ItemStack(Items.DIAMOND_CHESTPLATE));
		inputs.setStackInSlot(2, new ItemStack(Items.NETHERITE_INGOT));
		when(wrapper.getInventory()).thenReturn(inputs);
		return wrapper;
	}
}
