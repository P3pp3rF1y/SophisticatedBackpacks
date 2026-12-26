package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.smithing;

import net.minecraft.SharedConstants;
import net.minecraft.core.Holder;
import net.minecraft.core.component.DataComponentMap;
import net.minecraft.core.component.DataComponentPatch;
import net.minecraft.core.component.DataComponents;
import net.minecraft.server.Bootstrap;
import net.minecraft.world.entity.EntityEquipment;
import net.minecraft.world.entity.player.Inventory;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Items;
import net.minecraft.world.item.crafting.RecipeAccess;
import net.minecraft.world.item.crafting.RecipePropertySet;
import net.minecraft.world.level.Level;
import net.neoforged.neoforge.transfer.item.ItemResource;
import net.p3pp3rf1y.sophisticatedcore.common.gui.UpgradeContainerType;
import net.p3pp3rf1y.sophisticatedcore.inventory.ComponentItemStacksHandler;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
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
	void setUpgradeWrapperPreservesSyncedResultWhenTemplateCountChanges() {
		Player player = mock(Player.class);
		Level level = mock(Level.class);
		RecipeAccess recipes = mock(RecipeAccess.class);
		when(player.level()).thenReturn(level);
		when(level.isClientSide()).thenReturn(true);
		when(level.recipeAccess()).thenReturn(recipes);
		when(recipes.propertySet(any())).thenReturn(RecipePropertySet.EMPTY);
		when(player.getInventory()).thenReturn(new Inventory(player, new EntityEquipment()));

		ItemResource template = ItemResource.of(Holder.direct(Items.NETHERITE_UPGRADE_SMITHING_TEMPLATE, DataComponentMap.EMPTY),
				DataComponentPatch.builder().set(DataComponents.MAX_STACK_SIZE, 64).build());
		SmithingUpgradeContainer container = new SmithingUpgradeContainer(player, 0, wrapperWithTemplates(template, 1),
				new UpgradeContainerType<>(SmithingUpgradeContainer::new));
		ItemStack syncedResult = new ItemStack(Holder.direct(Items.NETHERITE_CHESTPLATE, DataComponentMap.EMPTY));
		container.getResultSlot().set(syncedResult.copy());
		Runnable previewChanged = mock(Runnable.class);
		container.setOnResultChangedHandler(previewChanged);

		container.setUpgradeWrapper(wrapperWithTemplates(template, 2));

		assertEquals(2, container.getTemplateSlot().getItem().getCount());
		assertTrue(ItemStack.matches(syncedResult, container.getResultSlot().getItem()));
		verify(previewChanged).run();
	}

	private static SmithingUpgradeWrapper wrapperWithTemplates(ItemResource template, int count) {
		SmithingUpgradeWrapper wrapper = mock(SmithingUpgradeWrapper.class);
		ComponentItemStacksHandler inputs = mock(ComponentItemStacksHandler.class);
		when(inputs.getResource(0)).thenReturn(template);
		when(inputs.getAmountAsInt(0)).thenReturn(count);
		when(wrapper.getInventory()).thenReturn(inputs);
		return wrapper;
	}
}
