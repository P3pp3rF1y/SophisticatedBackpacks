package net.p3pp3rf1y.sophisticatedbackpacks.client.init;

import net.minecraftforge.client.event.RegisterColorHandlersEvent;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackBlockEntity;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagBlockEntity;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagService;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.util.WorldHelper;

import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks.BACKPACK;
import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks.COPPER_BACKPACK;
import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks.DIAMOND_BACKPACK;
import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks.GOLD_BACKPACK;
import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks.IRON_BACKPACK;
import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks.NETHERITE_BACKPACK;

public class ModBlockColors {
	private ModBlockColors() {
	}

	public static void registerBlockColorHandlers(RegisterColorHandlersEvent.Block event) {
		event.register((state, blockDisplayReader, pos, tintIndex) -> {
			if (tintIndex < 0 || tintIndex > 2 || pos == null) {
				return -1;
			}
			return WorldHelper.getBlockEntity(blockDisplayReader, pos, BackpackBlockEntity.class).map(te -> switch (tintIndex) {
				case 0 -> te.getMainColor();
				case 1 -> te.getAccentColor();
				default -> SleepingBagService.getRenderColor(te.getBackpackWrapper().getRenderInfo());
			}).orElse(getDefaultColor(tintIndex));
		}, BACKPACK.get(), COPPER_BACKPACK.get(), IRON_BACKPACK.get(), GOLD_BACKPACK.get(), DIAMOND_BACKPACK.get(), NETHERITE_BACKPACK.get());
		event.register((state, level, pos, tintIndex) -> tintIndex != 0 || pos == null
				? -1
				: WorldHelper.getBlockEntity(level, pos, SleepingBagBlockEntity.class).map(SleepingBagBlockEntity::getColor)
						.orElse(SleepingUpgradeItem.DEFAULT_COLOR),
				ModBlocks.SLEEPING_BAG.get());
	}

	private static int getDefaultColor(int tintIndex) {
		return switch (tintIndex) {
			case 0 -> BackpackWrapper.DEFAULT_CLOTH_COLOR;
			case 1 -> BackpackWrapper.DEFAULT_BORDER_COLOR;
			default -> SleepingUpgradeItem.DEFAULT_COLOR;
		};
	}
}
