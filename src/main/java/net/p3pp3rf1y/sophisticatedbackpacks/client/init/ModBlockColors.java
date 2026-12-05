package net.p3pp3rf1y.sophisticatedbackpacks.client.init;

import net.neoforged.neoforge.client.event.RegisterColorHandlersEvent;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackBlockEntity;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagBlockEntity;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagService;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.util.WorldHelper;

import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks.*;

public class ModBlockColors {
	private ModBlockColors() {
	}

	public static void registerBlockColorHandlers(RegisterColorHandlersEvent.Block event) {
		event.register((state, blockDisplayReader, pos, tintIndex) -> {
			if (tintIndex < 0 || tintIndex > 2 || pos == null) {
				return -1;
			}
			return WorldHelper.getBlockEntity(blockDisplayReader, pos, BackpackBlockEntity.class)
					.map(be -> tintIndex == 2
							? SleepingBagService.getRenderColor(be.getBackpackWrapper().getRenderInfo())
							: tintIndex == 0 ? be.getMainColor() : be.getAccentColor())
					.orElse(getDefaultColor(tintIndex));
		}, BACKPACK.get(), COPPER_BACKPACK.get(), IRON_BACKPACK.get(), GOLD_BACKPACK.get(), DIAMOND_BACKPACK.get(), NETHERITE_BACKPACK.get());
		event.register((state, level, pos, index) -> index == 0 && pos != null
				? WorldHelper.getBlockEntity(level, pos, SleepingBagBlockEntity.class).map(SleepingBagBlockEntity::getColor)
						.orElse(SleepingUpgradeItem.DEFAULT_COLOR)
				: -1, SLEEPING_BAG.get());
	}

	private static int getDefaultColor(int tintIndex) {
		if (tintIndex == 2) {
			return SleepingUpgradeItem.DEFAULT_COLOR;
		}
		return tintIndex == 0 ? BackpackWrapper.DEFAULT_MAIN_COLOR : BackpackWrapper.DEFAULT_ACCENT_COLOR;
	}
}
