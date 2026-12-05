package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import net.minecraft.SharedConstants;
import net.minecraft.core.Registry;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.server.Bootstrap;
import net.minecraft.world.item.Item;
import net.minecraft.world.level.block.entity.BlockEntityType;
import net.minecraftforge.registries.RegistryObject;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackBlock;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackBlockEntity;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedcore.util.ItemBase;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.function.Supplier;

public final class SleepingUpgradeTestBootstrap {
	private SleepingUpgradeTestBootstrap() {
	}

	public static synchronized void bindBackpackTiers() throws ReflectiveOperationException {
		for (RegistryObject<BackpackItem> tier : List.of(ModItems.COPPER_BACKPACK, ModItems.IRON_BACKPACK, ModItems.GOLD_BACKPACK, ModItems.DIAMOND_BACKPACK,
				ModItems.NETHERITE_BACKPACK)) {
			bind(tier, BuiltInRegistries.ITEM, () -> new BackpackItem(() -> 36, () -> 4, ModBlocks.BACKPACK));
		}
	}

	public static synchronized void bootstrap() throws ReflectiveOperationException {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();

		// Plain Forge JVM tests do not dispatch the deferred registration events.
		bind(ModBlocks.BACKPACK, BuiltInRegistries.BLOCK, BackpackBlock::new);
		bind(ModBlocks.SLEEPING_BAG, BuiltInRegistries.BLOCK, SleepingBagBlock::new);
		bind(ModItems.BACKPACK, BuiltInRegistries.ITEM, () -> new BackpackItem(() -> 36, () -> 4, ModBlocks.BACKPACK));
		bind(ModItems.SLEEPING_UPGRADE, BuiltInRegistries.ITEM, SleepingUpgradeItem::new);
		bind(ModItems.UPGRADE_BASE, BuiltInRegistries.ITEM, () -> new ItemBase(new Item.Properties().stacksTo(16)));
		bind(ModBlocks.BACKPACK_TILE_TYPE, BuiltInRegistries.BLOCK_ENTITY_TYPE,
				() -> BlockEntityType.Builder.of(BackpackBlockEntity::new, ModBlocks.BACKPACK.get()).build(null));
		bind(ModBlocks.SLEEPING_BAG_BLOCK_ENTITY, BuiltInRegistries.BLOCK_ENTITY_TYPE,
				() -> BlockEntityType.Builder.of(SleepingBagBlockEntity::new, ModBlocks.SLEEPING_BAG.get()).build(null));
	}

	private static <T> void bind(RegistryObject<? extends T> object, Registry<T> registry, Supplier<? extends T> factory) throws ReflectiveOperationException {
		if (object.isPresent()) {
			return;
		}

		T value = registry.getOptional(object.getId()).orElse(null);
		if (value == null) {
			List<Field> registryGuards = new ArrayList<>();
			for (Class<?> type = registry.getClass(); type != null; type = type.getSuperclass()) {
				for (Field field : type.getDeclaredFields()) {
					if (field.getName().equals("frozen") || field.getName().equals("locked")) {
						field.setAccessible(true);
						if (field.getBoolean(registry)) {
							registryGuards.add(field);
						}
					}
				}
			}
			try {
				for (Field field : registryGuards) {
					field.setBoolean(registry, false);
				}
				value = Registry.register(registry, object.getId(), factory.get());
			} finally {
				for (Field field : registryGuards) {
					field.setBoolean(registry, true);
				}
			}
		}

		Field valueField = RegistryObject.class.getDeclaredField("value");
		valueField.setAccessible(true);
		valueField.set(object, value);
	}
}
